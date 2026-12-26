module Main where

import Control.Concurrent
import Control.Concurrent.Async
import Control.Concurrent.Channel (Channel)
import Control.Concurrent.Channel.Split
import Control.Concurrent.Channel.Try qualified as Channel
import Control.Concurrent.STM
import Control.Concurrent.TBCQueue
import Control.Exception
import Control.Monad
import Data.ByteString qualified as BS
import Data.Function (fix)
import Data.IORef
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe
import Data.Tacview
import Data.Tacview.Delta
import Data.Tacview.Ingest qualified as Tacview
import Data.Tacview.Rewrite
import Data.Tacview.Sink qualified as Tacview
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Vector (Vector)
import Data.Vector qualified as V
import Data.Word
import GHC.Data.Word64Map.Strict qualified as WM
import GHC.Data.Word64Set qualified as S
import Foreign.StablePtr
import Network.Socket
import Network.Socket.ByteString qualified as NBS
import Options.Applicative
import System.Exit
import System.IO
import System.IO.Unsafe
import System.Timeout

data Args = Args {
    zipOutput :: Maybe FilePath,
    port :: Maybe Word16,
    serverName :: Text,
    shouldMinify :: Tacview.ShouldMinifyIds,
    zipInput :: Maybe FilePath
}

parseArgs :: Parser Args
parseArgs = Args <$> parseZipOut <*> parsePort <*> parseName <*> parseMini <*> parseZipIn where
    parseZipIn :: Parser (Maybe FilePath)
    parseZipIn = optional . strArgument $ mconcat [
        help "ACMI to serve. Otherwise reads from stdin",
        metavar "recording.zip.acmi"
        ]
    parseZipOut :: Parser (Maybe FilePath)
    parseZipOut = optional . strOption $ mconcat [
        short 'o',
        long "output",
        help "Path to save a copy of the ACMI",
        metavar "out.zip.acmi"
        ]
    parsePort :: Parser (Maybe Word16)
    parsePort = optional . option auto $ mconcat [
        short 'p',
        long "port",
        help "Serve ACMI on this port (Tacview default is 42674)"
        ]
    parseName = fmap T.pack . strOption $ mconcat [
        short 'n',
        long "server-name",
        help "Server name shown to Tacview clients",
        value "tacview-server"
        ]
    parseMini = flag Tacview.MinifiedIds Tacview.OriginalIds $ mconcat [
        long "no-minify-ids",
        help "Do not remap ACMI IDs to small numbers"
        ]

main :: IO ()
main = withSocketsDo $ do
    -- lol Windows
    hSetNewlineMode stdin noNewlineTranslation
    hSetNewlineMode stdout noNewlineTranslation
    hSetNewlineMode stderr noNewlineTranslation

    -- lol IO
    hSetBuffering stderr LineBuffering
    hSetBuffering stdin $ BlockBuffering Nothing
    hSetBuffering stdout $ BlockBuffering Nothing

    let parser = customExecParser (prefs showHelpOnError) parseInfo
        parseInfo = info (parseArgs <**> helper) $
            progDesc "Serves and filters ACMI"
    parser >>= run

data ServerState = ServerState {
    fileStream :: Maybe (TBCQWriter Text),
    -- | Connected clients, represented as a map of channels to write to,
    --   addressed by the client address (mostly so they can easily deregister themselves)
    clients :: TVar (Map SockAddr (TBCQWriter Text)),
    -- | Hack: Since accept() insn't cancellable yet,
    --         we want a way to wait for /new/ workers after we start to quit.
    closing :: TVar Bool,
    -- | "Global" `0,...` lines that should be sent as a prologue to each client as they connect
    globalLines :: TVar (Vector Text),
    -- | Objects that should be sent to clients (after global lines) as they connect
    --   to catch them up.
    liveObjects :: TVar (TacIdMap ObjectState),
    -- If we're going to make the above mutable in IO,
    -- we might as well do the same for these,
    -- instead of mutating some and tail-calling the others.
    -- IORef is fine since the state is isolated to one thread.
    now :: IORef Double,
    lastWrittenTime :: IORef Double
}

withServerState :: Maybe FilePath -> (ServerState -> IO a) -> IO a
withServerState tacOut f = do
    clients <- newTVarIO mempty
    closing <- newTVarIO False
    globalLines <- newTVarIO mempty
    liveObjects <- newTVarIO mempty
    now <- newIORef 0
    lastWrittenTime <- newIORef 0
    -- Could probably benefit from some ContT love, but meanwhile,
    case tacOut of
        Nothing -> do
            let fileStream = Nothing
            f ServerState{..}
        Just to -> withFileStream to $ \fs -> do
            let fileStream = Just fs
            f ServerState{..}

-- | If the output file fails, warn and keep serving clients, then exit with an error once we're done.
withFileStream :: FilePath -> (TBCQWriter Text -> IO a) -> IO a
withFileStream tacOut f = do
    -- Open the file here and not around the pipeline, so that a failed open is also just a warning.
    let go q = (Tacview.withSinkZip tacOut ($ q) >> pure True) `catch` warn
        warn :: IOException -> IO Bool
        warn e = do
            slog $ "Warning: can't save a copy to " <> tacOut <> ", continuing without it: " <> show e
            pure False
    (res, saved) <- pipeline (newTBCQueueIO 1024) f go
    unless saved exitFailure
    pure res

run :: Args -> IO ()
run Args{..} = withServerState zipOutput $ \ss -> do
    Tacview.withIngest shouldMinify zipInput $ \src _ _ -> do
        let piped = pipeline (newTBCQueueIO 1024) src (feed ss)
        case port of
            Just p -> do
                -- This would be a shoe-in for race_,
                -- except the network library still isn't tied up to WinIO,
                -- so we block indefinitely and uncancellably (that's a word, right?)
                -- in accept().
                async (server ss serverName p) >>= link
                void piped
            Nothing -> void piped

    -- It's time to go.
    -- Close all clients and make sure not to not wait for anyone new.
    -- If the output file failed, its end of the pipeline already closed the channel.
    saving <- atomically $ maybe (pure False) (fmap not . isClosedChannel) ss.fileStream
    slog $ "End of input" <> if saving then maybe "" (", finishing " <>) zipOutput else ""
    atomically $ do
        writeTVar ss.closing True
        clients <- readTVar ss.clients
        mapM_ closeChannel clients

    -- Finish up our Zip archive.
    -- (the reader is being run concurrently with this whole thread via withServerState)
    atomically $ mapM_ closeChannel ss.fileStream

    -- ...and wait for clients to finish.
    when (isJust port) $ slog "Waiting a for clients to finish..."
    void $ timeout (round 5e6) $ do
        atomically $ do
            clients <- readTVar ss.clients
            check $ M.null clients
    slog "...done"

stderrLock :: MVar ()
stderrLock = unsafePerformIO $ newMVar ()
{-# NOINLINE stderrLock #-}

-- TODO: Actual contravariant tracing?
slog :: String -> IO ()
slog s = withMVar stderrLock . const $ do
    hPutStrLn stderr s

-- | Write out to each client.
--
-- TODO: Use Channel.try and drop guys who can't keep up.
writeToClients :: ServerState -> [ParsedLine] -> IO ()
writeToClients ss pl = do
    let ts = showLine . rewrite <$> pl
    -- This might start to fail if the output file stream dies.
    forM_ ss.fileStream $ \fs -> mapM_ (atomically . writeChannel fs) ts
    -- Keep feeding network clients even if so.
    (fulls, readies) <- atomically $ do
        -- I want some partitionM - listing, zipping, and unlisting is dumb.
        clients <- M.toList <$> readTVar ss.clients
        fullStatuses <- mapM isFullChannel $ snd <$> clients
        let clientFullPairs = zip clients fullStatuses
            (f, r) = partition snd clientFullPairs
            (f', r') = (M.fromList $ fst <$> f, M.fromList $ fst <$> r)
        -- Cull full channels.
        -- TODO: drain them too? Best to just give up on those.
        mapM_ closeChannel f'
        -- Keep alive channels.
        writeTVar ss.clients r'
        pure (f', r')

    forM_ (M.keys fulls) $ \k -> slog $ show k <> " dropped for not keeping up"
    forM_ (M.elems readies) $ \c -> mapM_ (atomically . Channel.try . writeChannel c) ts

feed :: Channel c => ServerState -> Reader c ParsedLine -> IO ()
feed ss source = do
    consumeChannel source $ \p -> do
        newLines <- feed' ss p
        writeToClients ss $ catMaybes newLines

    -- For each client, close out each remaining object.
    liveObjects <- readTVarIO ss.liveObjects
    let closeLine :: TacId -> ObjectState -> Maybe ParsedLine
        closeLine i s = PropLine i <$> closeOut s
        allClosed = mapMaybe (uncurry closeLine) (WM.toList liveObjects)
    writeToClients ss allClosed

-- A very similar shape as filter's `processLine`, but
-- 1. Keeps track of all global lines so newly-connected clients can get those.
-- 2. Makes live objects atomic so newly-connected clients can those /as/ we update that here.
feed' :: ServerState -> ParsedLine -> IO [Maybe ParsedLine]
feed' ss p = let
    -- A timestamp, when we need a new one.
    writeTimestamp :: IO (Maybe ParsedLine)
    writeTimestamp = do
        now <- readIORef ss.now
        lastTime <- readIORef ss.lastWrittenTime
        if now /= lastTime
            then do
                writeIORef ss.lastWrittenTime now
                pure . Just $ TimeLine now
            else pure Nothing

    -- Helper to remove the object from the set we're tracking, taking the ID
    axeIt :: TacId -> IO [Maybe ParsedLine]
    axeIt x = do
        maybeTime <- writeTimestamp
        -- We might not have written in in a bit,
        -- so make sure its last known state goes out.
        co <- atomically $ do
            lo <- readTVar ss.liveObjects
            case lo WM.!? x of
                Just going -> do
                    writeTVar ss.liveObjects $ WM.delete x lo
                    pure $ closeOut going
                Nothing -> pure Nothing
        pure [PropLine x <$> co, maybeTime, Just p]

    -- Helper to pass the line through without doing anything, taking the time.
    passthrough :: IO [Maybe ParsedLine]
    passthrough = do
        maybeTime <- writeTimestamp
        pure [maybeTime, Just p]

    in case p of
        PropLine pid props -> do
            now <- readIORef ss.now
            -- Is it anything we're tracking?
            deltaLine <- atomically $ do
                lo <- readTVar ss.liveObjects
                let prev = lo WM.!? pid
                -- Update the properties we're tracking.
                let (newState, dl) = updateObject prev now props
                writeTVar ss.liveObjects $ WM.insert pid newState lo
                pure dl
            -- If we have a delta line, write some stuff...
            case deltaLine of
                Just dl -> do
                    maybeTime <- writeTimestamp
                    pure [maybeTime, Just $ PropLine pid dl]
                Nothing -> pure [] -- Otherwise just update liveObjects
        RemLine pid -> axeIt pid
        -- If it's a "left the area" event, assume its deletion will
        -- come next. We want to write out any last properties before going.
        EventLine t es _ -> if t == "LeftArea"
            then assert (S.size es == 1) $ do
                axeIt (head $ S.toList es)
            else passthrough
        -- If it's a #<time> line, note the new time but don't write.
        TimeLine t -> do
            writeIORef ss.now t
            pure []
        -- Assume some global event or something that every connecting client should get.
        OtherLine l -> do
            atomically $ modifyTVar' ss.globalLines $ flip V.snoc l
            passthrough

server :: ServerState -> Text -> Word16 -> IO ()
server ss serverName port = do
    let hints = defaultHints { addrFlags = [AI_PASSIVE], addrSocketType = Stream }
    bindAddr <- head <$> getAddrInfo (Just hints) Nothing (Just $ show port)
    bracket (openSocket bindAddr) close $ \lsock -> do
        setSocketOption lsock ReuseAddr 1
        bind lsock $ addrAddress bindAddr
        slog $ "Listening on port " <> show port
        listen lsock 32
        forever $ do
            (sock, addr) <- accept lsock
            async' (serve ss serverName sock addr) >>= link

async' :: IO a -> IO (Async a)
async' f = async $ do
    -- https://well-typed.com/blog/2024/01/when-blocked-indefinitely-is-not-indefinite/
    mytid <- myThreadId
    bracket (newStablePtr mytid) freeStablePtr (const f)

serve :: ServerState -> Text -> Socket -> SockAddr -> IO ()
serve ss serverName sock who = c `finally` close sock where
    c = serve' ss serverName sock who `catch` handler
    handler :: IOException -> IO ()
    handler e = slog $ show who <> " hung up: " <> show e

serve' :: ServerState -> Text -> Socket -> SockAddr -> IO ()
serve' ss serverName sock who = do
    doHandshake serverName sock who
    (chanW, chanR) <- split <$> newTBCQueueIO 2048
    let register = atomically $ do
            lastCall <- readTVar ss.closing
            if lastCall
                then do
                    closeChannel chanR
                    pure (mempty, mempty)
                else do
                    -- It's important we atomically add ourselves *and* get the current state of the world.
                    -- This guarantees we're synced up with everyone and ready for the next update
                    -- to arrive on our channel.
                    modifyTVar' ss.clients $ M.insert who chanW
                    gl <- readTVar ss.globalLines
                    lo <- readTVar ss.liveObjects
                    pure (gl, lo)
        deregister _ = atomically $ modifyTVar' ss.clients $ M.delete who
    bracket register deregister $ \(gl, lo) -> do
        -- Send the current state of the world at the time of connection.
        let glLines = V.toList gl
            loLines = (\(k, v) -> PropLine k v.osCurrent) <$> WM.toList lo
            rewritten = rewrite <$> loLines
            syncBytes = T.encodeUtf8 $ T.unlines $ glLines <> fmap showLine rewritten
        NBS.sendAll sock syncBytes
        slog $ show who <> " synced (" <> show (length loLines) <> " objects)"

        -- Don't send one line at a time if we can help it;
        -- Send everything that's been queued.
        fix $ \loop -> atomically (drainChannel chanR) >>= \case
                [] -> pure ()
                drainedLines -> do
                    NBS.sendAll sock . T.encodeUtf8 . T.unlines $ drainedLines
                    loop

doHandshake :: Text -> Socket -> SockAddr ->  IO ()
doHandshake tname sock who = do
    slog $ show who <> " handshake"
    let sh = serverHandshake tname
    NBS.sendAll sock sh
    mresponse <- timeout (round 5e6) $ parseClientHandshake <$> rxClientHandshake sock ""
    case mresponse of
        Nothing -> slog $ show who <> " timed out"
        Just (Left e) -> slog $ show who <> " had bad handshake:\n" <> T.unpack e
        Just (Right c) -> do
            slog $ show who <> " connected as " <> T.unpack c


serverHandshake :: Text -> BS.ByteString
serverHandshake tname = T.encodeUtf8 $
    "XtraLib.Stream.0\n" <>
    "Tacview.RealTimeTelemetry.0\n" <>
    tname <> "\n" <>
    "0\0"

-- Receive until we have four lines
rxClientHandshake :: Socket -> BS.ByteString -> IO Text
rxClientHandshake sock acc = do
    -- Just reparse every time lol - it's four measley lines
    let t = T.decodeUtf8Lenient acc
    if length (T.lines t) >= 4
        then pure t
        else do
            moar <- NBS.recv sock 2048 -- Don't need lazy byte string, we'll do this once or twice.
            rxClientHandshake sock $ acc <> moar

parseClientHandshake :: Text -> Either Text Text
parseClientHandshake cs
    | "XtraLib.Stream.0\nTacview.RealTimeTelemetry.0\n" `T.isPrefixOf` cs &&
      "\n0\0" `T.isSuffixOf` cs = Right $ T.lines cs !! 2
    | otherwise = Left cs

