{-# LANGUAGE StrictData #-}
module Main where

import Control.Concurrent.Async
import Control.Concurrent (threadDelay)
import Control.Concurrent.Channel (Channel)
import Control.Concurrent.Channel.Split
import Control.Concurrent.TBCQueue
import Control.Exception
import Control.Monad
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HM
import Data.IORef
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe
import Data.Ord (Down(..))
import Data.Ratio
import Data.Tacview
import Data.Tacview.CommandLine
import Data.Tacview.Source qualified as Tacview
import Data.Tacview.Warn
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T
import Data.Void
import GHC.Data.Word64Map qualified as WM
import Numeric
import Options.Applicative
import System.Clock.Seconds
import System.Console.ANSI
import System.IO

newtype Args = Args {
    zipInput :: Maybe FilePath
}

parseArgs :: Parser Args
parseArgs = Args <$> parseZipIn where
    parseZipIn :: Parser (Maybe FilePath)
    parseZipIn = optional . strArgument $ mconcat [
        help "ACMI to replay. Otherwise reads from stdin and writes to stdout",
        metavar "recording.zip.acmi"
        ]

main :: IO ()
main = do
    -- lol IO
    hSetBuffering stdin $ BlockBuffering Nothing
    hSetBuffering stdout $ BlockBuffering Nothing
    hSetBuffering stderr $ BlockBuffering Nothing

    runMain "Replays ACMI files at the rate they were recorded" parseArgs run

run :: Args -> IO ()
run Args{..} = do
    start <- getTime Monotonic
    stats <- Tacview.withSource zipInput $ \src mlen readProgress -> do
        let go = snd <$> pipeline (newTBCQueueIO 1024) src runStats
        s <- either id absurd <$> race go (progress mlen readProgress)
        printProgress mlen readProgress Nothing
        pure s
    end <- getTime Monotonic
    let dt = end - start
        dts = T.pack $ showFFloat (Just 2) (realToFrac dt :: Double) ""
    T.hPutStrLn stderr $ "\nin " <> dts <> " seconds"
    hFlush stderr
    T.putStrLn "Update rates by type in Hz:"
    M.foldMapWithKey (\k v -> T.putStrLn $ showDeltaStats k v) stats.deltaStats
    T.putStrLn ""
    printCounts stats.counts

-- Append for each dt between objects - i.e., when `liveObjects !? o` is `Just prev`.
data DeltaStats = DeltaStats {
    minDelta :: Double,
    maxDelta :: Double,
    totalDelta :: Double, -- cumulative delta, divided by...
    numDeltas :: Int -- ...to get the average
}

initStats :: Double -> DeltaStats
initStats dt = assert (dt >= 0) DeltaStats{..} where
    minDelta = dt
    maxDelta = dt
    totalDelta = dt
    numDeltas = 1 :: Int

appendDelta :: Double -> DeltaStats -> DeltaStats
appendDelta dt p = assert (dt >= 0) DeltaStats{..} where
    minDelta = min p.minDelta dt
    maxDelta = max p.maxDelta dt
    totalDelta = p.totalDelta + dt
    numDeltas = p.numDeltas + 1

showDeltaStats :: Text -> DeltaStats -> Text
showDeltaStats t s = mconcat [
    t,
    ": mean ",
    showHz (s.totalDelta / fromIntegral s.numDeltas),
    ", min ",
    showHz s.maxDelta, -- NB: we're taking the inverse below to get frequency from period.
    ", max ",
    showHz s.minDelta
    ] where
    showHz :: Double -> Text
    showHz 0 = "∞"
    showHz d = T.pack $ showFFloat (Just 3) (1 / d) ""

printCounts :: HashMap Text Int -> IO ()
printCounts cs = do
    let cs' = HM.toList cs
        total = sum $ fmap snd cs'
        scs = sortOn (Down . snd) cs'
    T.putStrLn $ "Counts (" <> T.show total <> " lines total):"
    let percentage :: Int -> Int
        percentage v = round $ fromIntegral v / (fromIntegral total :: Double) * 100
        line (k, v) = T.show (percentage v) <> "% " <> k <> " (" <> T.show v <> " lines)"
    mapM_ T.putStrLn $ fmap line scs

data ObjectState = ObjectState {
    lastSeen :: Double,
    tacType :: Maybe Text
}

data StatState = StatState {
    currentTime :: Double,
    liveObjects :: TacIdMap ObjectState,
    deltaStats :: Map Text DeltaStats,
    counts :: HashMap Text Int
}

startingState :: StatState
startingState = StatState 0.0 mempty mempty mempty

runStats :: Channel c => Reader c Text -> IO StatState
runStats lc =
    withBadLines $ \bad ->
    withLimitedWarn "time went backwards " $ \backwards ->
    stateConsumeChannel lc startingState $ \ !s l -> case parseLine l of
        Left why -> s <$ bad why l
        Right p -> do
            case p of
                -- Don't skip these: the bad time could be an earlier one that was too large.
                TimeLine t | t < s.currentTime -> backwards $
                    "from " <> T.show s.currentTime <> " to " <> T.show t
                _ -> pure ()
            pure $ update s p

update :: StatState -> ParsedLine -> StatState
update s p = case p of
    TimeLine t -> s {currentTime = t}
    PropLine tid props -> newState where
        prev = s.liveObjects WM.!? tid
        newObj = updateObjectState s.currentTime props prev
        newObjs = WM.insert tid newObj s.liveObjects
        newType = typeOf newObj
        od = objectDelta prev s.currentTime
        newStats = updateTypeStats od newType s.deltaStats
        newCounts = HM.insertWith (+) newType 1 s.counts
        newState = s {
            liveObjects = newObjs,
            deltaStats = newStats,
            counts = newCounts
        }
    RemLine tid -> s { liveObjects = axed} where
        axed = WM.delete tid s.liveObjects
    _ -> s

unprop :: Property -> Text
unprop (Property p) = p
unprop (Position _) = error "absurd: position as Type"
unprop (Referencing _) = error "absurd: Focused/LockedTarget as Type"

updateObjectState :: Double -> Properties -> Maybe ObjectState -> ObjectState
updateObjectState now props Nothing = ObjectState{..} where
    lastSeen = now
    tacType = unprop <$> props HM.!? "Type"
updateObjectState now props (Just prev) = ObjectState{..} where
    lastSeen = now
    tacType = prev.tacType <|> (unprop <$> props HM.!? "Type")

-- A delta time iff this object is already alive (and time didn't go backwards since)
objectDelta :: Maybe ObjectState -> Double -> Maybe Double
objectDelta prev now = mfilter (>= 0) $ fmap (\o -> now - o.lastSeen) prev

typeOf :: ObjectState -> Text
typeOf os = fromMaybe "Unknown" os.tacType

updateTypeStats :: Maybe Double -> Text -> Map Text DeltaStats -> Map Text DeltaStats
updateTypeStats Nothing _ prev = prev -- Don't update if this is the 1st time seeing the object.
updateTypeStats (Just dt) objType prev = M.insertWith app objType first prev where
    app _new = appendDelta dt
    first = initStats dt

progress :: Maybe Tacview.SourceLength -> Tacview.SourceProgress -> IO Void
progress mlen i = do
    T.hPutStr stderr "waiting for input..."
    hFlush stderr
    let waitForInput = do
            -- Polling is bad but I'll take it instead of busting out STM just yet.
            threadDelay 100000
            i' <- readIORef i.lines
            when (i' == 0) waitForInput
    waitForInput
    let go !n = do
            printProgress mlen i (Just n)
            threadDelay 100000
            go (n + 1)

    go 0

printProgress :: Maybe Tacview.SourceLength -> Tacview.SourceProgress -> Maybe Int -> IO ()
printProgress mlen i mn = do
    i' <- readIORef i.lines
    b <- readIORef i.bytes
    let cc = T.pack clearFromCursorToLineBeginningCode
        donePercent = case mlen of
            Just (Tacview.SourceLength len) -> " (" <> T.show (round $ b % max 1 len * 100) <> "% done)"
            Nothing -> ""
    T.hPutStr stderr $ mconcat [
        cc,
        "\r",
        T.cons (spinny mn) " Read ",
        T.show i',
        " lines",
        donePercent
        ]
    hFlush stderr

spinny :: Maybe Int -> Char
spinny Nothing = ' '
spinny (Just n) = case n `mod` 4 of
    0 -> '|'
    1 -> '/'
    2 -> '-'
    3 -> '\\'
    _ -> undefined
