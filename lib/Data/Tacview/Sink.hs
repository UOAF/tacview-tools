module Data.Tacview.Sink (withSink, withSinkZip) where

import Codec.Archive.Zip
import Codec.Archive.Zip.Internal qualified as ZI
import Conduit qualified as C
import Control.Concurrent.Channel (Channel)
import Control.Concurrent.Channel.Split
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Builder.Extra (smallChunkSize)
import Data.Foldable
import Data.IORef
import Data.List (isSuffixOf)
import Data.Map.Strict qualified as M
import Data.Streaming.ByteString.Builder (allNewBuffersStrategy, newByteStringBuilderRecv)
import Data.Tacview.Annotate
import Data.Tacview (ParsedLine, showLine, zipExt, txtExt)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Pipes
import Pipes.ByteString qualified as PB
import Pipes.Prelude qualified as P
import System.IO

type ByteProducer = Producer BS.ByteString IO ()

-- | Run the given action, providing a consumer that writes to the given path
-- (automatically determining plaintext or Zip output based on extension),
-- or @stdout@ if the path is @Nothing@.
withSink :: Channel c
    => Maybe FilePath
    -> ((Reader c ParsedLine -> IO ()) -> IORef Integer -> IO r)
    -> IO r
withSink mfp f = withOutput mfp $ \to -> do
    iow <- newIORef 0
    let countLine _ = atomicModifyIORef' iow $ \p -> (p + 1, ())
        sinker src = to . unlinesUtf8 $ fromChannel src >-> P.map showLine >-> P.chain countLine
    f sinker iow

-- | Like 'withSink', but for already-printed lines to a ZIP file, without progress; useful for the server.
withSinkZip :: Channel c => FilePath -> ((Reader c T.Text -> IO ()) -> IO r) -> IO r
withSinkZip fp f = withZip fp $ \to -> f $ to . unlinesUtf8 . fromChannel

-- | Yields from the channel until it closes.
fromChannel :: Channel c => Reader c a -> Producer a IO ()
fromChannel c = go where
    -- go must be a tail call. With traverse_, each step adds a bind around the rest of the stream,
    -- which takes quadratic time.
    go = lift (atomically $ readChannel c) >>= \case
        Nothing -> pure ()
        Just a -> yield a >> go

-- | Encodes directly into the output buffer.
--
-- Returns a 'Producer' instead of a 'Pipe' because the latter can't see the end of its input.
unlinesUtf8 :: Producer T.Text IO () -> ByteProducer
unlinesUtf8 src = do
    (recv, finish) <- lift $ newByteStringBuilderRecv (allNewBuffersStrategy smallChunkSize)
    for src $ \t -> do
        popper <- lift . recv $ T.encodeUtf8Builder t <> B.char7 '\n'
        -- The popper gives an empty string when it needs more input.
        let pop = do
                b <- lift popper
                unless (BS.null b) $ yield b >> pop
        pop
    lift finish >>= traverse_ yield

withOutput :: Maybe FilePath -> ((ByteProducer -> IO ()) -> IO r) -> IO r
withOutput mfp f = case mfp of
    Nothing -> f $ \src -> whileIO "while writing to stdout" $ do
        runEffect $ src >-> PB.toHandle stdout
        hFlush stdout
    Just fp
        | zipExt `isSuffixOf` fp -> withZip (filtered zipExt fp) f
        | txtExt `isSuffixOf` fp -> withTxt (filtered txtExt fp) f
        | otherwise -> fail "expected a .zip.acmi or .txt.acmi file"
  where
    filtered ext fp = dropEnd (length ext) fp <> "-filtered" <> ext
    dropEnd n = T.unpack . T.dropEnd n . T.pack

withTxt :: FilePath -> ((ByteProducer -> IO ()) -> IO r) -> IO r
withTxt fp f = withBinaryFile fp WriteMode $ \h ->
    f $ \src -> writing fp h . runEffect $ src >-> PB.toHandle h

withZip :: FilePath -> ((ByteProducer -> IO ()) -> IO r) -> IO r
withZip fp f = withBinaryFile fp WriteMode $ \h -> f $ writing fp h . writeZip h

-- | Annotates errors from the given writes, and from closing the handle after them.
--
-- The last writes happen when the handle closes, so they can fail there.
-- If we left that to 'withBinaryFile', its error would have no annotation,
-- and would replace the error from the write that failed first.
-- Closing a handle again does nothing.
writing :: FilePath -> Handle -> IO () -> IO ()
writing fp h act = whileIO ("while writing to " <> fp) $ do
    act `onException` try @IOException (hClose h)
    hClose h

writeZip :: Handle -> ByteProducer -> IO ()
writeZip h src = do
    sel <- mkEntrySelector "acmi.txt"
    let eaCompression = M.singleton sel Deflate
        eaEntryComment = M.empty
        eaDeleteComment = M.empty
        eaModTime = M.empty
        eaExtraField = M.empty
        eaDeleteField = M.empty
        eaExtFileAttr = M.empty
        ea = ZI.EditingActions{..}
        -- The zip library only takes a conduit.
        srcC = runEffect $ for (hoist liftIO src) (lift . C.yield)
    des <- ZI.sinkEntry h sel ZI.GenericOrigin srcC ea
    let cdmap = M.singleton sel des
    ZI.writeCD h (Just "Generated with tacview-filter") cdmap
