module Data.Tacview.Source (
    withSource,
    SourceLength (..),
    SourceProgress(..)
) where

import Codec.Archive.Zip
import Codec.Archive.Zip.Internal qualified as ZI
import Conduit qualified as C
import Control.Concurrent.Channel (Channel)
import Control.Concurrent.Channel.Split
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.ByteString qualified as BS
import Data.IORef
import Data.List (isSuffixOf)
import Data.Map.Strict qualified as M
import Data.Maybe
import Data.Tacview (zipExt, txtExt)
import Data.Tacview.Annotate
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Pipes
import Pipes.ByteString qualified as PB
import Pipes.Prelude qualified as P
import System.IO

newtype SourceLength = SourceLength { unLength :: Integer }

type ByteProducer = Producer BS.ByteString IO ()

withBytes :: Maybe FilePath -> (ByteProducer -> Maybe SourceLength -> IO r) -> IO r
withBytes mfp f = case mfp of
    Nothing -> f PB.stdin Nothing
    Just fp
        | zipExt `isSuffixOf` fp -> withZip fp $ \src -> f src . Just
        | txtExt `isSuffixOf` fp -> withTxt fp f
        | otherwise -> fail "expected a .zip.acmi or .txt.acmi file"

withTxt :: FilePath -> (ByteProducer -> Maybe SourceLength -> IO r) -> IO r
withTxt fp f = withBinaryFile fp ReadMode $ \h -> do
    -- A named pipe has no size.
    len <- try @IOException $ hFileSize h
    f (PB.fromHandle h) $ either (const Nothing) (Just . SourceLength) len

withZip :: FilePath -> (ByteProducer -> SourceLength -> IO r) -> IO r
withZip z f = withBinaryFile z ReadMode $ \h -> do
    -- The zip library opens the path again to read the directory.
    e <- withArchive z getEntries
    when (M.null e) $ error "empty ZIP archive!"
    let des = snd . head $ M.toList e
    f (zipBytes h des) (SourceLength $ fromIntegral des.edUncompressedSize)
  where
    -- The zip library only gives us a conduit.
    -- It wants ResourceT, but registers nothing there when we give it the handle,
    -- so it is safe to run ResourceT separately for each step.
    zipBytes :: Handle -> EntryDescription -> ByteProducer
    zipBytes h des = C.runConduit $
        C.transPipe (lift . C.runResourceT) (ZI.sourceEntryFromHandle z h des True)
            C..| C.awaitForever (lift . yield)

data SourceProgress = SourceProgress {
    bytes:: IORef Integer,
    lines :: IORef Integer
}

withSource :: Channel c
    => Maybe FilePath
    -> ((Writer c Text -> IO ()) -> Maybe SourceLength -> SourceProgress -> IO r)
    -> IO r
withSource mfp f = withBytes mfp $ \src len -> do
    prog <- SourceProgress <$> newIORef 0 <*> newIORef 0
    let countBytes b =
            atomicModifyIORef' prog.bytes $ \p -> (p + fromIntegral (BS.length b), ())
        go c l = do
            atomically $ writeChannel' c l
            atomicModifyIORef' prog.lines $ \p -> (p + 1, ())
        run c = whileIO ("while reading " <> fromMaybe "stdin" mfp) $
            runEffect $ for (decodeLines $ src >-> P.chain countBytes) (lift . go c)
    f run len prog

-- | Splits UTF-8 bytes into lines.
--
-- This takes a 'Producer' instead of being a 'Pipe' because a 'Pipe' can't see the end of its input,
-- and we must emit a last line that has no newline.
decodeLines :: ByteProducer -> Producer Text IO ()
decodeLines = loop BS.empty where
    loop partial src = lift (next src) >>= \case
        Left () -> emit partial
        Right (b, rest) -> do
            -- Join these first. The backslash and its line break can come in different chunks.
            let (complete, partial') = splitAfterLastLine $ partial <> b
            emit complete
            loop partial' rest
    emit b = either (lift . throwIO) (each . joinEscaped . T.lines) $ T.decodeUtf8' b

-- | Split after the last line break that isn't escaped.
splitAfterLastLine :: BS.ByteString -> (BS.ByteString, BS.ByteString)
splitAfterLastLine b = go b where
    go s = case BS.elemIndexEnd 10 s of
        Nothing -> (BS.empty, b)
        Just i
            | any (`BS.isSuffixOf` before) ["\\", "\\\r"] -> go before
            | otherwise -> BS.splitAt (i + 1) b
            where before = BS.take i s

-- | Join each line that ends with an escaped line break to the next one.
joinEscaped :: [Text] -> [Text]
joinEscaped (x : y : xs)
    | any (`T.isSuffixOf` x) ["\\", "\\\r"] = joinEscaped $ (x <> "\n" <> y) : xs
    | otherwise = x : joinEscaped (y : xs)
joinEscaped rest = rest
