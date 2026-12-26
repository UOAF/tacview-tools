module Data.Tacview.Source (
    withSource,
    SourceLength (..),
    SourceProgress(..)
) where

import Control.Concurrent.Channel (Channel)
import Control.Concurrent.Channel.Split
import Control.Concurrent.STM
import Control.Exception
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.IORef
import Data.Int
import Data.List (isSuffixOf)
import Data.Maybe
import Data.Tacview (zipExt, txtExt)
import Data.Tacview.Annotate
import Data.Tacview.Warn
import Data.Tacview.Zip (Ending(..), withFirstFileEntry)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Pipes
import Pipes.ByteString qualified as PB
import Pipes.Prelude qualified as P
import System.IO

newtype SourceLength = SourceLength Int64

type ByteProducer = Producer BS.ByteString IO Ending

withBytes :: Maybe FilePath -> (ByteProducer -> Maybe SourceLength -> IO r) -> IO r
withBytes mfp f = case mfp of
    Nothing -> f (Complete <$ PB.stdin) Nothing
    Just fp
        | zipExt `isSuffixOf` fp -> withZip fp f
        | txtExt `isSuffixOf` fp -> withTxt fp f
        | otherwise -> fail "expected a .zip.acmi or .txt.acmi file"

withTxt :: FilePath -> (ByteProducer -> Maybe SourceLength -> IO r) -> IO r
withTxt fp f = withBinaryFile fp ReadMode $ \h -> do
    -- A named pipe has no size.
    len <- try @IOException $ hFileSize h
    f (Complete <$ PB.fromHandle h) $ either (const Nothing) (Just . SourceLength . fromIntegral) len

withZip :: FilePath -> (ByteProducer -> Maybe SourceLength -> IO r) -> IO r
withZip z f = withFirstFileEntry z $ \src len -> f src (SourceLength . fromIntegral <$> len)

data SourceProgress = SourceProgress {
    bytes:: IORef Int64,
    lines :: IORef Int64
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
        name = fromMaybe "stdin" mfp
        run c = whileIO ("while reading " <> name) $ do
            ending <- withBadLines $ \bad ->
                runEffect $ for (decodeLines bad $ src >-> P.chain countBytes) (lift . go c)
            case ending of
                Complete -> pure ()
                Truncated -> warn $ T.pack name <> " is truncated! Using what's there."
                Corrupt -> warn $ T.pack name <> " is corrupt! Some data may be wrong."
    f run len prog

-- | Splits UTF-8 bytes into lines.
--
-- This takes a 'Producer' instead of being a 'Pipe' because a 'Pipe' can't see the end of its input,
-- and we must emit a last line that has no newline.
--
-- Calls the given action with each line that isn't UTF-8, and skips it.
decodeLines :: (Text -> Text -> IO ()) -> ByteProducer -> Producer Text IO Ending
decodeLines bad = loop BS.empty where
    loop partial src = lift (next src) >>= \case
        -- The last line was cut somewhere, and half a line can fail to parse, or parse as a wrong value.
        Left Truncated -> pure Truncated
        Left ending -> ending <$ emit partial
        Right (b, rest) -> do
            -- Join these first. The backslash and its line break can come in different chunks.
            let (complete, partial') = splitAfterLastLine $ partial <> b
            emit complete
            loop partial' rest
    emit b = do
        ls <- case T.decodeUtf8' b of
            Right t -> pure $ T.lines t
            Left _ -> lift $ catMaybes <$> mapM decodeLine (BC.lines b)
        each $ joinEscaped ls
    decodeLine l = case T.decodeUtf8' l of
        Right t -> pure $ Just t
        Left _ -> Nothing <$ bad "not UTF-8" (T.decodeUtf8Lenient l)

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
