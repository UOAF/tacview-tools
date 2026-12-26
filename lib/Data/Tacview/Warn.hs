module Data.Tacview.Warn (warn, withLimitedWarn, withBadLines) where

import Control.Monad
import Data.IORef
import Data.Int
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T
import System.IO

warn :: Text -> IO ()
warn msg = do
    -- Add new lines since we might have printed progress on the current one.
    T.hPutStr stderr $ "\nwarning: " <> msg <> "\n"
    hFlush stderr

-- | Only warn the first few times, then print a count of the rest at the end.
--
-- A corrupt file can have thousands of the same problem.
withLimitedWarn :: Text -> ((Text -> IO ()) -> IO a) -> IO a
withLimitedWarn what f = do
    count <- newIORef (0 :: Int64)
    res <- f $ \msg -> do
        n <- readIORef count
        writeIORef count $! n + 1
        when (n < limit) . warn $ what <> msg
    n <- readIORef count
    when (n > limit) . warn $ what <> T.show (n - limit) <> " more times"
    pure res
  where
    limit = 10 :: Int64

-- | Provides an action that reports a line we can't use, given the reason and the line.
withBadLines :: ((Text -> Text -> IO ()) -> IO a) -> IO a
withBadLines f = withLimitedWarn "skipped bad line " $ \w ->
    -- show escapes control characters, which could otherwise garble the terminal.
    f $ \why l -> w $ T.show l <> ": " <> why
