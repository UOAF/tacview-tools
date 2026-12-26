module Data.Tacview.Progress (Describe, progress, finishProgress, percent) where

import Control.Concurrent (threadDelay)
import Control.Monad
import Data.IORef
import Data.Int
import Data.Ratio
import Data.Tacview.Source
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T
import Data.Void
import System.Console.ANSI
import System.IO

-- | Makes the text of the progress line from the number of lines read,
-- and the percentage of the input read if we know the input's length.
type Describe = Int64 -> Maybe Int64 -> IO Text

-- | Redraws the progress line until cancelled.
progress :: Describe -> Maybe SourceLength -> SourceProgress -> IO Void
progress describe mlen i = do
    T.hPutStr stderr "waiting for input..."
    hFlush stderr
    let waitForInput = do
            -- Polling is bad but I'll take it instead of busting out STM just yet.
            threadDelay 100000
            i' <- readIORef i.lines
            when (i' == 0) waitForInput
    waitForInput
    let go !n = do
            draw (spinny n) describe mlen i
            threadDelay 100000
            go (n + 1)

    go 0

-- | Draws the progress line one last time, without a spinner.
finishProgress :: Describe -> Maybe SourceLength -> SourceProgress -> IO ()
finishProgress = draw ' '

draw :: Char -> Describe -> Maybe SourceLength -> SourceProgress -> IO ()
draw spinner describe mlen i = do
    i' <- readIORef i.lines
    b <- readIORef i.bytes
    msg <- describe i' $ (\(SourceLength len) -> percent b len) <$> mlen
    T.hPutStr stderr $ mconcat [
        T.pack clearFromCursorToLineBeginningCode,
        "\r",
        T.cons spinner " ",
        msg
        ]
    hFlush stderr

spinny :: Int8 -> Char
spinny n = case n `mod` 4 of
    0 -> '|'
    1 -> '/'
    2 -> '-'
    _ -> '\\'

-- | The first number as a rounded percentage of the second, which can be 0.
percent :: Int64 -> Int64 -> Int64
percent n total = round $ n % max 1 total * 100
