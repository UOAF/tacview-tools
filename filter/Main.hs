module Main where

import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Concurrent hiding (yield)
import Control.Concurrent.Channel (Channel)
import Control.Concurrent.Channel.Split (Reader, Writer, consumeChannel, pipeline, writeChannel')
import Control.Concurrent.TBCQueue
import Control.Exception
import Control.Monad
import Data.IORef
import Data.Ratio
import Data.Tacview
import Data.Tacview.CommandLine
import Data.Tacview.Ignores as Ignores
import Data.Tacview.Sink qualified as Tacview
import Data.Tacview.Source
import Data.Tacview.Ingest qualified as Tacview
import Data.Tacview.Rewrite
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T
import Data.Void
import Numeric
import Options.Applicative
import System.Clock.Seconds
import System.Console.ANSI
import System.IO

import Delta

data Args = Args {
    zipInput :: Maybe FilePath,
    noProgress :: Bool
}

parseArgs :: Parser Args
parseArgs = Args <$> parseZipIn <*> parseNoProgress where
    parseZipIn :: Parser (Maybe FilePath)
    parseZipIn = optional . strArgument $ mconcat [
        help "ACMI to filter. Otherwise reads from stdin and writes to stdout",
        metavar "recording.zip.acmi"
        ]
    parseNoProgress = switch $ mconcat [
        long "no-progress",
        help "Suppress progress printed to stderr"
        ]


main :: IO ()
main = do
    -- lol IO
    hSetBuffering stderr $ BlockBuffering Nothing
    hSetBuffering stdin $ BlockBuffering Nothing
    hSetBuffering stdout $ BlockBuffering Nothing

    runMain "Ensmallens ACMI files" parseArgs runFilter

runFilter :: Args -> IO ()
runFilter Args{..} = do
    start <- getTime Monotonic

    -- Hoare Was Right.
    -- The program is pipelined (see Data.Concurrency.Channel):
    -- Major steps are run in their own task.
    -- They filters or modify lines, then pass the remainders to the next stage of the pipe.
    -- This parallelizes trivially; the runtime runs each task in a free thread.
    (FilteredLines f, i, o) <-
        Tacview.withIngest Tacview.MinifiedIds zipInput $ \src mlen readProgress ->
        Tacview.withSink zipInput $ \dst linesWritten -> do
        let pipe = pipeline (newTBCQueueIO 1024)
            thenDeltas sink = fst <$> pipe src (`deltas` sink)
            thenRewrites sink = fst <$> pipe thenDeltas (`rewrites` sink)
            filterPipeline = fst <$> pipe thenRewrites dst

        fl <- if noProgress
            then filterPipeline
            else do
                let progressThread = progress mlen readProgress linesWritten
                fl <- either id absurd <$> race filterPipeline progressThread
                printProgress mlen readProgress linesWritten Nothing -- Print 100%
                pure fl
        (fl, , ) <$> readIORef readProgress.lines <*> readIORef linesWritten

    end <- getTime Monotonic
    let dt = end - start
        dts = T.pack $ showFFloat (Just 2) (realToFrac dt :: Double) ""
    unless noProgress $ do
        -- Clear any progress bar
        T.hPutStr stderr . T.pack $ clearFromCursorToLineBeginningCode <> cursorDownLineCode 0
    T.hPutStrLn stderr $ "in " <> dts <> " seconds"
    T.hPutStrLn stderr $ T.show f <> " lines ignored"
    -- Hmm: https://gitlab.haskell.org/ghc/ghc/-/issues/22468
    -- https://github.com/haskell/core-libraries-committee/issues/112
    T.hPutStrLn stderr $ mconcat [
        T.show o,
        "/",
        T.show i,
        " total lines out/in (",
        T.pack $ showFFloat (Just 2) (realToFrac $ o % max 1 i * 100) "% original size)"
        ]
    let perSec = fromIntegral i / toRational dt
    T.hPutStrLn stderr $ T.show (round perSec :: Integer) <> " lines/second"

-- Need an easy channel combinator for this
rewrites :: Channel c => Reader c ParsedLine -> Writer c ParsedLine -> IO ()
rewrites src sink = consumeChannel src $ \p -> do
    atomically $ writeChannel' sink $ rewrite p

progress :: Maybe SourceLength -> SourceProgress -> IORef Integer -> IO Void
progress mlen i o = progress' mlen i o `onException` T.hPutStr stderr "\n\n"

progress' :: Maybe SourceLength -> SourceProgress -> IORef Integer -> IO Void
progress' mlen i o = do
    T.hPutStr stderr "waiting for input..."
    hFlush stderr
    let waitForInput = do
            -- Polling is bad but I'll take it instead of busting out STM just yet.
            threadDelay 100000
            i' <- readIORef i.lines
            when (i' == 0) waitForInput
    waitForInput
    let go !n = do
            printProgress mlen i o (Just n)
            threadDelay 100000
            go (n + 1)

    go 0

printProgress :: Maybe SourceLength -> SourceProgress -> IORef Integer -> Maybe Int -> IO ()
printProgress mlen i o mn = do
    i' <- readIORef i.lines
    b <- readIORef i.bytes
    o' <- readIORef o
    let cc = T.pack clearFromCursorToLineBeginningCode
        donePercent = case mlen of
            Just (SourceLength len) -> ", " <> T.show (round $ b % max 1 len * 100) <> "% done"
            Nothing -> ""
        compressedPercent = T.show $ round $ (o' % max 1 i') * 100
    T.hPutStr stderr $ mconcat [
        cc,
        "\r",
        T.cons (spinny mn) " ",
        T.show o',
        "/",
        T.show i',
        " lines out/in (",
        compressedPercent,
        "% original size",
        donePercent,
        ")"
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
