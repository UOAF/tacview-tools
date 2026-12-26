module Main where

import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Concurrent.Channel (Channel)
import Control.Concurrent.Channel.Split (Reader, Writer, consumeChannel, pipeline, writeChannel')
import Control.Concurrent.TBCQueue
import Control.Exception
import Control.Monad
import Data.IORef
import Data.Int
import Data.Ratio
import Data.Tacview
import Data.Tacview.CommandLine
import Data.Tacview.Ignores as Ignores
import Data.Tacview.Progress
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
                let describe = describeProgress linesWritten
                    progressThread = progress describe mlen readProgress
                        `onException` T.hPutStr stderr "\n\n"
                fl <- either id absurd <$> race filterPipeline progressThread
                finishProgress describe mlen readProgress -- Print 100%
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
        T.pack $ showFFloat @Double (Just 2) (realToFrac $ o % max 1 i * 100) "% original size)"
        ]
    let perSec = fromIntegral i / toRational dt
    T.hPutStrLn stderr $ T.show @Int64 (round perSec) <> " lines/second"

-- Need an easy channel combinator for this
rewrites :: Channel c => Reader c ParsedLine -> Writer c ParsedLine -> IO ()
rewrites src sink = consumeChannel src $ \p -> do
    atomically $ writeChannel' sink $ rewrite p

describeProgress :: IORef Int64 -> Describe
describeProgress o i mdone = do
    o' <- readIORef o
    pure $ mconcat [
        T.show o',
        "/",
        T.show i,
        " lines out/in (",
        T.show $ percent o' i,
        "% original size",
        maybe "" (\d -> ", " <> T.show d <> "% done") mdone,
        ")"
        ]
