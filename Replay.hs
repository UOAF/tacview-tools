module Main where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Channel (Channel)
import Control.Concurrent.Channel.Split
import Control.Concurrent.TBCQueue
import Control.Monad
import Data.Fixed
import Data.Tacview (parseTime)
import Data.Tacview.CommandLine
import Data.Tacview.Source qualified as Tacview
import Data.Tacview.Warn
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T
import Options.Applicative
import System.Clock.Seconds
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
    hSetBuffering stdout $ BlockBuffering Nothing
    hSetBuffering stdin $ BlockBuffering Nothing
    hSetBuffering stderr $ BlockBuffering Nothing

    runMain "Replays ACMI files at the rate they were recorded" parseArgs run

run :: Args -> IO ()
run Args{..} = Tacview.withSource zipInput $ \src _ _ ->
    void $ pipeline (newTBCQueueIO 1024) src delay

delay :: Channel c => Reader c Text -> IO ()
delay source = withBadLines $ \bad -> void $ stateConsumeChannel source Nothing $ \ !mdelta l ->
    if T.isPrefixOf "#" l
        then case parseTime l of
          Left why -> mdelta <$ bad why l
          Right t -> do
            hFlush stdout
            now <- getTime Monotonic
            nd <- case mdelta of
                -- If we don't have it yet,
                -- get the difference between now and the first timestamp.
                Nothing -> pure . Just $ realToFrac now - t
                -- Once we have it, apply that offset to the timestamp
                -- and sleep until then.
                Just d -> do
                    let sleepFor = (t + d) - realToFrac now :: Double
                    threadDelay . d2micro $ sleepFor
                    pure mdelta
            nd <$ T.putStrLn l
        else mdelta <$ T.putStrLn l

d2micro :: Double -> Int
d2micro d = fromIntegral m where
    MkFixed m = realToFrac d :: Micro
