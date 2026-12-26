{-# LANGUAGE StrictData #-}
module Main where

import Control.Concurrent.Async
import Control.Concurrent.Channel (Channel)
import Control.Concurrent.Channel.Split
import Control.Concurrent.TBCQueue
import Control.Exception
import Control.Monad
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HM
import Data.Int
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe
import Data.Ord (Down(..))
import Data.Tacview
import Data.Tacview.CommandLine
import Data.Tacview.Progress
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
import System.IO

newtype Args = Args {
    zipInput :: Maybe FilePath
}

parseArgs :: Parser Args
parseArgs = Args <$> parseZipIn where
    parseZipIn :: Parser (Maybe FilePath)
    parseZipIn = optional . strArgument $ mconcat [
        help "ACMI to examine. Otherwise reads from stdin",
        metavar "recording.zip.acmi"
        ]

main :: IO ()
main = do
    -- lol IO
    hSetBuffering stdin $ BlockBuffering Nothing
    hSetBuffering stdout $ BlockBuffering Nothing
    hSetBuffering stderr $ BlockBuffering Nothing

    runMain "Prints update rates and line counts for each type of object in an ACMI file" parseArgs run

run :: Args -> IO ()
run Args{..} = do
    start <- getTime Monotonic
    stats <- Tacview.withSource zipInput $ \src mlen readProgress -> do
        let go = snd <$> pipeline (newTBCQueueIO 1024) src runStats
        s <- either id absurd <$> race go (progress describeProgress mlen readProgress)
        finishProgress describeProgress mlen readProgress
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
    numDeltas :: Int64 -- ...to get the average
}

initStats :: Double -> DeltaStats
initStats dt = assert (dt >= 0) DeltaStats{..} where
    minDelta = dt
    maxDelta = dt
    totalDelta = dt
    numDeltas = 1 :: Int64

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

printCounts :: HashMap Text Int64 -> IO ()
printCounts cs = do
    let cs' = HM.toList cs
        total = sum $ fmap snd cs'
        scs = sortOn (Down . snd) cs'
    T.putStrLn $ "Counts (" <> T.show total <> " lines total):"
    let line (k, v) = T.show (percent v total) <> "% " <> k <> " (" <> T.show v <> " lines)"
    mapM_ T.putStrLn $ fmap line scs

data ObjectState = ObjectState {
    lastSeen :: Double,
    tacType :: Maybe Text
}

data StatState = StatState {
    currentTime :: Double,
    liveObjects :: TacIdMap ObjectState,
    deltaStats :: Map Text DeltaStats,
    counts :: HashMap Text Int64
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

describeProgress :: Describe
describeProgress i mdone = pure $ mconcat [
    "Read ",
    T.show i,
    " lines",
    maybe "" (\d -> " (" <> T.show d <> "% done)") mdone
    ]
