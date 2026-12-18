{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}

-- | Selectable performance experiments, raw samples, and independent reporting.
module Main where

import Circuit.Meter (Nanos (..), nShot, timeIO)
import Circuit.Stats.Quantiles (exactMedian, exactQuantile)
import Control.Monad (forM, forM_, replicateM_, unless, void, when)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (comparing)
import Options.Applicative
import System.Clock (Clock (MonotonicRaw), getTime)
import System.Exit (die, exitFailure)
import System.IO.Error (tryIOError)
import System.Mem (performGC)
import Text.Printf (printf)
import Text.Read (readMaybe)
import Workload
  ( Evaluation (..),
    SumAlgorithm (..),
    algorithmFromName,
    algorithmName,
    mkWorkload,
    workloadAction,
  )
import Prelude

type Experiment stat = IO stat

type SizedExperiment stat = Int -> IO stat

data Command
  = SumCommand Bool SumAlgorithm
  | TicksCommand Bool SumAlgorithm Evaluation

data Statistic = Best | Median | Average

data ReportOptions = ReportOptions
  { reportRuns :: Int,
    reportWarmup :: Int,
    reportLength :: Int,
    reportStatistic :: Statistic,
    reportGolden :: FilePath,
    reportRecord :: Bool,
    reportNoCheck :: Bool,
    reportDumpPath :: FilePath,
    reportDump :: Bool,
    reportGC :: Bool,
    reportOrder :: Bool,
    reportOrderLowest :: Int,
    reportOrderDivisor :: Double,
    reportError :: Double,
    reportWarning :: Double,
    reportImproved :: Double
  }

data Options = Options
  { optionsCommand :: Command,
    optionsReport :: ReportOptions
  }

commandP :: Parser Command
commandP =
  hsubparser
    ( command "sum" (info (SumCommand <$> allAlgorithmsP <*> algorithmP) (progDesc "Measure a sum recursion variant"))
        <> command
          "ticks"
          ( info
              (TicksCommand <$> allAlgorithmsP <*> algorithmP <*> evaluationP)
              (progDesc "Measure a sum variant at a chosen evaluation boundary")
          )
    )

allAlgorithmsP :: Parser Bool
allAlgorithmsP = switch (long "all-algorithms" <> help "Run every sum algorithm explicitly")

algorithmP :: Parser SumAlgorithm
algorithmP =
  option
    (maybeReader algorithmFromName)
    ( long "algorithm"
        <> short 'a'
        <> value SumFuse
        <> showDefaultWith algorithmName
        <> help "sumTail, sumFlip, sumCo, sumFoldr, sumCata, sumFuse, sumMono, sumPoly, and others"
    )

evaluationP :: Parser Evaluation
evaluationP =
  option
    ( maybeReader
        ( \case
            "lazy" -> Just Lazy
            "whnf" -> Just WHNF
            "nf" -> Just NF
            _ -> Nothing
        )
    )
    (long "evaluation" <> short 'e' <> value WHNF <> help "lazy, whnf, or nf")

statisticP :: Parser Statistic
statisticP =
  flag' Best (long "best" <> help "Report the lower decile")
    <|> flag' Median (long "median" <> help "Report the median")
    <|> flag' Average (long "average" <> help "Report the average")
    <|> pure Best

reportP :: Parser ReportOptions
reportP =
  ReportOptions
    <$> option auto (long "runs" <> short 'n' <> value 1000 <> showDefault <> help "Measurements per experiment")
    <*> option auto (long "warmup" <> short 'w' <> value 1000 <> showDefault <> help "Clock warmup iterations")
    <*> option auto (long "length" <> short 'l' <> value 1000 <> showDefault <> help "Input size")
    <*> statisticP
    <*> option str (long "golden" <> short 'g' <> value "other/perf-explore.perf" <> showDefault <> help "Golden summary path")
    <*> switch (long "record" <> short 'r' <> help "Write the golden summary")
    <*> switch (long "nocheck" <> help "Do not compare with the golden summary")
    <*> option str (long "dumppath" <> value "other/perf-explore.map" <> showDefault <> help "Raw sample dump path")
    <*> switch (long "dump" <> help "Write raw samples")
    <*> switch (long "gc" <> help "Run GC before each measured experiment")
    <*> switch (long "order" <> short 'o' <> help "Estimate complexity across input sizes")
    <*> option auto (long "orderlowest" <> value 10 <> showDefault <> help "Smallest order input size")
    <*> option auto (long "orderdivisor" <> value 9 <> showDefault <> help "Divisor between order input sizes")
    <*> option auto (long "error" <> value 0.2 <> showDefault <> help "Regression ratio that fails the run")
    <*> option auto (long "warning" <> value 0.05 <> showDefault <> help "Regression ratio that warns")
    <*> option auto (long "improved" <> value 0.05 <> showDefault <> help "Improvement ratio to report")

optionsP :: Parser Options
optionsP = Options <$> commandP <*> reportP

validateOptions :: Options -> IO Options
validateOptions opts
  | reportRuns rep <= 0 = die "--runs must be positive"
  | reportWarmup rep < 0 = die "--warmup cannot be negative"
  | reportLength rep <= 0 = die "--length must be positive"
  | reportOrderLowest rep < 0 = die "--orderlowest cannot be negative"
  | reportOrderDivisor rep <= 1 = die "--orderdivisor must exceed one"
  | any (< 0) [reportError rep, reportWarning rep, reportImproved rep] = die "Comparison thresholds cannot be negative"
  | otherwise = pure opts
  where
    rep = optionsReport opts

statisticName :: Statistic -> String
statisticName Best = "best"
statisticName Median = "median"
statisticName Average = "average"

statistic :: Statistic -> [Nanos] -> Maybe Nanos
statistic _ [] = Nothing
statistic Best samples = exactQuantile 0.1 samples
statistic Median samples = exactMedian samples
statistic Average samples = Just (sum samples `div` fromIntegral (length samples))

warmup :: Int -> IO ()
warmup n = replicateM_ n (void (getTime MonotonicRaw))

measure :: Int -> Evaluation -> SumAlgorithm -> SizedExperiment [Nanos]
measure runs evaluation algorithm size = do
  let measuredAction = workloadAction (mkWorkload evaluation algorithm size)
  result <- nShot runs (timeIO (const measuredAction)) ()
  case result of
    Just (samples, _) -> pure samples
    Nothing -> die "A measured experiment produced no samples"

experimentSuite :: Bool -> SumAlgorithm -> (SumAlgorithm -> SizedExperiment [Nanos]) -> [(String, SizedExperiment [Nanos])]
experimentSuite allAlgorithms selected run =
  [(algorithmName algorithm, run algorithm) | algorithm <- algorithms]
  where
    algorithms = if allAlgorithms then [minBound .. maxBound] else [selected]

reportMain :: ReportOptions -> [(String, SizedExperiment [Nanos])] -> IO ()
reportMain opts experiments = do
  let sizes =
        if reportOrder opts
          then makeNs (reportLength opts) (reportOrderDivisor opts) (reportOrderLowest opts)
          else [reportLength opts]
  observations <- forM experiments $ \(name, experiment) ->
    forM sizes $ \size -> do
      when (reportGC opts) performGC
      warmup (reportWarmup opts)
      samples <- experiment size
      pure (name, size, samples)
  reported <- forM observations $ \rows ->
    forM rows $ \(name, size, samples) ->
      case statistic (reportStatistic opts) samples of
        Nothing -> die "A measured experiment produced no samples"
        Just statValue -> pure (name, size, samples, statValue)
  let flat = concat reported
      raw = Map.fromList [(resultKey name size, samples) | (name, size, samples, _) <- flat]
      summary = Map.fromList [(resultKey name size, statValue) | (name, size, _, statValue) <- flat]
  forM_ flat $ \(name, size, _, statValue) ->
    printf "%s %s=%d\n" (resultKey name size) (statisticName (reportStatistic opts)) (unNanos statValue)
  when (reportDump opts) (writeFile (reportDumpPath opts) (show raw <> "\n"))
  reportGoldenSummary opts summary
  when (reportOrder opts) $
    forM_ (zip experiments reported) $ \((name, _), rows) -> do
      let points = [(size, statValue) | (_, size, _, statValue) <- rows]
          (order, factor) = estimateOrder points
      printf "%s order %.3f * O(%s)\n" name factor (show order)

resultKey :: String -> Int -> String
resultKey name size = name <> "@" <> show size

reportGoldenSummary :: ReportOptions -> Map String Nanos -> IO ()
reportGoldenSummary opts current = do
  unless (reportNoCheck opts) $ do
    previous <- tryIOError (readFile (reportGolden opts))
    case previous of
      Left _ ->
        unless (reportRecord opts) (putStrLn "No golden summary found; use --record to create one")
      Right contents -> case readMaybe contents of
        Nothing -> putStrLn "Golden summary could not be read"
        Just old -> compareGolden opts old current
  when (reportRecord opts) (writeFile (reportGolden opts) (show current <> "\n"))

compareGolden :: ReportOptions -> Map String Nanos -> Map String Nanos -> IO ()
compareGolden opts old current = do
  notes <- forM (Map.toList current) $ \(name, new) -> do
    case Map.lookup name old of
      Nothing -> do
        printf "%s new result %d\n" name (unNanos new)
        pure False
      Just oldValue -> do
        let note = comparisonNote opts oldValue new
        printf "%s old=%d new=%d %s\n" name (unNanos oldValue) (unNanos new) note
        pure (note == "degraded")
  when (or notes) exitFailure

comparisonNote :: ReportOptions -> Nanos -> Nanos -> String
comparisonNote opts old new
  | old == 0 = if new == 0 then "" else "new result"
  | ratio > 1 + reportError opts = "degraded"
  | ratio > 1 + reportWarning opts = "slightly-degraded"
  | ratio < 1 - reportImproved opts = "improvement"
  | otherwise = ""
  where
    ratio = fromIntegral new / fromIntegral old :: Double

makeNs :: Int -> Double -> Int -> [Int]
makeNs initial divisor lowest = go initial []
  where
    go n acc
      | n <= lowest = n : acc
      | otherwise = go (floor (fromIntegral n / divisor)) (n : acc)

data O = N3 | N2 | N32 | NLogN | N1 | N12 | LogN | N0
  deriving (Eq, Show, Enum, Bounded)

promote :: O -> Double -> Double
promote order n = case order of
  N3 -> n ^ (3 :: Int)
  N2 -> n ^ (2 :: Int)
  N32 -> n ** 1.5
  NLogN -> if n <= 1 then 0 else n * log n
  N1 -> n
  N12 -> sqrt n
  LogN -> if n <= 1 then 0 else log n
  N0 -> 1

estimateOrder :: [(Int, Nanos)] -> (O, Double)
estimateOrder points = List.minimumBy (comparing residual) candidates
  where
    (lastN, lastM) = last points
    n = fromIntegral lastN
    m = fromIntegral lastM
    candidates = [(order, m / promote order n) | order <- [minBound .. maxBound]]
    residual (order, factor) =
      sum
        [ abs (fromIntegral measurement - factor * promote order (fromIntegral size))
        | (size, measurement) <- points
        ]

main :: IO ()
main = do
  opts <- execParser (info (optionsP <**> helper) fullDesc) >>= validateOptions
  let rep = optionsReport opts
  case optionsCommand opts of
    SumCommand allAlgorithms selected ->
      reportMain rep (experimentSuite allAlgorithms selected (measure (reportRuns rep) WHNF))
    TicksCommand allAlgorithms selected evaluation ->
      reportMain rep (experimentSuite allAlgorithms selected (measure (reportRuns rep) evaluation))
