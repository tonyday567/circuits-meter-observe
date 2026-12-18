-- | Repeated Criterion/tasty-bench/Circuit.Meter parity over shared workload actions.
module Main where

import Circuit.Meter (Bracket (..), Nanos (..), clock, nShot, timeIO)
import Control.Monad (forM, replicateM, replicateM_, unless, void)
import Criterion qualified
import Criterion.Measurement qualified as CriterionMeasurement
import Criterion.Types (Measured (..))
import Data.List qualified as List
import Options.Applicative
import System.Exit (die, exitFailure)
import Test.Tasty (Timeout (NoTimeout))
import Test.Tasty.Bench qualified as TastyBench
import Text.Printf (printf)
import Workload
  ( Evaluation (NF),
    SumAlgorithm (SumFoldr, SumFuse, SumMono),
    algorithmName,
    mkWorkload,
    workloadAction,
    workloadChecksum,
  )
import Prelude

data Options = Options
  { optionRuns :: Int,
    optionRepetitions :: Int,
    optionWarmup :: Int,
    optionLength :: Int,
    optionTolerance :: Double
  }

optionsP :: Parser Options
optionsP =
  Options
    <$> option auto (long "runs" <> short 'n' <> value 40 <> showDefault <> help "Samples per harness and repetition")
    <*> option auto (long "repetitions" <> short 'r' <> value 5 <> showDefault <> help "Independent parity repetitions")
    <*> option auto (long "warmup" <> short 'w' <> value 100 <> showDefault <> help "Shared-action and clock warmup iterations")
    <*> option auto (long "length" <> short 'l' <> value 10000 <> showDefault <> help "Shared workload input size")
    <*> option auto (long "tolerance" <> short 't' <> value 2 <> showDefault <> help "Maximum symmetric ratio of harness medians")

validateOptions :: Options -> IO Options
validateOptions opts
  | optionRuns opts <= 0 = die "--runs must be positive"
  | optionRepetitions opts <= 0 = die "--repetitions must be positive"
  | optionWarmup opts < 0 = die "--warmup cannot be negative"
  | optionLength opts <= 0 = die "--length must be positive"
  | optionTolerance opts < 1 = die "--tolerance must be at least one"
  | otherwise = pure opts

median :: [Double] -> Double
median samples = sorted !! (length sorted `div` 2)
  where
    sorted = List.sort samples

symmetricRatio :: [Double] -> Double
symmetricRatio samples
  | smaller <= 0 = if larger <= 0 then 1 else 1 / 0
  | otherwise = larger / smaller
  where
    smaller = minimum samples
    larger = maximum samples

parityAlgorithms :: [SumAlgorithm]
parityAlgorithms = [SumFuse, SumMono, SumFoldr]

runOne :: Options -> Int -> SumAlgorithm -> IO Bool
runOne opts repetition algorithm = do
  let workload = mkWorkload NF algorithm (optionLength opts)
      expected = workloadChecksum workload
      measuredAction = workloadAction workload
      criterionBenchmark = Criterion.nfIO measuredAction
      tastyBenchmark = TastyBench.nfIO measuredAction
  replicateM_ (optionWarmup opts) (void measuredAction)
  replicateM_ (optionWarmup opts) (void (before clock))
  criterionChecksum <- measuredAction
  criterionSamples <-
    replicateM (optionRuns opts) $ do
      (measured, _) <- CriterionMeasurement.measure criterionBenchmark 1
      pure (measTime measured * 1e9)
  tastyChecksum <- measuredAction
  tastySamples <-
    replicateM (optionRuns opts) $
      (* 1e9) <$> TastyBench.measureCpuTime NoTimeout (TastyBench.RelStDev (1 / 0)) tastyBenchmark
  meterResult <- nShot (optionRuns opts) (timeIO (const measuredAction)) ()
  case meterResult of
    Nothing -> die "Circuit.Meter produced no samples despite positive --runs"
    Just (samples, meterChecksum) -> do
      let criterionMedian = median criterionSamples
          tastyMedian = median tastySamples
          meterMedian = median (map (fromIntegral . unNanos) samples)
          ratio = symmetricRatio [criterionMedian, tastyMedian, meterMedian]
          checksumsMatch = all (== expected) [criterionChecksum, tastyChecksum, meterChecksum]
          timingWithin = ratio <= optionTolerance opts
          resultVerdict = if checksumsMatch then "MATCH" else "MISMATCH"
          timingVerdict = if timingWithin then "WITHIN" else "OUTSIDE"
      printf
        "rep=%d %s criterion-wall-p50=%.0fns tasty-cpu-p50=%.0fns meter-wall-p50=%.0fns ratio=%.2fx checksum=%d/%d/%d expected=%d result=%s timing=%s\n"
        repetition
        (algorithmName algorithm)
        criterionMedian
        tastyMedian
        meterMedian
        ratio
        criterionChecksum
        tastyChecksum
        meterChecksum
        expected
        resultVerdict
        timingVerdict
      pure (checksumsMatch && timingWithin)

main :: IO ()
main = do
  opts <- execParser (info (optionsP <**> helper) fullDesc) >>= validateOptions
  printf
    "criterion+tasty-bench+Circuit.Meter parity: runs=%d repetitions=%d warmup=%d length=%d tolerance=%.2fx\n"
    (optionRuns opts)
    (optionRepetitions opts)
    (optionWarmup opts)
    (optionLength opts)
    (optionTolerance opts)
  putStrLn "workloads=sumFuse,sumMono,sumFoldr evaluation=nf; shared Workload.workloadAction and input"
  putStrLn "criterion=nfIO with independent Criterion.Measurement.measure wall-clock brackets"
  putStrLn "tasty-bench=nfIO with one-iteration measureCpuTime CPU-time brackets"
  putStrLn "meter=timeIO/nShot continuous wall-clock intervals; later samples include inter-commit work"
  putStrLn "verdict requires deterministic checksum equality and three-harness symmetric median ratio <= tolerance; exact timing equality is not claimed"
  outcomes <-
    forM [1 .. optionRepetitions opts] $ \repetition ->
      forM parityAlgorithms $ \algorithm ->
        runOne opts repetition algorithm
  let passed = all and outcomes
      rows = length (concat outcomes)
  printf "PARITY %s rows=%d tolerance=%.2fx\n" (if passed then "PASS" else "FAIL" :: String) rows (optionTolerance opts)
  unless passed exitFailure
