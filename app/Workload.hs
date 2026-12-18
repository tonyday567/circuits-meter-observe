{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Avoid lambda" #-}
{-# HLINT ignore "Eta reduce" #-}
{-# HLINT ignore "Redundant lambda" #-}
{-# HLINT ignore "Use foldr" #-}
{-# HLINT ignore "Use sum" #-}

-- | Shared sum workloads and evaluation boundaries for the Meter and Criterion paths.
module Workload
  ( Evaluation (..),
    SumAlgorithm (..),
    Workload (..),
    algorithmFromName,
    algorithmName,
    evaluateWith,
    mkWorkload,
    workloadAction,
    workloadChecksum,
  )
where

import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Data.Functor.Foldable (ListF (..), cata)
import Data.List qualified as List
import Prelude

data Evaluation = Lazy | WHNF | NF

data Workload = Workload
  { workloadAlgorithm :: SumAlgorithm,
    workloadEvaluation :: Evaluation,
    workloadInput :: Int
  }

mkWorkload :: Evaluation -> SumAlgorithm -> Int -> Workload
mkWorkload evaluation algorithm input = Workload algorithm evaluation input

-- | The deterministic result expected from every sum algorithm.
workloadChecksum :: Workload -> Int
workloadChecksum workload = n * (n + 1) `div` 2
  where
    n = workloadInput workload

-- | One shared action closes over one algorithm and one input for both harnesses.
workloadAction :: Workload -> IO Int
workloadAction workload =
  evaluateWith evaluation (sumAt algorithm size)
  where
    algorithm = workloadAlgorithm workload
    evaluation = workloadEvaluation workload
    size = workloadInput workload

evaluateWith :: (NFData a) => Evaluation -> a -> IO a
evaluateWith evaluation x = case evaluation of
  Lazy -> pure x
  WHNF -> evaluate x
  NF -> evaluate (force x)

data SumAlgorithm
  = SumTail
  | SumTailLazy
  | SumFlip
  | SumFlipLazy
  | SumCo
  | SumCoGo
  | SumCoCase
  | SumAux
  | SumFoldr
  | SumCata
  | SumSum
  | SumMono
  | SumPoly
  | SumLambda
  | SumF
  | SumFuse
  | SumFusePoly
  | SumFuseFoldl'
  | SumFuseFoldr
  deriving (Eq, Show, Enum, Bounded)

algorithmName :: SumAlgorithm -> String
algorithmName algorithm = case algorithm of
  SumTail -> "sumTail"
  SumTailLazy -> "sumTailLazy"
  SumFlip -> "sumFlip"
  SumFlipLazy -> "sumFlipLazy"
  SumCo -> "sumCo"
  SumCoGo -> "sumCoGo"
  SumCoCase -> "sumCoCase"
  SumAux -> "sumAux"
  SumFoldr -> "sumFoldr"
  SumCata -> "sumCata"
  SumSum -> "sumSum"
  SumMono -> "sumMono"
  SumPoly -> "sumPoly"
  SumLambda -> "sumLambda"
  SumF -> "sumF"
  SumFuse -> "sumFuse"
  SumFusePoly -> "sumFusePoly"
  SumFuseFoldl' -> "sumFuseFoldl'"
  SumFuseFoldr -> "sumFuseFoldr"

algorithmFromName :: String -> Maybe SumAlgorithm
algorithmFromName name = lookup name [(algorithmName algorithm, algorithm) | algorithm <- [minBound .. maxBound]]

sumAt :: SumAlgorithm -> Int -> Int
sumAt algorithm size = case algorithm of
  SumTail -> sumTail [1 .. size]
  SumTailLazy -> sumTailLazy [1 .. size]
  SumFlip -> sumFlip [1 .. size]
  SumFlipLazy -> sumFlipLazy [1 .. size]
  SumCo -> sumCo [1 .. size]
  SumCoGo -> sumCoGo [1 .. size]
  SumCoCase -> sumCoCase [1 .. size]
  SumAux -> sumAux [1 .. size]
  SumFoldr -> sumFoldr [1 .. size]
  SumCata -> sumCata [1 .. size]
  SumSum -> sumSum [1 .. size]
  SumMono -> sumMono [1 .. size]
  SumPoly -> sumPoly [1 .. size]
  SumLambda -> sumLambda [1 .. size]
  SumF -> sumF [1 .. size]
  SumFuse -> sumFuse size
  SumFusePoly -> sumFusePoly size
  SumFuseFoldl' -> sumFuseFoldl' size
  SumFuseFoldr -> sumFuseFoldr size

sumTail :: (Num a) => [a] -> a
sumTail = go 0
  where
    go acc [] = acc
    go acc (x : xs) = go (x + acc) $! xs

sumTailLazy :: (Num a) => [a] -> a
sumTailLazy = go 0
  where
    go acc [] = acc
    go acc (x : xs) = go (x + acc) $! xs

sumFlip :: (Num a) => [a] -> a
sumFlip xs0 = go xs0 0
  where
    go [] s = s
    go (x : xs) s = go xs $! x + s

sumFlipLazy :: (Num a) => [a] -> a
sumFlipLazy xs0 = go xs0 0
  where
    go [] s = s
    go (x : xs) s = go xs $ x + s

sumCo :: (Num a) => [a] -> a
sumCo [] = 0
sumCo (x : xs) = x + sumCo xs

sumCoGo :: (Num a) => [a] -> a
sumCoGo = go
  where
    go [] = 0
    go (x : xs) = x + go xs

sumCoCase :: (Num a) => [a] -> a
sumCoCase = \case
  [] -> 0
  (x : xs) -> x + sumCoCase xs

sumAux :: (Num a) => [a] -> a
sumAux = \case
  [] -> b
  (x : xs) -> f x (sumAux xs)
  where
    b = 0
    f x xs = x + xs

sumFoldr :: (Num a) => [a] -> a
sumFoldr xs = foldr (+) 0 xs

sumCata :: (Num a) => [a] -> a
sumCata = cata $ \case
  Nil -> 0
  Cons x acc -> x + acc

sumSum :: (Num a) => [a] -> a
sumSum = sum

sumMono :: [Int] -> Int
sumMono = List.foldl' (+) 0

sumPoly :: (Num a) => [a] -> a
sumPoly = List.foldl' (+) 0

sumLambda :: (Num a) => [a] -> a
sumLambda = \xs -> List.foldl' (+) 0 xs

sumF' :: (Num a) => a -> (a -> a) -> a -> a
sumF' x r = \ !a -> r (x + a)

sumF :: (Num a) => [a] -> a
sumF xs = foldr sumF' id xs 0

sumFuse :: Int -> Int
sumFuse x = sum [1 .. x]

sumFusePoly :: (Enum a, Num a) => a -> a
sumFusePoly x = sum [1 .. x]

sumFuseFoldl' :: Int -> Int
sumFuseFoldl' x = List.foldl' (+) 0 [1 .. x]

sumFuseFoldr :: Int -> Int
sumFuseFoldr x = foldr (+) 0 [1 .. x]
