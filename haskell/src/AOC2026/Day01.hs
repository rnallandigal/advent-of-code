module AOC2026.Day01 (day01) where

import           Data.Bifunctor (bimap, second)
import           Data.Foldable (traverse_)
import           Data.List (foldl', sort, sortOn)
import           Data.List.Split (chunksOf, splitOn)
import qualified Data.Map.Strict as M
import           Data.Maybe (fromMaybe, mapMaybe)
import           Data.Ord (Down (..))
import qualified Data.Set as S
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as MV

import           Lib (Day (..), between, count, freqMap, indexed, pair, readInt)

{-
 -

# Simple: input: 1.146ms, A: 277.8us, B: 215.8us
input = map read . lines
day01a = product
    . map fst
    . take 3
    . reverse
    . sortOn snd
    . M.toList
    . freqMap

# Vector: input: 1.123ms, A: 172.4us (-38%), B: 27.98us (-87%)
freqVec :: [Int] -> V.Vector Int
freqVec xs = V.create $ do
    v <- MV.replicate (maximum xs + 1) 0
    v <$ traverse_ (MV.modify v (+1)) xs

day01a :: String -> String
day01a = .. . V.toList . V.indexed . freqVec

# Reverse sort: 1.134ms, A: 43.31us (-75%), B: 26.55us
day01a :: String -> String
day01a = show .. . sortOn (Down . snd) . .. lines

# Size-3 heap: 1.146ms, A: 16.14us (-62%), B: 18.41us (-31%)

 -}

day01 :: Day [Int] Int
day01 = Day
    { parseInput = map read . lines
    , solvePartA = solveA
    , solvePartB = solveB
    , showOutput = show
    }

freqVec :: [Int] -> V.Vector Int
freqVec xs = V.create $ do
    v <- MV.replicate (maximum xs + 1) 0
    v <$ traverse_ (MV.modify v (+1)) xs

type Heap a = (a, a, a)

heappush :: Ord a => Heap (Int, a) -> Int -> a -> Heap (Int, a)
heappush best@(a, b, c) xi xv
    | xv <= snd c  = best
    | xv >= snd a  = (x, a, b)
    | xv >= snd b  = (a, x, b)
    | otherwise    = (a, b, x)
  where
    x = (xi, xv)

heapProduct :: Heap (Int, a) -> Int
heapProduct ((a, _), (b, _), (c, _)) = a * b * c

solveA :: [Int] -> Int
solveA = heapProduct
    . V.ifoldl' heappush ((0, 0), (0, 0), (0, 0))
    . freqVec

solveB :: [Int] -> Int
solveB = heapProduct
    . V.ifoldl' push (empty, empty, empty)
    . freqVec
  where
    empty = (1, Down (maxBound, maxBound))
    push best _ 0 = best
    push best i x = heappush best i (Down (x, i))
