module AOC2026.Day02 (day02) where

import           Data.Bifunctor (bimap, second)
import           Data.List (foldl', sort, sortOn)
import           Data.List.Split (chunksOf, splitOn)
import qualified Data.Map.Strict as M
import           Data.Maybe (fromJust, fromMaybe, mapMaybe)
import           Data.Ord (Down (..))
import qualified Data.Set as S
import qualified Data.Vector as V
import           Debug.Trace (trace, traceShow)

import           Lib (Day (..), between, count, freqMap, indexed, pair, readInt)

day02 :: Day String Int
day02 = Day
    { parseInput = takeWhile (/= '\n')
    , solvePartA = solveA
    , solvePartB = solveB
    , showOutput = show
    }

waypointM :: M.Map Char Int
waypointM = M.fromList
  [ ('r', 0)
  , ('o', 1)
  , ('y', 2)
  , ('g', 3)
  , ('b', 4)
  , ('v', 5)
  ]

getWaypoint :: Char -> Int
getWaypoint = fromJust . (flip M.lookup) waypointM

dist :: Char -> Char -> Int
dist x y = 1 + ((getWaypoint y) - (getWaypoint x) - 1) `mod` 6

solveA :: String -> Int
solveA = snd . foldl' (\(x, d) y -> (y, d + (dist x y))) ('r', 0)

solveB :: String -> Int
solveB = solveA . sortOn (Down . dist 'r')
