module Day08.Main (day08) where

import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Runtime (printRuntime)
import Control.Monad (when)
import Control.Parallel.Strategies (parMap, rseq)
import Data.List (group, sort, sortOn, subsequences)
import Data.List.Extra (maximumOn, minimumOn, splitOn)
import Data.Map (Map)
import Data.Map qualified as M (adjust, delete, filter, fromAscList, keys, null, size, (!))
import Data.Maybe (fromJust, isJust, listToMaybe)
import Data.Tuple.Extra (first, second)
import Debug.Trace
import GHC.Num

type Input = (String, Integer, Integer)

type Output = String

parseInput :: String -> Input
parseInput input = (seed, read start, read len)
  where
    [_ : seed : _, _ : start : _, _ : len : _] = map (splitOn ": ") $ lines input

f n = div (n * (n + 1)) 2

binSearch minn maxn i
  | minn + 1 >= maxn = minn
  | f midn < i = binSearch midn maxn i
  | otherwise = binSearch minn midn i
  where
    midn = div (maxn + minn) 2

retro :: String -> Integer -> Char
retro seed id
  | id <= toInteger (length seed) = (seed !! (integerToInt id - 1))
  | otherwise = retro seed ni
  where
    ni = ((n - 1) * 2) - dn + 1
    fn = f (n - 1) + 1
    dn = iforn - fn
    iforn = id - toInteger (length seed)
    n = 1 + binSearch 0 iforn iforn

part1 :: Input -> Output
part1 (seed, start, len) = map (retro seed) $ ids
  where
    ids = take (integerToInt len) [start ..]

-- part2 :: Input -> Int
part2 (seed, start, len) = part1 (seed, start + 100000000000000, len)

day08 :: [String] -> IO ()
day08 args = do
  let (help, input, p1, p2) = getDefaultFlags 2026 08 args

  if help
    then defaultUsage 2026 08
    else do
      content <- readFile input
      let inp = parseInput content
      when p1 $ printRuntime ((++) "2026/Day08 Part1: " . show) (return (part1 inp))
      when p2 $ printRuntime ((++) "2026/Day08 Part2: " . show) (return (part2 inp))
