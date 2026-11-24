module Day09.Main (day09) where

import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Runtime (printRuntime)
import Control.Monad (when)
import Control.Parallel.Strategies (parMap, rseq)
import Data.List (group, sort, sortOn, subsequences)
import Data.List.Extra (maximumOn, minimumOn)
import Data.Map (Map)
import Data.Map qualified as M (adjust, delete, filter, fromAscList, keys, null, size, (!))
import Data.Maybe (fromJust, isJust, listToMaybe)
import Data.Tuple.Extra (first, second)

type Input = Int

type Output = Int

parseInput :: String -> Input
parseInput = const 24

part1 :: Input -> Output
part1 = const 42

part2 :: Input -> Int
part2 = const 42

day09 :: [String] -> IO ()
day09 args = do
  let (help, input, p1, p2) = getDefaultFlags 2026 09 args

  if help
    then defaultUsage 2026 09
    else do
      content <- readFile input
      let inp = parseInput content
      when p1 $ printRuntime ((++) "2026/Day09 Part1: " . show) (return (part1 inp))
      when p2 $ printRuntime ((++) "2026/Day09 Part2: " . show) (return (part2 inp))
