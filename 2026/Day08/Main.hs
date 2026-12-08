module Day08.Main (day08) where

import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Runtime (printRuntime)
import Control.Monad (when)
import Control.Parallel.Strategies (parMap, rseq)
import Data.List (group, sort, sortOn, subsequences)
import Data.List.Extra (maximumOn, minimumOn, splitOn)
import Data.Map (Map)
import Data.Map qualified as M (adjust, delete, empty, filter, fromAscList, insert, keys, member, null, size, (!))
import Data.Maybe (fromJust, isJust, listToMaybe)
import Data.Tuple.Extra (first, second)
import Debug.Trace

type Input = (String, Int, Int)

type Output = Int

parseInput :: String -> Input
parseInput str = (seed, read start, read len)
  where
    [_ : seed : _, _ : start : _, _ : len : _] = map (splitOn ": ") $ lines str

fill (string, start, len) i
  | (length string > start + len) = string
  | otherwise = fill (nstr, start, len) (i + 1)
  where
    usefull = take i $ drop (i - 1) $ string
    nstr = string ++ (reverse usefull)

-- part1 :: Input -> Output
part1 (seed, start, len) = take len $ drop (start - 1) $ filled
  where
    filled = fill (seed, start, len) 1

binSearch minn maxn i
  | (minn + 1 == maxn) = minn
  | f midn > i = binSearch minn midn i
  | otherwise = binSearch midn maxn i
  where
    midn = div (minn + maxn) 2

f n = div (n * (n + 1)) 2

reverseEngineer :: String -> String -> Map Int Char -> Int -> Map Int Char
reverseEngineer seed filledSeed seen i
  | i `M.member` seen = seen
  | i < length filledSeed = M.insert i (filledSeed !! i) seen
  | otherwise = trace ("(i, newI, c, n, 8, f n, f n + 8): " ++ show (i, newI, newSeen M.! newI, n, length seed, f n, f n + length seed)) M.insert i (newSeen M.! newI) newSeen --
  where
    newSeen :: Map Int Char
    newSeen = reverseEngineer seed filledSeed seen newI

    newI = n + (f n - (i)) + 2 * length seed
    n = binSearch 1 i (i - length seed)

-- part2 :: Input -> Int
part2 (seed, start, len) = map (reversed M.!) ids
  where
    reversed = foldl ((reverseEngineer seed (fill (seed, (length seed) * (length seed - 1), 0) 1))) (M.empty) ids
    ids = [start - 1 .. start + len - 2] -- map (+ 100000000000000)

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
