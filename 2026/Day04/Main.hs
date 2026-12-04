module Day04.Main (day04) where

import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Runtime (printRuntime)
import Control.Monad (when)
import Control.Parallel.Strategies (parMap, rseq)
import Data.List (group, sort, sortOn, subsequences)
import Data.List.Extra (maximumOn, minimumOn)
import Data.Map qualified as M (adjust, delete, filter, fromAscList, keys, null, size, (!))
import Data.Maybe (fromJust, isJust, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as S
import Data.Tuple.Extra (first, second)
import Debug.Trace

type Input = [[Colors]]

type Output = Int

data Colors = Red | Orange | Yellow | Green | Blue | Violet | Any deriving (Ord, Eq, Show)

parseInput :: String -> Input
parseInput = map (map parseColor) . lines
  where
    parseColor 'r' = Red
    parseColor 'o' = Orange
    parseColor 'y' = Yellow
    parseColor 'g' = Green
    parseColor 'b' = Blue
    parseColor 'v' = Violet
    parseColor '?' = Any
    parseColor c = error ("color not taken into account:" ++ show c)

shortest :: [Colors] -> Int
shortest cs = head $ filter isMatch [1 ..]
  where
    ncs = length cs
    mcs = M.fromAscList $ zip [1 ..] $ map fillAny $ map S.singleton cs
    fillAny s
      | Any `S.member` s = S.fromList [Red, Orange, Yellow, Green, Blue, Violet]
      | otherwise = s
    isMatch n = all matchs [1 .. n]
      where
        matchs i = not . S.null $ foldl1 S.intersection [mcs M.! (i + n * j) | j <- [0 .. div ncs n], i + n * j <= ncs]

part1 :: Input -> Output
part1 = sum . map shortest

part2 :: Input -> Int
part2 = shortest . concat

day04 :: [String] -> IO ()
day04 args = do
  let (help, input, p1, p2) = getDefaultFlags 2026 04 args

  if help
    then defaultUsage 2026 04
    else do
      content <- readFile input
      let inp = parseInput content
      when p1 $ printRuntime ((++) "2026/Day04 Part1: " . show) (return (part1 inp))
      when p2 $ printRuntime ((++) "2026/Day04 Part2: " . show) (return (part2 inp))
