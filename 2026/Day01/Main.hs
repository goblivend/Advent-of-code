module Day01.Main (day01) where

import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Runtime (printRuntime)
import Control.Monad (when)
import Data.List (group, sort, sortOn)
import Data.Tuple.Extra ((&&&))

type Input = [(Int, Int)]

type Output = Int

parseInput :: String -> Input
parseInput = sortOn fst . map (length &&& head) . group . sort . map read . lines

part1 :: Input -> Output
part1 = product . take 3 . map snd . reverse

part2 :: Input -> Output
part2 = product . take 3 . map snd

day01 :: [String] -> IO ()
day01 args = do
  let (help, input, p1, p2) = getDefaultFlags 2026 01 args

  if help
    then defaultUsage 2026 01
    else do
      content <- readFile input
      let inp = parseInput content
      when p1 $ printRuntime ((++) "2026/Day01 Part1: " . show) (return (part1 inp))
      when p2 $ printRuntime ((++) "2026/Day01 Part2: " . show) (return (part2 inp))
