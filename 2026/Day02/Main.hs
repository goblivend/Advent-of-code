module Day02.Main (day02) where

import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Runtime (printRuntime)
import Control.Monad (when)
import Data.List (elemIndex, sort)
import Data.Maybe (catMaybes)
import Data.Tuple.Extra (dupe, first)

infixr 8 .:

(.:) :: (c -> d) -> (a -> b -> c) -> a -> b -> d
(.:) f g = \x y -> f (g x y)

type Input = [Int]

type Output = Int

parseInput :: String -> Input
parseInput = catMaybes . map ((flip elemIndex) "oygbvr")

travel :: Int -> Int -> Int
travel = ((+) 1) . (`mod` 6) . ((+) (-1)) .: (flip (-))

part1 :: Input -> Output
part1 = sum . uncurry (zipWith travel) . first (-1 :) . dupe

part2 :: Input -> Output
part2 = part1 . reverse . sort

day02 :: [String] -> IO ()
day02 args = do
  let (help, input, p1, p2) = getDefaultFlags 2026 02 args

  if help
    then defaultUsage 2026 02
    else do
      content <- readFile input
      let inp = parseInput content
      when p1 $ printRuntime ((++) "2026/Day02 Part1: " . show) (return (part1 inp))
      when p2 $ printRuntime ((++) "2026/Day02 Part2: " . show) (return (part2 inp))
