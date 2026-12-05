module Day05.Main (day05) where

import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Runtime (printRuntime)
import Control.Monad (when)
import Control.Parallel.Strategies (parMap, rseq)
import Data.Char
import Data.List (group, sort, sortOn, subsequences)
import Data.List.Extra (dropEnd1, maximumOn, minimumOn, replace, splitOn)
import Data.List.Unique
import Data.Map (Map)
import Data.Map qualified as M
import Data.Matrix (Matrix)
import Data.Matrix qualified as Mat
import Data.Maybe
import Data.Set (Set)
import Data.Set qualified as S
import Data.Tuple.Extra
import Debug.Trace
import Numeric

data Op = Oct | Bksp | Append (Int) | Mult (Int) | Div (Int) | Replace {src :: Int, dst :: Int} deriving (Show, Eq)

readOp :: String -> Op
readOp "[oct]" = Oct
readOp "[bksp]" = Bksp
readOp ('[' : '*' : l) = Mult (read $ dropEnd1 l)
readOp ('[' : '/' : l) = Div (read $ dropEnd1 l)
readOp ('[' : l)
  | '-' `elem` l = Replace s d
  | otherwise = Append (read $ dropEnd1 l)
  where
    s = read $ takeWhile isDigit l
    d = read . takeWhile isDigit . drop 2 $ dropWhile isDigit l
readOp str = error ("Unknown str: " ++ show str)

type Input = [Op]

type Output = Int

parseInput :: String -> Input
parseInput = map readOp . splitOn " " . filter (/= '\n')

exec :: String -> Op -> String
exec s = validate . _exec
  where
    validate ns
      | ns == "" = "0"
      | length ns > 4 = s
      | otherwise = ns
    _exec Oct = showOct (read s :: Int) ""
    _exec Bksp = dropEnd1 s
    _exec (Append a) = s ++ show a
    _exec (Mult a) = show $ (read s) * a
    _exec (Div a) = show $ div (read s) a
    _exec (Replace sr de) = replace (show sr) (show de) s

getPossibilities :: Input -> (Set String, Set String) -> (Set String, Set String)
getPossibilities ops (seen, curr) = (S.union seen nSeen, S.difference nSeen seen)
  where
    nSeen :: Set String
    nSeen = S.fromList . concatMap (\c -> map (exec c) ops) $ S.toAscList curr

getValues :: Input -> [(Set String, Set String)]
getValues ops = iterate (getPossibilities ops) $ dupe (S.singleton "0")

cleanRes :: [(Set String, Set String)] -> Output
cleanRes = sum . S.toAscList . S.map read . last . map fst

part1 :: Input -> Output
part1 = cleanRes . take 4 . getValues

part2 :: Input -> Output
part2 = cleanRes . takeWhile (not . S.null . snd) . getValues

day05 :: [String] -> IO ()
day05 args = do
  let (help, input, p1, p2) = getDefaultFlags 2026 05 args

  if help
    then defaultUsage 2026 05
    else do
      content <- readFile input
      let inp = parseInput content
      when p1 $ printRuntime ((++) "2026/Day05 Part1: " . show) (return (part1 inp))
      when p2 $ printRuntime ((++) "2026/Day05 Part2: " . show) (return (part2 inp))
