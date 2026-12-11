module Day11.Main (day11) where

import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Runtime (printRuntime)
import Control.Monad (when)
import Control.Parallel.Strategies (parMap, rseq)
import Data.Char
import Data.List (group, isPrefixOf, isSuffixOf, nub, sort, sortOn, subsequences)
import Data.List.Extra (maximumOn, minimumOn)
import Data.List.Split (splitOn)
import Data.Map (Map)
import Data.Map qualified as M (adjust, delete, filter, fromAscList, keys, null, size, (!))
import Data.Maybe (fromJust, isJust, listToMaybe)
import Data.Tuple.Extra (first, second)
import Debug.Trace

data Instruction = Add (Int) | Subtract (Int) deriving (Eq, Show, Ord)

data Cond = Lower (Int) | Higher (Int) deriving (Eq, Show, Ord)

type Input = [(Instruction, Maybe Cond)]

type Output = Int

parseInput :: String -> Input
parseInput = map (parseLine . splitOn " = ") . lines
  where
    parseCond "" = Nothing
    parseCond ('<' : _ : v) = Just (Lower (read v))
    parseCond ('>' : _ : v) = Just (Higher (read v))

    parseInstruct instruct
      | "acc + " `isPrefixOf` instruct = (Add $ read (drop 6 instruct))
      | " - acc" `isSuffixOf` instruct = (Subtract $ read minus)
      | otherwise = error instruct
      where
        (minus : _) = splitOn " - acc" instruct

    parseLine :: [String] -> (Instruction, Maybe Cond)
    parseLine (_ : expr : _)
      | length cond > 0 = (parseInstruct instr, parseCond (head cond))
      | otherwise = (parseInstruct instr, Nothing)
      where
        (instr : cond) = splitOn " if acc " expr

execInstr (Add n) acc = acc + n
execInstr (Subtract n) acc = n - acc

execCond Nothing _ = True
execCond (Just (Higher n)) acc = acc > n
execCond (Just (Lower n)) acc = acc < n

part1 :: Input -> Output
part1 = foldl mapInstr 2026

mapInstr acc (f, cond)
  | execCond cond acc = execInstr f acc
  | otherwise = acc

unExecInstr (Add n) acc = acc - n
unExecInstr (Subtract n) acc = n - acc

solutionsOf :: (Instruction, Maybe Cond) -> [Int] -> [[Int]]
solutionsOf (e, Nothing) [mini, maxi] = [sort [unExecInstr e mini, unExecInstr e maxi]]
solutionsOf (e, Just (Higher n)) [mini, maxi] =
  [[mini, maxi] | maxi <= n]
    ++ [sort [umini, umaxi] | n < umini]
    ++ [sort [n + 1, umaxi] | umini < n && n < umaxi]
    ++ [sort [mini, n] | mini <= n && n <= maxi]
  where
    [umini, umaxi] = sort [unExecInstr e mini, unExecInstr e maxi]
solutionsOf (e, Just (Lower n)) [mini, maxi] =
  [[mini, maxi] | min mini maxi >= n]
    ++ [sort [umini, umaxi] | umaxi < n]
    ++ [sort [umini, n - 1] | umini <= n && n <= umaxi]
    ++ [sort [n, maxi] | mini <= n && n <= maxi]
  where
    [umini, umaxi] = sort [unExecInstr e mini, unExecInstr e maxi]

mergeBounds [] = []
mergeBounds [e] = [e]
mergeBounds ([mini, maxi] : [mini', maxi'] : l)
  | maxi < mini' - 1 = [mini, maxi] : mergeBounds ([mini', maxi'] : l)
  | otherwise = mergeBounds ([mini, max maxi maxi'] : l)

part2 :: Input -> Output
part2 = sum . map (\[i, j] -> j - i + 1) . foldl (\vs op -> mergeBounds . sort $ concatMap (solutionsOf op) vs) [[2026, 2026]] . reverse

day11 :: [String] -> IO ()
day11 args = do
  let (help, input, p1, p2) = getDefaultFlags 2026 11 args

  if help
    then defaultUsage 2026 11
    else do
      content <- readFile input
      let inp = parseInput content
      when p1 $ printRuntime ((++) "2026/Day11 Part1: " . show) (return (part1 inp))
      when p2 $ printRuntime ((++) "2026/Day11 Part2: " . show) (return (part2 inp))
