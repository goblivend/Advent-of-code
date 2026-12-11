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

data Instruction = Add (Integer) | Subtract (Integer) deriving (Eq, Show, Ord)

data Cond = Lower (Integer) | Higher (Integer) deriving (Eq, Show, Ord)

type Input = [(Instruction, Maybe Cond)]

type Output = Integer

parseInput :: String -> Input
parseInput = map (parseLine . splitOn " = ") . lines
  where
    parseCond "" = Nothing
    parseCond ('<' : ' ' : v) = Just (Lower (read v))
    parseCond ('>' : ' ' : v) = Just (Higher (read v))

    parseInstruct instruct
      | "acc + " `isPrefixOf` instruct = (Add $ read (drop 6 instruct))
      | " - acc" `isSuffixOf` instruct = (Subtract $ read minus)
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

solutionsOf :: (Instruction, Maybe Cond) -> [Integer] -> [[Integer]]
solutionsOf (e, Nothing) [mini, maxi] = [sort [unExecInstr e mini, unExecInstr e maxi]]
solutionsOf (e, Just (Higher n)) [mini, maxi] =
  trace
    (show (e, (mini, maxi), Higher n, (umini, umaxi)))
    [[mini, maxi] | maxi <= n]
    ++ [sort [umini, umaxi] | n < umini]
    ++ [sort [umaxi, n + 1] | n < umaxi]
    ++ [sort [mini, n] | umini <= n && n <= maxi]
  where
    -- new Op 7 [[2380,2381],[2384,2385]]
    -- (Add 1, (2380, 2381), Higher 2380, (2379, 2380))
    -- (Add 1, (2384, 2385), Higher 2380, (2383, 2384))
    -- [[2380, 2380], [2381, 2384], [2383, 2384]]
    -- (2380, 2381)
    -- (2384, 2383)

    [umini, umaxi] = sort [unExecInstr e mini, unExecInstr e maxi]
solutionsOf (e, Just (Lower n)) [mini, maxi] =
  trace
    (show (e, (mini, maxi), Lower n, (umini, umaxi)))
    [[mini, maxi] | min mini maxi >= n]
    ++ [sort [umini, umaxi] | umaxi < n]
    ++ [sort [umini, n - 1] | umini <= n && n <= umaxi]
    ++ [sort [n, maxi] | mini <= n && n <= umaxi]
  where
    [umini, umaxi] = sort [unExecInstr e mini, unExecInstr e maxi]

mergeBounds [] = []
mergeBounds [e] = [e]
mergeBounds ([mini, maxi] : [mini', maxi'] : l)
  | maxi < mini' - 1 = [mini, maxi] : mergeBounds ([mini', maxi'] : l)
  | otherwise = trace (show (maxi, mini')) mergeBounds ([mini, max maxi maxi'] : l)

-- part2 :: Input -> Int
part2 ops = sum . map (\[i, j] -> j - i + 1) . (\e -> trace (show e) e) . foldl (\vs (i, op) -> trace ("new Op " ++ (show i) ++ " " ++ show (vs)) (mergeBounds . (\e -> trace (show e) e) . sort $ nub $ concat $ parMap rseq (solutionsOf op) vs)) [[2026, 2026]] . reverse . zip [0 ..] $ ops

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
