{-# OPTIONS_GHC -O0 -finfo-table-map -fdistinct-constructor-tables -g3 #-}

module Day12.Main (day12) where

import AOC.Cli (defaultUsageFinalDay, getDefaultFlagsFinalDay)
import AOC.Runtime (printRuntime)
import AOC.Utils
import Control.Exception.Backtrace (BacktraceMechanism (..), setBacktraceMechanismState)
import Control.Monad (when)
import Data.List (group, sort, sortOn, subsequences, transpose)
import Data.List.Extra (maximumOn, minimumOn, splitOn, groupOn)
import Data.Map (Map)
import Data.Map qualified as M (adjust, assocs, delete, elems, empty, filter, fromAscList, fromList, insert, keys, lookup, member, notMember, null, size, unions, upsert, (!), keysSet)
import Data.Maybe (fromJust, isJust, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as S
import Data.Tuple.Extra (first, second, (&&&))
import Debug.Trace
import GHC.Stack (HasCallStack)

type RecursiveMap = Map (Int, Int) Char

type MundaneMap = Set (Int, Int)

type Input = Map Char (RecursiveMap, MundaneMap)

type Output = Int

parseMundane :: [String] -> MundaneMap
parseMundane m = S.fromList [(x, y) | y <- [0 .. length m - 1], x <- [0 .. length m - 1], (m !! y) !! x == '.']

parseInput :: String -> Input
parseInput = M.fromList . map parseMap . splitOn "\n\n\n"
  where
    parseRecursive m = M.fromList [((x, y), (m !! y) !! x) | y <- [0 .. length m - 1], x <- [0 .. length m - 1]]
    parseMap map = (roomName, (parseRecursive $ lines recursive, parseMundane . filter (/= []) $ lines mundane))
      where
        [room, recursive, mundane] = splitOn "\n\n" map
        (roomName : _) = drop 6 room

solveMundane :: MundaneMap -> (Int, Int) -> (Int, Int) -> Int
solveMundane mp start end =  _solveMundane S.empty (S.singleton start)
  where
    _solveMundane seen curr
      | end `S.member` curr = 0
      | S.null curr || recCall == -1 = -1
      | otherwise = 1 + recCall
      where
        recCall = _solveMundane (S.union seen curr) . S.filter (`S.notMember` seen) . S.filter (`S.member` mp) . S.unions $ S.map (S.fromList . directNeighbours) curr

solveMundanes :: MundaneMap -> Map (Int, Int) (Map (Int, Int) Int)
solveMundanes mp = biject . M.fromList $ filter (not . M.null . snd) [(start,) . M.fromList $ filter ((/= -1) . snd) [(end, solveMundane mp start end) | end <- anySide, end < start] | start <- anySide]
  where
    anySide = left ++ up ++ down ++ right
    mapl = S.toList mp
    left = head . groupOn fst $ sortOn fst mapl
    up = head . groupOn snd$ sortOn snd mapl
    right = head . groupOn fst $ reverse $ sortOn fst mapl
    down = head . groupOn snd $ reverse $ sortOn snd mapl

buildMap :: Int -> RecursiveMap -> Map Char (Map (Int, Int) (Map (Int, Int) Int)) -> Map (Int, Int) (Map (Int, Int) Int)
buildMap d recMp acc = {-# SCC buildMap #-}  bridge . M.unions $ map buildSecMap $ M.keys recMp
  where
    recMapSide = (+ 1) . maximum $ map fst $ M.keys recMp
    mapSide = recMapSide ^ d
    moveTo (i, j) (x', y') = (mapSide * i + x', mapSide * j + y')

    bridge mp = {-# SCC bridge #-} foldr (\(k, k') -> addLink k k' . addLink k' k) mp [(k, k') | k <- ks, k' <- ks, k < k', cartDist k k' == 1]
      where
        addLink k k'= {-# SCC addLink #-} M.upsert (\(Just m') -> M.insert k' 1 m') k
        ks = sort $ M.keys mp
    buildSecMap :: (Int, Int) -> Map (Int, Int) (Map (Int, Int) Int)
    buildSecMap ij = {-# SCC buildSecMap #-}  M.fromList [(moveTo ij k, M.fromList [(moveTo ij k', v) | (k', v) <- M.assocs m']) | (k, m') <- M.assocs m]
      where
        m = acc M.! (recMp M.! ij)

solve :: Map (Int, Int) (Map (Int, Int) Int) -> Map (Int, Int) (Map (Int, Int) Int)
solve acc = {-# SCC solve #-} biject $ M.fromList [(startP,) $ M.fromList $ {-# SCC bfs #-} bfs S.empty (S.fromList $ filter (< startP) anySide) [(startP, 0)] | startP <- anySide]
  where
    bfs _ _ [] = [] -- Have no more leads
    bfs seen ends ((e, d):tailCurr)
      | S.null ends = [] -- Found everything I needed to find
      | e `S.member` seen = bfs seen ends tailCurr
      | otherwise = [(e, d) | e `S.member` ends] ++ bfs (S.insert e seen) (S.delete e ends) nCurr
      where
        neighbsMp = acc M.! e
        neighbsK = M.keys neighbsMp
        nCurr = mergeSortedOn snd tailCurr . map (second (+d) . (id &&& (neighbsMp M.!))) $ neighbsK

    accK = M.keys acc
    maxX = maximum $ map fst accK
    maxY = maximum $ map snd accK

    anySide = lefts ++ ups ++ downs ++ rights
    lefts = filter ((== 0) . fst) accK
    rights = filter ((== maxX) . fst) accK
    ups = filter ((== 0) . snd) accK
    downs = filter ((== maxY) . snd) accK

solveRec :: Input -> Int -> Char -> Map (Char, Int) (Map (Int, Int) (Map (Int, Int) Int)) -> Map (Char, Int) (Map (Int, Int) (Map (Int, Int) Int))
solveRec input depth cell acc
  | (cell, depth) `M.member` acc = acc
  | depth == 0 = M.insert (cell, 0) (solveMundanes . snd $ input M.! cell) acc
  | otherwise = {-# SCC solveRec #-} M.insert (cell, depth) (solve $ buildMap depth recMp unDepthed) nacc
  where
    unDepthed :: Map Char (Map (Int, Int) (Map (Int, Int) Int))
    unDepthed = M.fromList . map (first fst) . filter ((== depth - 1) . snd . fst) $ M.assocs nacc
    recMp = fst $ input M.! cell
    nacc = foldl (\a c -> solveRec input (depth - 1) c a) acc $ filter ((`M.notMember` acc) . (,depth - 1)) $ M.elems recMp

part1 :: Input -> Output
part1 input = head $ sort [(resMp M.! l) M.! r | l <- leftKs, r <- rightKs, r `M.member` (resMp M.! l)]
  where
    ks = M.keys resMp
    right = maximum $ map fst ks
    leftKs = filter ((== 0) . fst) ks
    rightKs = filter ((== right) . fst) ks
    resMp = (M.! (c, n)) $ solveRec input n c M.empty
    c = 'T'
    n = 9

buildMundane :: Input -> Char -> Int -> [String]
buildMundane input c 0 = [[if (x,y) `S.member` mundane then '.' else '#' | x <- [0 .. s]] | y <- [0 .. s]]
  where
    s = maximum $ concatMap (\(x, y) -> [x,y]) $ S.toList mundane
    (_, mundane)= input M.! c
buildMundane input c d = concat [buildLine i | i<-[0..s]]
  where
    buildLine y = map concat $ transpose [db M.! (recc M.! (x,y)) | x<-[0..s]]
    s = maximum $ concatMap (\(x, y) -> [x,y]) $ M.keys recc
    (recc, _)= input M.! c
    db = M.fromList[(c', buildMundane input c' (d-1)) | c'<- (M.keys input)]

day12 :: [String] -> IO ()
day12 args = do
  setBacktraceMechanismState IPEBacktrace True
  let (help, input, p1) = getDefaultFlagsFinalDay 2026 12 args

  if help
    then defaultUsageFinalDay 2026 12
    else do
      content <- readFile input
      let inp = parseInput content
      when p1 $ printRuntime ((++) "2026/Day12 Part1: " . show) (return (part1 inp))
