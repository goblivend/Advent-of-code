{-# OPTIONS_GHC -O0 -finfo-table-map -fdistinct-constructor-tables -g3 #-}

module Day12.Main (day12) where

import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Runtime (printRuntime)
import AOC.Utils
import Control.Exception.Backtrace (BacktraceMechanism (..), setBacktraceMechanismState)
import Control.Monad (when)
import Data.List (group, sort, sortOn, subsequences)
import Data.List.Extra (maximumOn, minimumOn, splitOn)
import Data.Map (Map)
import Data.Map qualified as M (adjust, assocs, delete, elems, filter, fromAscList, fromList, insert, keys, lookup, member, notMember, null, size, unions, upsert, (!), keysSet)
import Data.Maybe (fromJust, isJust, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as S
import Data.Tuple.Extra (first, second, (&&&))
import Debug.Trace
import GHC.Stack (HasCallStack)

data Side = LeftSide | RightSide | UpSide | DownSide deriving (Eq, Ord, Show)

sides:: [Side]
sides = [LeftSide, RightSide, UpSide, DownSide]


type RecursiveMap = Map (Int, Int) Char

type MundaneMap = Set (Int, Int)

type Input = Map Char (RecursiveMap, MundaneMap)

(!) :: (HasCallStack, Ord k, Show k) => Map k a -> k -> a
m ! k = case M.lookup k m of
  Just v -> v
  Nothing -> error ("Map.!: missing key " ++ show k)

-- type Output = Int

parseInput :: String -> Input
parseInput = M.fromList . map parseMap . splitOn "\n\n\n"
  where
    parseMundane m = S.fromList [(x, y) | y <- [0 .. length m - 1], x <- [0 .. length m - 1], (m !! y) !! x == '.']
    parseRecursive m = M.fromList [((x, y), (m !! y) !! x) | y <- [0 .. length m - 1], x <- [0 .. length m - 1]]
    parseMap map = (roomName, (parseRecursive $ splitOn "\n" recursive, parseMundane $ filter ((/= 0) . length) $ splitOn "\n" mundane))
      where
        [room, recursive, mundane] = splitOn "\n\n" map
        (roomName : _) = drop 6 room

-- tmp : map, recursion
-- Map (Char, Int) [leftright-sol, left-up-, left-down, up-down, up-right, down-right]
solveMundane :: MundaneMap -> (Int, Int) -> (Int, Int) -> Int
solveMundane mp start end = _solveMundane S.empty (S.singleton start)
  where
    _solveMundane seen curr
      | S.null curr = -1
      | end `S.member` curr = 0
      | recCall == -1 = recCall
      | otherwise = 1 + recCall
      where
        recCall = _solveMundane (S.union seen curr) (S.filter (`S.notMember` seen) . S.filter (`S.member` mp) . S.unions $ S.map (S.fromList . directNeighbours) curr)

solveMundanes :: MundaneMap -> Map (Int, Int) (Map (Int, Int) Int)
solveMundanes mp = M.fromList $ filter (not . M.null . snd) [(sideToPos start,) $ M.fromList $ filter ((/= -1) . snd) [(sideToPos end, solveMundane mp (sideToPos start) (sideToPos end)) | end <- [LeftSide, RightSide, UpSide, DownSide], end /= start] | start <- [LeftSide, RightSide, UpSide, DownSide]]
  where
    sideToPos LeftSide = left
    sideToPos RightSide = right
    sideToPos UpSide = up
    sideToPos DownSide = down
    mapl = S.toList mp
    left = head $ sortOn fst mapl
    up = head $ sortOn snd mapl
    right = head $ reverse $ sortOn fst mapl
    down = head $ reverse $ sortOn snd mapl

biject :: Ord k =>  Map k (Map k a) -> Map k (Map k a)
biject mp = {-# SCC biject #-}M.fromList $ filter (not . M.null . snd) [(k, M.fromList [(k', fromJust $ get k k') |k' <- keys, isJust (get k k')]) |k <- keys]
  where
    get k k'
      | k `M.member` mp && k' `M.member` mk = Just $  mk M.! k'
      | k' `M.member` mp && k `M.member` mk' = Just $ mk' M.! k
      | otherwise = Nothing
      where
        mk = mp M.! k
        mk' = mp M.! k'

    keys = S.toList . S.union (M.keysSet mp) . S.unions . map M.keysSet . M.elems $ mp

solve :: Map (Int, Int) (Map (Int, Int) Int) -> Map (Int, Int) (Map (Int, Int) Int)
solve acc = {-# SCC solve #-} biject res -- trace (show (sortOn snd $ M.keys acc))
  where -- trace ("SOLVE : " ++ show res ++ "\nACC:" ++ show acc ++ "\nLefts: " ++ show lefts ++ "\nRights: " ++ show rights ++ "\nUps: " ++ show ups ++ "\nDowns: " ++ show downs)
    res =  M.fromList $ [(startP,) $ M.fromList $ {-# SCC dfs #-} dfs S.empty (S.fromList $ filter (/= startP) anySide) [(startP, 0)] | startP <- anySide]
    dfs seen ends curr -- TODO: improve
      | S.null ends = [] -- Found everything I needed to find
      | curr == [] = [] -- Have no more leads
      | e `S.member` seen = dfs seen ends tailCurr
      | otherwise = [(e, d)| e `S.member` ends] ++ dfs (S.insert e seen) (S.delete e ends) nCurr
      where
        ((e, d):tailCurr) = sortOn snd curr
        neighbsMp = acc ! e
        neighbsK = M.keys neighbsMp
        nCurr = (tailCurr ++) . map (second (+d) . (id &&& (neighbsMp M.!))) $ neighbsK

    accK = M.keys acc
    maxX = maximum $ map fst accK
    maxY = maximum $ map snd accK

    anySide = concatMap sideToPos sides
    sideToPos LeftSide = lefts
    sideToPos RightSide = rights
    sideToPos UpSide = ups
    sideToPos DownSide = downs
    lefts = filter ((== 0) . fst) accK
    rights = filter ((== maxX) . fst) accK
    ups = filter ((== 0) . snd) accK
    downs = filter ((== maxY) . snd) accK

go :: Side -> (Int, Int) -> (Int, Int)
go LeftSide (x, y) = (x - 1, y)
go RightSide (x, y) = (x + 1, y)
go UpSide (x, y) = (x, y - 1)
go DownSide (x, y) = (x, y + 1)

dist (x, y) (x', y') = abs (x - x') + abs (y - y')

buildMap :: RecursiveMap -> Map Char (Map (Int, Int) (Map (Int, Int) Int)) -> Map (Int, Int) (Map (Int, Int) Int)
buildMap recMp acc = {-# SCC buildMap #-}  bridge . M.unions $ map (buildSecMap) $ M.keys recMp
  where
    mapSide = (+ 1) . maximum $ map fst $ M.keys recMp
    -- DONE: each different cell's sols
    moveTo (i, j) (x', y') = (mapSide * i + x', mapSide * j + y')

    bridge mp = foldl (\m (k, k') -> M.upsert (\(Just m') -> M.insert k' 1 m') k $ M.upsert (\(Just m') -> M.insert k 1 m') k' m) mp [(k, k') | k <- ks, k' <- ks, k < k', dist k k' == 1]
      where
        ks = M.keys mp
    buildSecMap :: (Int, Int) -> Map (Int, Int) (Map (Int, Int) Int)
    buildSecMap ij = M.fromList [(moveTo ij k, M.fromList [(moveTo ij k', v) | (k', v) <- M.assocs m']) | (k, m') <- M.assocs m]
      where
        m = acc ! (recMp ! ij)

solveRec :: Input -> Int -> Char -> Map (Char, Int) (Map (Int, Int) (Map (Int, Int) Int)) -> Map (Char, Int) (Map (Int, Int) (Map (Int, Int) Int))
solveRec input depth cell acc
  | (cell, depth) `M.member` acc = acc
  | otherwise = {-# SCC solveRec #-}trace (show (cell, depth)) new_acc
  where
    new_acc = M.insert (cell, depth) (solve $ buildMap recMp unDepthed) nacc
    unDepthed :: Map Char (Map (Int, Int) (Map (Int, Int) Int))
    unDepthed = M.fromList . map (first fst) . filter ((== depth - 1) . snd . fst) $ M.assocs nacc
    recMp = fst $ input ! cell
    nacc = foldl (\a c -> solveRec input (depth - 1) c a) acc $ filter ((`M.notMember` acc) . (,depth - 1)) $ M.elems recMp

-- part1 :: Input -> Output
part1 input = {-# SCC p1 #-} sortOn (snd) [((l, r), (resMp ! l) ! r) | l <- leftKs, r <- rightKs, r `M.member` (resMp ! l)] -- snd . head $
  where
    ks = M.keys resMp
    right = maximum $ map fst ks
    leftKs = filter ((== 0) . fst) ks
    rightKs = filter ((== right) . fst) ks
    resMp =
      (! (c, n)) $ solveRec input n c acc
    c = 'T'
    n = 2
    k = M.keys input
    acc :: Map (Char, Int) (Map (Int, Int) (Map (Int, Int) Int))
    acc = M.fromList $ map ((id &&& const 0) &&& (solveMundanes . snd . (input !))) k

-- part2 :: Input -> Int
part2 = const 42

day12 :: [String] -> IO ()
day12 args = do
  setBacktraceMechanismState IPEBacktrace True
  let (help, input, p1, p2) = getDefaultFlags 2026 12 args

  if help
    then defaultUsage 2026 12
    else do
      content <- readFile input
      let inp = parseInput content
      when p1 $ printRuntime ((++) "2026/Day12 Part1: " . show) (return (part1 inp))
      when p2 $ printRuntime ((++) "2026/Day12 Part2: " . show) (return (part2 inp))
