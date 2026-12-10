module Day10.Main (day10) where

import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Runtime (printRuntime)
import AOC.Utils
import Control.Monad (when)
import Control.Parallel.Strategies (parMap, rseq)
import Data.Either
import Data.List (find, group, nub, sort, sortOn, subsequences)
import Data.List.Extra (maximumOn, minimumOn, splitOn)
import Data.Map (Map)
import Data.Map qualified as M
import Data.Matrix (Matrix)
import Data.Matrix qualified as Mat
import Data.Maybe (fromJust, fromMaybe, isJust, isNothing, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as S
import Data.Tuple
import Data.Tuple.Extra (first, second, (&&&))
import Debug.Trace

data Cell = Path | Shelter | Robot | Crystal deriving (Eq, Show, Ord)

type Region = Map (Int, Int) Cell

type Input = [Region]

type Output = Int

parseInput :: String -> Input
parseInput = map (mapRegion . lines) . splitOn "\n\n"
  where
    mapC '.' = Path
    mapC '@' = Robot
    mapC 'S' = Shelter
    mapC '#' = Crystal
    mapC c = error ("Not supposed to see :" ++ show c)
    mapRegion = M.fromList . concat . map (\(y, l) -> map (\(x, c) -> ((x, y), mapC c)) $ zip [0 ..] l) . zip [0 ..]

-- findShelter2 :: Region -> Map Int ((Int, Int), (Set (Int, Int))) -> Int
-- findShelter2 grid bots
--   | M.null bots || length nBots == 0 = 1
--   | trace (show (length possibleBots, M.size bots, bots)) otherwise = 1 + minimum (map (findShelter2 grid) nBots)
--   where
--     removeShelterBots = M.fromAscList . filter (not . (== Shelter) . (grid M.!) . fst . snd) . M.toAscList
--     nBots = map removeShelterBots possibleBots
--     botsPos (p, s) = map (\p' -> (p', S.insert p s)) . filter (`S.notMember` s) . filter ((/= Crystal) . (grid M.!)) . filter (`M.member` grid) $ directNeighbours p

--     possibleBots = concat [map (\e -> M.insert b e bots) (botsPos (bots M.! b)) | b <- M.keys bots]

findShelter :: Region -> [((Int, Int), (Set (Int, Int)))] -> Int -- input malformed, need to be careful about bot collision, but bots seem to be separated
findShelter grid bots = sum $ map (\(p, s) -> bfs (S.singleton p) s) bots
  where
    bfs ps seen
      | any ((== Shelter) . (grid M.!)) $ S.toList ps = 0
      | otherwise = 1 + bfs (nps) (S.union ps seen)
      where
        botsPos = filter (`S.notMember` seen) . filter ((/= Crystal) . (grid M.!)) . filter (`M.member` grid) . directNeighbours
        nps = S.fromList $ concatMap botsPos $ S.toList ps

-- part1 :: Input -> Int
part1 = product . map _findShelter
  where
    _findShelter grid = findShelter ngrid paramBots
      where
        paramBots = map (id &&& const S.empty) bots
        bots = map fst . filter ((== Robot) . snd) $ M.toList grid
        ngrid = foldl (\g b -> M.insert b Path g) grid bots

left (x, y) = (x + 1, y)

right (x, y) = (x - 1, y)

up (x, y) = (x, y - 1)

down (x, y) = (x, y + 1)

findShelter2 :: Region -> Set [(Int, Int)] -> Set [(Int, Int)] -> Int
findShelter2 grid seen bots
  | any (all ((== Shelter) . (grid M.!))) $ S.toList bots = 0
  | otherwise = 1 + findShelter2 grid nseen nBots
  where
    nseen = S.union seen bots
    nBots = S.difference nbotsPotential nseen
    move op b
      | b' `M.notMember` grid || Crystal == grid M.! b' = b
      | otherwise = b'
      where
        b' = op b
    nbotsPotential = S.fromList $ concatMap (\bs -> [map (move op) bs | op <- [left, right, up, down]]) $ S.toList bots

-- part2 :: Input -> Int
part2 = map _findShelter
  where
    _findShelter grid = findShelter2 ngrid S.empty (S.singleton bots)
      where
        bots = map fst . filter ((== Robot) . snd) $ M.toList grid
        ngrid = foldl (\g b -> M.insert b Path g) grid bots

day10 :: [String] -> IO ()
day10 args = do
  let (help, input, p1, p2) = getDefaultFlags 2026 10 args

  if help
    then defaultUsage 2026 10
    else do
      content <- readFile input
      let inp = parseInput content
      when p1 $ printRuntime ((++) "2026/Day10 Part1: " . show) (return (part1 inp))
      when p2 $ printRuntime ((++) "2026/Day10 Part2: " . show) (return (part2 inp))
