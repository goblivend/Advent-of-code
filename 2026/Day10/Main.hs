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
type Bots = [(Int, Int)]

type Input = [(Region, Bots)]

type Output = Int

parseInput :: String -> Input
parseInput = map (makeInput . mapRegion . lines) . splitOn "\n\n"
  where
    mapC '.' = Path
    mapC '@' = Robot
    mapC 'S' = Shelter
    mapC '#' = Crystal
    mapC c = error ("Not supposed to see :" ++ show c)

    mapRegion = M.fromList . filter ((/= Crystal) . snd) . concat  . map (\(y, l) -> map (\(x, c) -> ((x, y), mapC c)) $ zip [0 ..] l) . zip [0 ..]
    makeInput region = (grid, bots)
      where
        bots = map fst . filter ((== Robot) . snd) $ M.toList region
        grid = foldl (\g b -> M.insert b Path g) region bots

findShelter :: Region -> [(Int, Int)] -> Int -- input malformed, need to be careful about bot collision, but bots seem to be separated
findShelter grid bots = sum $ map (uncurry bfs) paramBots
  where
    paramBots = map (S.singleton &&& const S.empty) bots
    bfs ps seen
      | any ((== Shelter) . (grid M.!))  ps = 0
      | otherwise = 1 + bfs (nps) (S.union ps seen)
      where
        botsPos = filter (`S.notMember` seen) . filter (`M.member` grid) . directNeighbours
        nps = S.fromList $ concatMap botsPos $ S.toList ps

part1 :: Input -> Int
part1 = product . map (uncurry findShelter)

left (x, y) = (x + 1, y)
right (x, y) = (x - 1, y)
up (x, y) = (x, y - 1)
down (x, y) = (x, y + 1)

findShelter2 :: Set [(Int, Int)] -> Int -> Region -> Set [(Int, Int)] -> Int
findShelter2 seen acc grid bots
  | S.size bots == 0 = 0 -- in case my conditions are too restrictive I would like some indication
  | any (all ((== Shelter) . (grid M.!))) bots = acc
  | otherwise = findShelter2 nseen (acc + 1) grid nBots
  where
    nseen = {-# SCC nseen #-} S.union seen bots
    nBots = {-# SCC nBots #-} S.difference nbotsPotential nseen
    move op b = if b' `M.notMember` grid then b else b'
      where
        b' = op b
    nbotsPotential = {-# SCC nBotsPotential #-} S.fromList . concat $ S.map (\bs -> {-# SCC eachPotential #-} [map (move op) bs | op <- [left, right, up, down]]) $ bts

    bts = if (acc >= 10 && acc <= 30) || (acc `mod` 30 == 0) then goodBots else bots
    goodBots = S.fromList $ take 500 $ sortOn (findShelter grid) $ S.toList bots

part2 :: Input -> Int
part2 = product . map (uncurry (findShelter2 S.empty 0). second (S.singleton))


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
