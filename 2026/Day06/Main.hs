module Day06.Main (day06) where

import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Runtime (printRuntime)
import AOC.Utils (allEq, cartDist, directNeighbours)
import Control.Monad (when)
import Data.List (find, sort, sortOn)
import Data.List.Extra (groupOn, splitOn)
import Data.Map (Map)
import Data.Map qualified as M (assocs, filter, fromList, fromListWith, fromSet, insert, keys, map, toAscList, (!))
import Data.Matrix (Matrix)
import Data.Matrix qualified as Mat (setElem, zero)
import Data.Maybe (fromJust, isJust)
import Data.Set (Set)
import Data.Set qualified as S
import Data.Tuple.Extra (first, second)
import Debug.Trace

type Links = Map Int (Set Int)

type Distances = Map [Int] Int

type Input = (Links, Distances)

type Output = Int

parseInput :: String -> Input
parseInput str = {-# SCC parse #-} (links, distances)
  where
    distances = getDistances links
    links = M.fromListWith (S.union) . concatMap (getLight . splitOn "-") $ lines str
    getLight [l, s] = (read l, S.fromList values) : (map (\k -> (k, S.singleton (read l))) values)
      where
        values = map read $ splitOn "," s

getDistances :: Links -> Distances
getDistances links = {-# SCC distances #-} M.fromList [([i, j], _distance i S.empty (S.singleton j)) | i <- (M.keys links), j <- (M.keys links), i < j]
  where
    _distance :: Int -> Set Int -> Set Int -> Int
    _distance d seen curr
      | d `S.member` curr = 0
      | otherwise = 1 + _distance d nSeen ({-# SCC diff #-} (S.difference nCurr nSeen))
      where
        nSeen = {-# SCC nSeen #-} S.union seen curr
        nCurr = {-# SCC nCurr #-} S.unions $ S.map (links M.!) curr

part1 :: Input -> Output
part1 (links, distances) = {-# SCC part1 #-} head $ filter (\i -> allEq $ map ((distances M.!) . sort . (: [i])) corners) insiders
  where
    insiders = M.keys $ M.filter (((==) 4) . S.size) links
    corners = M.keys $ M.filter (((==) 2) . S.size) links

lightPresets :: Map (Int, Int) Int
lightPresets = M.fromList [((47, 30), 1), ((29, 59), 2), ((56, 35), 3)]

part2 :: Input -> String
part2 (links, dists) = (tail . init) . show . fst . head . M.assocs . M.filter (== 2026) . fromJust $ place (foldl (\m l -> Mat.setElem 1 (fst l) m) (Mat.zero 70 70) $ M.toAscList lightPresets) (S.fromDistinctAscList [1 .. 3]) lightPresets
  where
    place :: Matrix Int -> Set Int -> Map (Int, Int) Int -> Maybe (Map (Int, Int) Int)
    place mat seen placed
      | S.member 2026 seen = Just placed -- technically solved (to remove to complete visu)
      | S.null sAdjacents = Just placed -- trace (unlines . map (concat . map show) $ Mat.toLists mat)
      | length positions > 1 = fmap fromJust $ find isJust recs -- no light have only 1 possible position, need to try, and potentially backtrack
      | otherwise = place newMat newSeen newPlaced
      where
        -- if we have more than 1 possibility at least, we only place one of the lights, and we backtrack if necessary
        recs = {-# SCC evalRecs #-} map (\k -> place (Mat.setElem 1 k mat) (S.insert light seen) (M.insert k light placed)) positions
        (light, positions) = head lights

        newPlaced = foldl (\m (l, p) -> M.insert p l m) placed singleLights
        newMat = foldl (\m (l, p) -> Mat.setElem 1 p m) mat singleLights
        newSeen = S.union seen . S.fromList $ map fst singleLights

        -- For when we have only one position per light, easier to unpack the lists here
        singleLights = map (second head) lights
        lights = {-# SCC findCorrectLight #-} findLight $ M.toAscList poss2

        -- find all the lights with the least amount of possible positions (all 1 position, all 2 positions, ...)
        findLight :: [(Int, [(Int, Int)])] -> [(Int, [(Int, Int)])]
        findLight = head . groupOn (length . snd) . sortOn (length . snd)

        -- For each light position, verify that its cartesian distance would match with the graph
        poss2 :: Map Int [(Int, Int)]
        poss2 = {-# SCC poss2 #-} M.fromSet (\c -> filter (\xy -> all (uncurry (==)) $ map (first (cartDist xy)) (dis M.! c)) (poss M.! c)) sAdjacents

        -- to filter by distance, having points spread out is better, finding the most spread out light placed
        corners = [tl, tr, bl, br] -- [head l, last l]
          where
            l = M.assocs placed
            l1 = sortOn (uncurry (+) . fst) l
            l2 = sortOn (uncurry (-) . fst) l
            tl = head l1
            br = last l1
            tr = last l2
            bl = head l2

        -- Find distance of already set lights, to narrow which positions are possible for the new lights
        dis :: Map Int [((Int, Int), Int)]
        dis = {-# SCC dists #-} M.fromSet (\c -> map (second ((dists M.!) . sort . (: [c]))) corners) sAdjacents

        -- Based on the neighbour's positions, filter the remaining position for each new light
        poss :: Map Int [(Int, Int)]
        poss = {-# SCC poss #-} M.map (S.toAscList . foldl1 S.intersection . map (S.fromList . directNeighbours)) neighbourPositions

        -- For each light, find the position of its neighbour(s)
        neighbourPositions :: Map Int [(Int, Int)]
        neighbourPositions = {-# SCC neighbourPositions #-} M.fromSet (\c -> M.keys . M.filter (`S.member` (links M.! c)) $ placed) sAdjacents

        -- Find all new light numbers to place
        sAdjacents :: Set Int
        sAdjacents = {-# SCC adjacents #-} (`S.difference` seen) . S.unions $ S.map (links M.!) seen

day06 :: [String] -> IO ()
day06 args = do
  let (help, input, p1, p2) = getDefaultFlags 2026 06 args

  if help
    then defaultUsage 2026 06
    else do
      content <- readFile input
      let inp = parseInput content
      when p1 $ printRuntime ((++) "2026/Day06 Part1: " . show) (return (part1 inp))
      when p2 $ printRuntime ((++) "2026/Day06 Part2: " . show) (return (part2 inp))
