module Day07.Main (day07) where

import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Runtime (printRuntime)
import Control.Monad (when)
import Control.Parallel.Strategies (parMap, rseq)
import Data.List
import Data.List.Extra
import Data.List.Unique
import Data.Map (Map)
import Data.Map qualified as M
import Data.Maybe
import Data.Set qualified as S
import Data.Tuple.Extra
import Debug.Trace
import Text.Regex.TDFA ((=~))

data Point = At {x :: Int, y :: Int} | Delta {x :: Int, y :: Int, k :: String} | Between {src :: String, dest :: String} | Following {src :: String, half :: String} deriving (Eq, Ord, Show)

isBetween :: Point -> Bool
isBetween (Between _ _) = True
isBetween _ = False

isAt :: Point -> Bool
isAt (At _ _) = True
isAt _ = False

type Input = Map String [Point]

type Output = Point

parseInput :: String -> Input
parseInput = M.fromListWith (_merge) . concatMap readPoint . lines
  where
    _merge l l2
      | isJust atl = [fromJust atl]
      | isJust atl2 = [fromJust atl2]
      | otherwise = l ++ l2
      where
        atl = find isAt l
        atl2 = find isAt l2

    splitPointAt :: String -> [[String]]
    splitPointAt s = s =~ "(.*) is at (.*),(.*)" :: [[String]]

    splitDelta :: String -> [[String]]
    splitDelta s = s =~ "(.*) is \\+*(.*),\\+*(.*) from (.*)" :: [[String]]

    splitBetween :: String -> [[String]]
    splitBetween s = s =~ "(.*) is between (.*) and (.*)" :: [[String]]

    readPoint :: String -> [(String, [Point])]
    readPoint s
      | "is at" `isInfixOf` s = let [[_, k, x, y]] = splitPointAt s in [(k, [At (read x) (read y)])]
      | "from" `isInfixOf` s = let [[_, key, x, y, k2]] = splitDelta s in [(key, [Delta (read x) (read y) k2]), (k2, [Delta (-read x) (-read y) key])]
      | "between" `isInfixOf` s = let [[_, k, k2, k3]] = splitBetween s in [(k, [Between k2 k3]), (k2, [Following k k3]), (k3, [Following k k2])]
      | otherwise = error "nooo"

removeMentionOf :: String -> Input -> Input
removeMentionOf k = M.map popAnyK
  where
    popAnyK [] = []
    popAnyK ((At x y) : l) = (At x y) : popAnyK l
    popAnyK ((Delta x y k') : l)
      | k == k' = popAnyK l
      | otherwise = (Delta x y k') : popAnyK l
    popAnyK ((Between k' k'') : l)
      | k == k' || k == k'' = popAnyK l
      | otherwise = (Between k' k'') : popAnyK l
    popAnyK ((Following k' k'') : l)
      | k == k' || k == k'' = popAnyK l
      | otherwise = (Following k' k'') : popAnyK l

-- update :: (Ord k) => (a -> Maybe a) -> k -> Map k a -> Map k a
mergeInput :: Map String [Point] -> Map String [Point] -> Map String ([Point])
mergeInput inp1 inp2 = trace (show "Merging v1 v2") $ M.fromSet (\k -> _merge k (inp1 M.!? k) (inp2 M.!? k)) $ S.fromList $ (M.keys inp1) ++ (M.keys inp2)
  where
    _merge :: String -> Maybe [Point] -> Maybe [Point] -> [Point]
    _merge k Nothing Nothing = []
    _merge k (Just v) Nothing = v
    _merge k Nothing (Just v) = v
    _merge k (Just []) (Just v) = v
    _merge k (Just v) (Just []) = v
    _merge k (Just v1) (Just v2)
      | isJust atV1 = trace ("Found actual result in v1 for " ++ show k) [fromJust atV1]
      | isJust atV2 = trace ("Found actual result in v2 for " ++ show k) [fromJust atV2]
      | otherwise = (nub . sort $ (v1 ++ v2))
      where
        atV1 = find isAt v1
        atV2 = find isAt v2

explore :: Input -> String -> Point
explore input k = snd $ _expl input k
  where
    _expl i k = trace (show k ++ "  ==  " ++ show (i)) (_explore2 (removeMentionOf k i) (i M.! k))
    _explore2 i ps = trace ("Looking through" ++ show ps) (_explore i ps)
    _explore :: Input -> [Point] -> (Input, Point)
    _explore inp [] = (inp, At (-1) (-1))
    _explore inp ((At x y) : _) = (inp, At x y)
    _explore inp ((Delta x y k) : l)
      | M.member k inp && (x', y') /= (-1, -1) = (M.insert k [(At x' y')] $ mergeInput inp newInp, At (x + x') (y + y'))
      | otherwise = _explore2 inp l
      where
        (newInp, (At x' y')) = {-# SCC kDelta #-} _expl inp k
    _explore inp ((Between k k') : l)
      | M.member k inp && M.member k' inp && (x, y) /= (-1, -1) && (x', y') /= (-1, -1) = (M.insert k' [(At x' y')] $ mergeInput inp inp3, At (div (x + x') 2) (div (y + y') 2))
      | otherwise = _explore2 inp l
      where
        (inp1, At x y) = {-# SCC kBetween #-} _expl inp k
        inp2 = M.insert k [(At x y)] $ mergeInput inp inp1
        (inp3, At x' y') = {-# SCC k2Between #-} _expl inp2 k'
    _explore inp ((Following k k') : l)
      | M.member k inp && M.member k' inp && (x, y) /= (-1, -1) && (x', y') /= (-1, -1) = (M.insert k' [(At x' y')] $ mergeInput inp inp3, At (2 * x' - x) (2 * y' - y))
      | otherwise = _explore2 inp l
      where
        (inp1, At x y) = {-# SCC kFollowing #-} _expl inp k
        inp2 = M.insert k [(At x y)] $ mergeInput inp inp1
        (inp3, At x' y') = {-# SCC k2Following #-} _expl inp2 k'

part1 :: Input -> Output
part1 input = explore input "SHOVEL"
  where

part2 :: Input -> Output
part2 input = explore input "X"

day07 :: [String] -> IO ()
day07 args = do
  let (help, input, p1, p2) = getDefaultFlags 2026 07 args

  if help
    then defaultUsage 2026 07
    else do
      content <- readFile input
      let inp = parseInput content
      when p1 $ printRuntime ((++) "2026/Day07 Part1: " . show) (return (part1 inp))
      when p2 $ printRuntime ((++) "2026/Day07 Part2: " . show) (return (part2 inp))
