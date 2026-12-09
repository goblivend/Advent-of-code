module Day07.Main (day07) where

import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Runtime (printRuntime)
import AOC.Utils
import Control.Monad (when)
import Control.Parallel.Strategies (parMap, rseq)
import Data.Complex
import Data.Either
import Data.List
import Data.List.Extra
import Data.List.Unique
import Data.Map (Map)
import Data.Map qualified as M
import Data.Matrix (Matrix)
import Data.Matrix qualified as Mat
import Data.Maybe
import Data.SBV
import Data.Set (Set)
import Data.Set qualified as S
import Data.Tuple.Extra
import Debug.Trace
import Text.Regex.TDFA ((=~))

data Point = At {srcAt :: String, xy :: (Int, Int)} | Delta {srcDelta :: String, delta :: (Int, Int), destDelta :: String} | Between {srcBetween :: String, half :: String, destBetween :: String} deriving (Eq, Show)

isBetween :: Point -> Bool
isBetween (Between _ _ _) = True
isBetween _ = False

isAt :: Point -> Bool
isAt (At _ _) = True
isAt _ = False

keyOf :: Point -> String
keyOf (At key _) = key
keyOf (Delta key _ _) = key
keyOf (Between _ key _) = key

type Input = [Point]

type Output = IO String

parseInput :: String -> Input
parseInput = concat . map snd . concatMap readPoint . lines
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
      | "is at" `isInfixOf` s = let [[_, k, x, y]] = splitPointAt s in [(k, [At k (read x, read y)])]
      | "from" `isInfixOf` s = let [[_, key, x, y, k2]] = splitDelta s in [(key, [Delta key (read x, read y) k2])]
      | "between" `isInfixOf` s = let [[_, k, k2, k3]] = splitBetween s in [(k, [Between k2 k k3])]
      | otherwise = error "nooo"

keysOf (At k _) = [k]
keysOf (Delta k _ k') = [k, k']
keysOf (Between k k' k'') = [k, k', k'']

relatedTo :: Set String -> String -> [Point] -> Set String
relatedTo seen key input = foldl (\s k -> relatedTo s k input) (S.union seen (S.fromList new)) new
  where
    new = filter (not . (`S.member` seen)) $ concatMap _related input
    _related (At _ _) = []
    _related (Delta k _ k')
      | key `elem` [k, k'] = [k, k']
      | otherwise = []
    _related (Between k k' k'')
      | key `elem` [k, k', k''] = [k, k', k'']
      | otherwise = []

opsOf :: [Point] -> String -> [Point]
opsOf input key = filter _related input
  where
    _related (At k _) = key == k
    _related (Delta k _ k') = key `elem` [k, k']
    _related (Between k k' k'') = key `elem` [k, k', k'']

evalEq env (At k (x, y)) = (kx .== fromIntegral x) .&& (ky .== fromIntegral y)
  where
    (kx, ky) = env M.! k
evalEq env (Delta k (x, y) k') = (kx .== fromIntegral x + kx') .&& (ky .== fromIntegral y + ky')
  where
    (kx, ky) = (env M.! k)
    (kx', ky') = (env M.! k')
evalEq env (Between k' k k'') = (kx * (literal 2) .== kx' + kx'') .&& (ky * (literal 2) .== ky' + ky'')
  where
    (kx, ky) = env M.! k
    (kx', ky') = env M.! k'
    (kx'', ky'') = env M.! k''

-- sbvSolve :: Input -> String -> Output
sbvSolve input key = do
  let inpList = input

  let keys = S.toList $ relatedTo (S.singleton key) key inpList
  let eqs = nub $ concatMap (opsOf inpList) keys

  res <- sat $ do
    symvar <- mapM (\k -> fmap (,) (sReal (k ++ "_x")) <*> (sReal (k ++ "_y"))) keys
    let env = M.fromList (zip keys symvar)
    let constraints = [evalEq env eq | eq <- eqs]
    return $ sAnd constraints
  -- print $ trace (show res) 1
  return $ (\m -> (m M.! (key ++ "_x"), m M.! (key ++ "_y"))) $ getModelDictionary $ res --

-- part1 :: Input -> Output
part1 input = sbvSolve input "SHOVEL"

-- part2 :: Input -> Output
part2 input = sbvSolve input "X"

day07 :: [String] -> IO ()
day07 args = do
  let (help, input, p1, p2) = getDefaultFlags 2026 07 args

  if help
    then defaultUsage 2026 07
    else do
      content <- readFile input
      let inp = parseInput content
      when p1 $ printRuntime ((++) "2026/Day07 Part1: " . show) (part1 inp)
      when p2 $ printRuntime ((++) "2026/Day07 Part2: " . show) (part2 inp)
