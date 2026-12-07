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
import Data.Set (Set)
import Data.Set qualified as S
import Data.Tuple.Extra
import Debug.Trace
import Text.Regex.TDFA ((=~))

data Point = At {srcAt :: String, i :: Complex Float} | Delta {srcDelta :: String, delta :: Complex Float, destMult :: Complex Float, destDelta :: String} | Between {srcBetween :: String, half :: String, destBetween :: String} deriving (Eq, Show)

isBetween :: Point -> Bool
isBetween (Between _ _ _) = True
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
      | "is at" `isInfixOf` s = let [[_, k, x, y]] = splitPointAt s in [(k, [At k (read x :+ read y)])]
      | "from" `isInfixOf` s = let [[_, key, x, y, k2]] = splitDelta s in [(key, [Delta key (read x :+ read y) (1 :+ 0) k2])]
      | "between" `isInfixOf` s = let [[_, k, k2, k3]] = splitBetween s in [(k, [Between k2 k k3])]
      | otherwise = error "nooo"

explore :: Input -> String -> Point
explore input k = snd $ _expl (S.singleton k) input k
  where
    _expl s i k = (_explore2 s i (i M.! k))
    _explore2 s i ps = (_explore s i ps)
    _explore :: Set String -> Input -> [Point] -> (Input, Point)
    _explore s inp [] = (inp, At "toto" ((-1) :+ (-1)))
    _explore s inp ((At x y) : _) = (inp, At x y)
    _explore s inp ((Delta k xy _ k') : l)
      | k' `S.notMember` s && (xy') /= ((-1) :+ (-1)) = (M.insert k [(At k xy')] newInp, At k (xy + xy'))
      | otherwise = _explore2 s inp l
      where
        (newInp, (At _ xy')) = {-# SCC kDelta #-} _expl (S.insert k' s) inp k'
    _explore s inp ((Between k' k k'') : l)
      | k' `S.notMember` s && k'' `S.notMember` s && xy /= ((-1) :+ (-1)) && xy' /= ((-1) :+ (-1)) = (M.insert k' [(At k' xy')] inp3, At k ((xy + xy') / 2))
      | otherwise = _explore2 s inp l
      where
        (inp1, At _ xy) = {-# SCC kBetween #-} _expl (S.insert k' s) inp k'
        inp2 = M.insert k [(At k' xy)] inp1
        (inp3, At _ xy') = {-# SCC k2Between #-} _expl (S.insert k'' s) inp2 k''

-- part1 :: Input -> Output
part1 input = explore input "SHOVEL" -- buildMatrix "SHOVEL" $ concat $ M.elems input --

keysOf (At k _) = [k]
keysOf (Delta k _ _ k') = [k, k']
keysOf (Between k k' k'') = [k, k', k'']

relatedTo :: Set String -> String -> [Point] -> Set String
relatedTo seen key input = foldl (\s k -> relatedTo s k input) (S.union seen (S.fromList new)) new
  where
    new = filter (not . (`S.member` seen)) $ concatMap _related input
    _related (At _ _) = []
    _related (Delta k _ _ k')
      | key `elem` [k, k'] = [k, k']
      | otherwise = []
    _related (Between k k' k'')
      | key `elem` [k, k', k''] = [k, k', k'']
      | otherwise = []

opsOf :: [Point] -> String -> [Point]
opsOf input key = filter _related input
  where
    _related (At k _) = key == k
    _related (Delta k _ _ k') = key `elem` [k, k']
    _related (Between k k' k'') = key `elem` [k, k', k'']

-- Seemed like a good idea, but useless : If I have k used in some recipe, then I have a At for k, and other Between/Delta -> skip those
relatedTo2 :: Set String -> String -> [Point] -> Set String
relatedTo2 seen key input = foldl (\s k -> relatedTo s k input) (S.union seen (S.fromList new)) new
  where
    new = filter (not . (`S.member` seen)) $ concatMap _related $ opsOf2 input key
    _related (At _ _) = []
    _related (Delta k _ _ k')
      | key `elem` [k, k'] = [k, k']
      | otherwise = []
    _related (Between k k' k'')
      | key `elem` [k, k', k''] = [k, k', k'']
      | otherwise = []

-- Seemed like a good idea, but useless : If I have k used in some recipe, then I have a At for k, and other Between/Delta -> skip those
opsOf2 :: [Point] -> String -> [Point]
opsOf2 input key
  | any isAt res = filter isAt res
  | otherwise = res
  where
    res = filter _related input
    _related (At k _) = key == k
    _related (Delta k _ _ k') = key `elem` [k, k']
    _related (Between k k' k'') = key `elem` [k, k', k'']

-- buildMatrix :: Input -> String -> (Matrix (Complex Int), Map String Int)
buildMatrix key input = (nkeys, length ops)
  where
    -- \| isRight inv = (Mat.! (ids M.! key, 1)) $ mainInverse * resMat
    -- \| otherwise = trace (show (inv)) (0 :+ 0)

    keys = S.toList $ relatedTo2 S.empty key input
    nkeys = length keys
    ops = nub $ concatMap (opsOf input) keys
    ids = M.fromList $ zip keys [1 ..]
    opsForMat = map toMat ops

    mainMat = Mat.fromLists $ (map fst opsForMat) ++ (replicate (nkeys - length opsForMat) (replicate nkeys (0 :+ 0)))
    Right mainInverse = inv
    inv = Mat.inverse mainMat
    resMat = Mat.fromLists $ (map ((: []) . snd) opsForMat) ++ (replicate (nkeys - length opsForMat) [0 :+ 0])

    toMat :: Point -> ([Complex Float], Complex Float)
    toMat (At k c) = (replicate (ids M.! k - 1) (0 :+ 0) ++ [1 :+ 0] ++ replicate (nkeys - ids M.! k) (0 :+ 0), c)
    toMat (Delta k c m k')
      | ik < ik' = (replicate (ik - 1) (0 :+ 0) ++ [1 :+ 0] ++ replicate (ik' - ik - 1) (0 :+ 0) ++ [-m] ++ replicate (nkeys - ik') (0 :+ 0), c)
      | otherwise = (replicate (ik' - 1) (0 :+ 0) ++ [-m] ++ replicate (ik - ik' - 1) (0 :+ 0) ++ [1 :+ 0] ++ replicate (nkeys - ik) (0 :+ 0), c)
      where
        ik = ids M.! k
        ik' = ids M.! k'
    toMat (Between k' k k'')
      | ik < ik' && ik' < ik'' = (replicate (ik - 1) (0 :+ 0) ++ [2 :+ 0] ++ replicate (ik' - ik - 1) (0 :+ 0) ++ [(-1) :+ 0] ++ replicate (ik'' - ik' - 1) (0 :+ 0) ++ [(-1) :+ 0] ++ replicate (nkeys - ik'') (0 :+ 0), 0 :+ 0)
      | ik < ik'' && ik'' < ik' = (replicate (ik - 1) (0 :+ 0) ++ [2 :+ 0] ++ replicate (ik'' - ik - 1) (0 :+ 0) ++ [(-1) :+ 0] ++ replicate (ik' - ik'' - 1) (0 :+ 0) ++ [(-1) :+ 0] ++ replicate (nkeys - ik') (0 :+ 0), 0 :+ 0)
      | ik'' < ik && ik < ik' = (replicate (ik'' - 1) (0 :+ 0) ++ [(-1) :+ 0] ++ replicate (ik - ik'' - 1) (0 :+ 0) ++ [2 :+ 0] ++ replicate (ik' - ik - 1) (0 :+ 0) ++ [(-1) :+ 0] ++ replicate (nkeys - ik') (0 :+ 0), 0 :+ 0)
      | ik' < ik && ik < ik'' = (replicate (ik' - 1) (0 :+ 0) ++ [(-1) :+ 0] ++ replicate (ik - ik' - 1) (0 :+ 0) ++ [2 :+ 0] ++ replicate (ik'' - ik - 1) (0 :+ 0) ++ [(-1) :+ 0] ++ replicate (nkeys - ik'') (0 :+ 0), 0 :+ 0)
      | ik'' < ik' && ik' < ik = (replicate (ik'' - 1) (0 :+ 0) ++ [(-1) :+ 0] ++ replicate (ik' - ik'' - 1) (0 :+ 0) ++ [(-1) :+ 0] ++ replicate (ik - ik' - 1) (0 :+ 0) ++ [2 :+ 0] ++ replicate (nkeys - ik) (0 :+ 0), 0 :+ 0)
      | ik' < ik'' && ik'' < ik = (replicate (ik' - 1) (0 :+ 0) ++ [(-1) :+ 0] ++ replicate (ik'' - ik' - 1) (0 :+ 0) ++ [(-1) :+ 0] ++ replicate (ik - ik'' - 1) (0 :+ 0) ++ [2 :+ 0] ++ replicate (nkeys - ik) (0 :+ 0), 0 :+ 0)
      | otherwise = error "Messed up my conditions"
      where
        ik = ids M.! k
        ik' = ids M.! k'
        ik'' = ids M.! k''

-- part2 :: Input -> Output
part2 input = buildMatrix "X" simplifiedIl -- map show $ take 5 $ map -- (\i -> (S.filter (hasAt i) $ relatedKeys i, length $ nub $ concatMap (opsOf i) $ relatedKeys i)) $ simplifiedIl --
  where
    inpList = concat $ M.elems input
    simplifiedIl = (!! 4) $ iterate (\il -> foldl (\i k -> map (solveP k) i) il $ allAt il) inpList

    relatedKeys = relatedTo S.empty "X"

    allAt = filter isAt
    findAt il k = find ((== k) . srcAt) $ allAt il
    hasAt il k = isJust $ findAt il k

    solveP :: Point -> Point -> Point
    solveP (At k c) (At k' c') = (At k' c')
    solveP (At k c) (Delta k' c' m k'')
      | k == k' = At k (c - c')
      | k == k'' = At k' (c + c')
      | otherwise = Delta k' c' m k''
    solveP (At k c) (Between k' k'' k''') -- k'' = k' /2+ k''' /2 <-> k' = 2k'' - k'''
    -- \| k == k' = Delta k'' (c / 2) ((-1) / 2 :+ 0) k'''
      | k == k'' = Delta k' (2 * c) ((-1) :+ 0) k'''
      --  \| k == k''' = Delta k'' (c / 2) ((-1) / 2 :+ 0) k'''
      | otherwise = Between k' k'' k'''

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

-- 2026/Day07 Part1: (149,149) in 0.000s
-- 2026/Day07 Part2: (752,651) in 0.000s -> (690,553) with Delta-> (649, 515) with Between

{-
module Day07.Main (day07) where

isBetween :: Point -> Bool
isBetween (Between _ _ _) = True
isBetween _ = False

isAt :: Point -> Bool
isAt (At _ _) = True
isAt _ = False

type Input =  [Point]

type Output = Point

parseInput :: String -> Input
parseInput =  map readPoint . lines
  where
    splitPointAt :: String -> [[String]]
    splitPointAt s = s =~ "(.*) is at (.*),(.*)" :: [[String]]

    splitDelta :: String -> [[String]]
    splitDelta s = s =~ "(.*) is \\+*(.*),\\+*(.*) from (.*)" :: [[String]]

    splitBetween :: String -> [[String]]
    splitBetween s = s =~ "(.*) is between (.*) and (.*)" :: [[String]]

    readPoint :: String -> Point
    readPoint s
      | "is at" `isInfixOf` s = let [[_, k, x, y]] = splitPointAt s in At k ((read x) :+ (read y))
      | "from" `isInfixOf` s = let [[_, key, x, y, k2]] = splitDelta s in Delta key ((read x) :+(read y)) k2
      | "between" `isInfixOf` s = let [[_, k, k2, k3]] = splitBetween s in Between k2 k k3
      | otherwise = error "nooo"

relatedPoints :: String -> Input -> [Point]
relatedPoints key input = nub . concatMap (opsOf input). S.toList $ relatedTo S.empty key input

-- buildMatrix :: Input -> String -> (Matrix (Complex Int), Map String Int)
buildMatrix key input
  | isRight inv = (Mat.! (ids M.! key,1)) $ mainInverse * resMat
  | otherwise = trace (show (inv)) (0:+0)
  where
    keys = S.toList $ relatedTo S.empty key input
    nkeys = length keys
    ops = nub $ concatMap (opsOf input) keys
    ids = M.fromList $ zip keys [1..]
    mat = Mat.zero (length keys) (length keys)
    opsForMat = map toMat ops

    mainMat = Mat.fromLists $ (map fst opsForMat) ++ (replicate (nkeys-length opsForMat)(replicate nkeys (0:+0)))
    Right mainInverse = inv
    inv =  Mat.inverse mainMat
    resMat = Mat.fromLists $(map ((:[]) . snd) opsForMat) ++ (replicate (nkeys-length opsForMat) [0:+0])

    toMat :: Point -> ([Complex Float], Complex Float)
    toMat (At k c) =  (replicate (ids M.! k - 1) (0:+0) ++ [1:+0] ++ replicate (nkeys - ids M.! k) (0:+0), c)
    toMat (Delta k c k')
      | ik < ik' = (replicate (ik - 1) (0:+0) ++ [1:+0] ++ replicate (ik'-ik-1) (0:+0) ++ [(-1):+0] ++ replicate (nkeys - ik') (0:+0), c)
      | otherwise = (replicate (ik' - 1) (0:+0) ++ [(-1):+0] ++ replicate (ik-ik'-1) (0:+0) ++ [1:+0] ++ replicate (nkeys - ik) (0:+0), c)
        where
          ik = ids M.! k
          ik' = ids M.! k'
    toMat (Between k' k k'')
      | ik < ik' && ik' < ik'' =  (replicate (ik - 1) (0:+0) ++ [2:+0] ++ replicate (ik'-ik-1) (0:+0) ++ [(-1):+0] ++ replicate (ik'' - ik'-1) (0:+0) ++ [(-1):+0] ++ replicate (nkeys - ik'') (0:+0), 0:+0)
      | ik < ik'' && ik'' < ik' = (replicate (ik - 1) (0:+0) ++ [2:+0] ++ replicate (ik''-ik-1) (0:+0) ++ [(-1):+0] ++ replicate (ik' - ik''-1) (0:+0) ++ [(-1):+0] ++ replicate (nkeys - ik') (0:+0), 0:+0)
      | ik'' < ik && ik < ik' =   (replicate (ik'' - 1) (0:+0) ++ [(-1):+0] ++ replicate (ik-ik''-1) (0:+0) ++ [2:+0] ++ replicate (ik' - ik-1) (0:+0) ++ [(-1):+0] ++ replicate (nkeys - ik') (0:+0), 0:+0)
      | ik' < ik && ik < ik'' =   (replicate (ik' - 1) (0:+0) ++ [(-1):+0] ++ replicate (ik-ik'-1) (0:+0) ++ [2:+0] ++ replicate (ik'' - ik-1) (0:+0) ++ [(-1):+0] ++ replicate (nkeys - ik'') (0:+0), 0:+0)
      | ik'' < ik' && ik' < ik =  (replicate (ik'' - 1) (0:+0) ++ [(-1):+0] ++ replicate (ik'-ik''-1) (0:+0) ++ [(-1):+0] ++ replicate (ik - ik'-1) (0:+0) ++ [2:+0] ++ replicate (nkeys - ik) (0:+0), 0:+0)
      | ik' < ik'' && ik'' < ik = (replicate (ik' - 1) (0:+0) ++ [(-1):+0] ++ replicate (ik''-ik'-1) (0:+0) ++ [(-1):+0] ++ replicate (ik - ik''-1) (0:+0) ++ [2:+0] ++ replicate (nkeys - ik) (0:+0), 0:+0)
      | otherwise = error "Messed up my conditions"
        where
          ik = ids M.! k
          ik' = ids M.! k'
          ik'' = ids M.! k''

-- k + -k'/2+ -k''/2 = 0

-- part1 :: Input -> Output
part1 = buildMatrix "SHOVEL"
-- "SHOVEL": 149 names, 149 equations

-- part2 :: Input -> Output
part2 = buildMatrix "X"
-- "X": 752 names, 651 equations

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
-}
