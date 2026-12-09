module Day09.Main (day09) where

import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Runtime (printRuntime)
import AOC.Utils
import Control.Monad (when)
import Control.Parallel.Strategies (parMap, rseq)
import Data.List (group, sort, sortOn, subsequences, find)
import Data.List.Extra (maximumOn, minimumOn)
import Data.Map (Map)
import Data.Map qualified as M (adjust, delete, filter, fromAscList, keys, null, size, (!))
import Data.Maybe (fromJust, isJust, listToMaybe, fromMaybe)
import Data.Tuple
import Data.Tuple.Extra (first, second, (&&&))
import Debug.Trace
import Data.Matrix (Matrix)
import Data.Matrix qualified as Mat
import Data.Set (Set)
import Data.Set qualified as S

data Trace = Damaged | TopLeftCorner | TopRightCorner | BottomLeftCorner | BottomRightCorner | UpDown | LeftRight | Blocked deriving (Eq, Show)

type Input = Matrix Trace

type Output = Int

parseInput :: String -> Input
parseInput = Mat.fromLists. map (map readTrace). lines
  where
    readTrace 'F' = TopLeftCorner
    readTrace '7' = TopRightCorner
    readTrace 'L' = BottomLeftCorner
    readTrace 'J' = BottomRightCorner
    readTrace '-' = LeftRight
    readTrace '|' = UpDown
    readTrace '.' = Damaged
    readTrace '#' = Blocked
    readTrace c = error ("Unknown Trace :" ++ show c)

canConnect (x, y) Blocked (x',y') = False
canConnect (x, y) Damaged (x',y') = True
canConnect (x, y) TopLeftCorner (x',y') = x' < x || y' < y -- F
canConnect (x, y) TopRightCorner (x',y') = x' > x || y' < y -- 7
canConnect (x, y) BottomLeftCorner (x',y') = (x' < x || y' > y) -- L
canConnect (x, y) BottomRightCorner (x',y') = x' > x || y' > y -- J
canConnect (x, y) LeftRight (x',y') = y' == y -- -
canConnect (x, y) UpDown (x',y') = x' == x -- |

inBound mat (x, y) = x>0 && y>0 && x <= w && y <= h
  where
    h = Mat.nrows mat
    w = Mat.ncols mat

connect (x,y) cs
  | length cs /= 2 = Damaged
  | x == x' && x == x'' = UpDown
  | y == y' && y == y'' = LeftRight
  | y < y' && x < x'' = TopLeftCorner -- F
  | y < y' && x > x'' = TopRightCorner -- F
  | y > y' && x < x'' = BottomLeftCorner -- F
  | y > y' && x > x'' = BottomRightCorner -- F
  | otherwise =connect (x,y) [(x'', y''), (x', y')]-- error ("at:" ++ show (x,y)++"CS missed " ++ show cs)
    where
      [(x', y'), (x'', y'')] = cs

fill mat (x,y)
  | length unDamaged == 2 = Mat.setElem (connect (x,y) unDamaged) (y, x) mat
  | otherwise = Mat.setElem (connect (x,y) connections) (y, x) mat
  where
    connections = filter (\(x',y') -> canConnect (x,y) (mat Mat.! (y',x')) (x',y')) $ filter (inBound mat) $ directNeighbours (x,y)
    unDamaged = filter (\(x', y') -> mat Mat.! (y', x')/= Damaged) connections
    newT = connect (x,y) connections


fillDamaged mat = foldl fill mat $ filter (\(x,y) -> Damaged == mat Mat.! (y,x)) [(x,y ) | x<-[1..w], y<-[1..h]]
  where
    h = Mat.nrows mat
    w = Mat.ncols mat

evalMat mat = sum [ (evalCell(x,y) (mat Mat.! (y,x))) | x<-[1..w], y<-[1..h]]
  where
    h = Mat.nrows mat
    w = Mat.ncols mat
evalMult (x,y) = y + (x-1)*1000
evalCell xy UpDown = 2 * evalMult xy
evalCell xy LeftRight = 3 * evalMult xy
evalCell xy TopLeftCorner = 5 *evalMult xy
evalCell xy TopRightCorner = 7 *evalMult xy
evalCell xy BottomLeftCorner = 11 *evalMult xy
evalCell xy BottomRightCorner = 13 *evalMult xy
evalCell xy _ = 0 *evalMult xy

maxFill :: Input -> Input
maxFill = fst . fromJust . find (uncurry (==)).  uncurry zip . (id &&& tail). iterate fillDamaged

-- part1 :: Input -> Output
part1 = evalMat . maxFill

leadingTo :: (Int, Int) -> Trace -> [(Int, Int)]
leadingTo (x,y) UpDown = [(x, y-1), (x, y+1)]
leadingTo (x,y) LeftRight = [(x-1, y), (x+1, y)]
leadingTo (x,y) TopLeftCorner = [(x+1, y), (x, y+1)]
leadingTo (x,y) TopRightCorner = [(x-1, y), (x, y+1)]
leadingTo (x,y) BottomLeftCorner = [(x+1, y), (x, y-1)]
leadingTo (x,y) BottomRightCorner = [(x-1, y), (x, y-1)]
leadingTo (x,y) t = error ("Not supposed to be on trace: " ++ show t ++ " at: " ++ show (x,y))

isClosedLoop :: Input -> Bool
isClosedLoop mat = _isClosedLoop S.empty start (head $ (\e -> trace (show e) e ) $ leadingTo start $ (mat Mat.!) $ swap start)
  where
    start = head $ filter (\(x,y) -> Blocked /= mat Mat.! (y,x)) [(x,y ) | x<-[1..w], y<-[1..h]]
    size = length $ filter (\(x,y) -> Blocked /= mat Mat.! (y,x)) [(x,y ) | x<-[1..w], y<-[1..h]]
    h = Mat.nrows mat
    w = Mat.ncols mat

    _isClosedLoop :: Set (Int, Int) -> (Int, Int) -> (Int, Int) -> Bool
    _isClosedLoop seen xy (x',y')
      | S.size seen == size = True
      | xy `S.member` seen = False
      |  otherwise = _isClosedLoop (S.insert xy seen) (x', y') (head next)
      where
        next = filter (/= xy) $ leadingTo (x',y') (mat Mat.! (y', x'))

connectMultiple (x,y) cs
  | length cs == 2 = [connect (x,y) cs]
  | otherwise = [UpDown | (x, y-1)`elem` cs && (x, y+1)`elem` cs]++
                [LeftRight | (x-1, y)`elem` cs && (x+1, y)`elem` cs]++
                [TopLeftCorner | (x+1, y)`elem` cs && (x, y+1)`elem` cs]++
                [TopRightCorner | (x-1, y)`elem` cs && (x, y+1)`elem` cs]++
                [BottomLeftCorner | (x+1, y)`elem` cs && (x, y-1)`elem` cs]++
                [BottomRightCorner | (x-1, y)`elem` cs && (x, y-1)`elem` cs]

dfs :: Input -> Maybe Input
dfs mat
  | length damaged == 0 && isClosedLoop mat = Just mat
  | length damaged == 0 = Nothing
  | otherwise = fromMaybe Nothing $ find isJust $ parMap rseq dfs $ matrices
  where
    matrices :: [Input]
    matrices = map maxFill $ map (\c -> Mat.setElem c (damY, damX) mat) choices
    choices = connectMultiple (damX,damY) connections
    connections = filter (\(x',y') -> canConnect (damX,damY) (mat Mat.! (y',x')) (x',y')) $ filter (inBound mat) $ directNeighbours (damX,damY)
    (damX, damY) = head damaged
    damaged = filter (\(x,y) -> Damaged == mat Mat.! (y,x)) [(x,y ) | x<-[1..w], y<-[1..h]]
    h = Mat.nrows mat
    w = Mat.ncols mat

-- part2 :: Input -> Int
part2 = evalMat . fromJust . dfs

day09 :: [String] -> IO ()
day09 args = do
  let (help, input, p1, p2) = getDefaultFlags 2026 09 args

  if help
    then defaultUsage 2026 09
    else do
      content <- readFile input
      let inp = parseInput content
      when p1 $ printRuntime ((++) "2026/Day09 Part1: " . show) (return (part1 inp))
      when p2 $ printRuntime ((++) "2026/Day09 Part2: " . show) (return (part2 inp))
