module Day09.Main (day09) where

import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Runtime (printRuntime)
import AOC.Utils
import Control.Monad (when)
import Control.Parallel.Strategies (parMap, rseq)
import Data.Either
import Data.List (find, group, nub, sort, sortOn, subsequences)
import Data.List.Extra (maximumOn, minimumOn)
import Data.Map (Map)
import Data.Map qualified as M (adjust, delete, filter, fromAscList, keys, null, size, (!))
import Data.Matrix (Matrix)
import Data.Matrix qualified as Mat
import Data.Maybe (fromJust, fromMaybe, isJust, isNothing, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as S
import Data.Tuple
import Data.Tuple.Extra (first, second, (&&&))
import Debug.Trace

data Trace = Damaged | TopLeftCorner | TopRightCorner | BottomLeftCorner | BottomRightCorner | UpDown | LeftRight | Blocked deriving (Eq, Show)

type Input = Matrix Trace

type Output = Int

parseInput :: String -> Input
parseInput = Mat.fromLists . map (map readTrace) . lines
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

canConnect (x, y) Blocked (x', y') = False
canConnect (x, y) Damaged (x', y') = True
canConnect (x, y) TopLeftCorner (x', y') = x' < x || y' < y -- F
canConnect (x, y) TopRightCorner (x', y') = x' > x || y' < y -- 7
canConnect (x, y) BottomLeftCorner (x', y') = (x' < x || y' > y) -- L
canConnect (x, y) BottomRightCorner (x', y') = x' > x || y' > y -- J
canConnect (x, y) LeftRight (x', y') = y' == y -- -
canConnect (x, y) UpDown (x', y') = x' == x

inBound mat (x, y) = x > 0 && y > 0 && x <= w && y <= h
  where
    h = Mat.nrows mat
    w = Mat.ncols mat

connect (x, y) cs
  | length cs /= 2 = Damaged
  | x == x' && x == x'' = UpDown
  | y == y' && y == y'' = LeftRight
  | y < y' && x < x'' = TopLeftCorner -- F
  | y < y' && x > x'' = TopRightCorner -- 7
  | y > y' && x < x'' = BottomLeftCorner -- L
  | y > y' && x > x'' = BottomRightCorner -- J
  | otherwise = connect (x, y) [(x'', y''), (x', y')] -- error ("at:" ++ show (x,y)++"CS missed " ++ show cs)
  where
    [(x', y'), (x'', y'')] = cs

fill mat (x, y)
  | length unDamaged == 2 = Mat.setElem (connect (x, y) unDamaged) (y, x) mat
  | otherwise = Mat.setElem (connect (x, y) connections) (y, x) mat
  where
    connections = filter (\(x', y') -> canConnect (x, y) (mat Mat.! (y', x')) (x', y')) $ filter (inBound mat) $ directNeighbours (x, y)
    unDamaged = filter (\(x', y') -> mat Mat.! (y', x') /= Damaged) connections
    newT = connect (x, y) connections

fillDamaged mat = foldl fill mat $ filter (\(x, y) -> Damaged == mat Mat.! (y, x)) [(x, y) | x <- [1 .. w], y <- [1 .. h]]
  where
    h = Mat.nrows mat
    w = Mat.ncols mat

evalMat mat = sum [(evalCell (x, y) (mat Mat.! (y, x))) | x <- [1 .. w], y <- [1 .. h]]
  where
    h = Mat.nrows mat
    w = Mat.ncols mat

evalMult (x, y) = y + (x - 1) * 1000

evalCell xy UpDown = 2 * evalMult xy
evalCell xy LeftRight = 3 * evalMult xy
evalCell xy TopLeftCorner = 5 * evalMult xy
evalCell xy TopRightCorner = 7 * evalMult xy
evalCell xy BottomLeftCorner = 11 * evalMult xy
evalCell xy BottomRightCorner = 13 * evalMult xy
evalCell xy _ = 0 * evalMult xy

maxFill :: Input -> Input
maxFill = fst . fromJust . find (uncurry (==)) . uncurry zip . (id &&& tail) . iterate fillDamaged

-- part1 :: Input -> Output
part1 = evalMat . maxFill

leadingTo :: (Int, Int) -> Trace -> [(Int, Int)]
leadingTo (x, y) UpDown = [(x, y - 1), (x, y + 1)]
leadingTo (x, y) LeftRight = [(x - 1, y), (x + 1, y)]
leadingTo (x, y) TopLeftCorner = [(x + 1, y), (x, y + 1)]
leadingTo (x, y) TopRightCorner = [(x - 1, y), (x, y + 1)]
leadingTo (x, y) BottomLeftCorner = [(x + 1, y), (x, y - 1)]
leadingTo (x, y) BottomRightCorner = [(x - 1, y), (x, y - 1)]
leadingTo (x, y) t = error ("Not supposed to be on trace: " ++ show t ++ " at: " ++ show (x, y))

isClosedLoop :: Input -> Bool
isClosedLoop mat = _isClosedLoop S.empty start (head $ leadingTo start $ (mat Mat.!) $ swap start)
  where
    start = head $ filter (\(x, y) -> Blocked /= mat Mat.! (y, x)) [(x, y) | x <- [1 .. w], y <- [1 .. h]]
    size = length $ filter (\(x, y) -> Blocked /= mat Mat.! (y, x)) [(x, y) | x <- [1 .. w], y <- [1 .. h]]
    h = Mat.nrows mat
    w = Mat.ncols mat

    _isClosedLoop :: Set (Int, Int) -> (Int, Int) -> (Int, Int) -> Bool
    _isClosedLoop seen xy (x', y')
      | S.size seen == size = True
      | xy `S.member` seen = False
      | otherwise = _isClosedLoop (S.insert xy seen) (x', y') (head next)
      where
        next = filter (/= xy) $ leadingTo (x', y') (mat Mat.! (y', x'))

findNextCell :: (Int, Int) -> Input -> Either Bool (Int, Int) -- True : complete; False: not finishable: Int,Int: next cell
findNextCell start mat = _findNextCell S.empty start (head $ leadingTo start $ (mat Mat.!) $ swap start)
  where
    size = length $ filter (\(x, y) -> Blocked /= mat Mat.! (y, x)) [(x, y) | x <- [1 .. w], y <- [1 .. h]]
    h = Mat.nrows mat
    w = Mat.ncols mat

    _findNextCell :: Set (Int, Int) -> (Int, Int) -> (Int, Int) -> Either Bool (Int, Int) -- True : complete; False: not finishable: Int,Int: next cell
    _findNextCell seen xy (x', y')
      | mat Mat.! (y', x') == Damaged = Right (x', y') -- Started here
      | S.size seen == size = Left True -- Finished : cycle complete
      | xy `S.member` seen = Left False -- Found a cycle but not complete
      | isJust mNextDamaged = Right nextDamaged
      | otherwise = _findNextCell (S.insert xy seen) (x', y') (head next)
      where
        Just nextDamaged = mNextDamaged
        mNextDamaged = find ((== Damaged) . (\(x, y) -> mat Mat.! (y, x))) next
        next = filter (/= xy) $ leadingTo (x', y') (mat Mat.! (y', x'))

connectMultiple (x, y) cs forced
  | length cs == 2 = [connect (x, y) cs]
  | length forced > 2 = []
  | length forced == 2 =
      [UpDown | (x, y - 1) `elem` forced && (x, y + 1) `elem` forced]
        ++ [LeftRight | (x - 1, y) `elem` forced && (x + 1, y) `elem` forced]
        ++ [TopLeftCorner | (x + 1, y) `elem` forced && (x, y + 1) `elem` forced]
        ++ [TopRightCorner | (x - 1, y) `elem` forced && (x, y + 1) `elem` forced]
        ++ [BottomLeftCorner | (x + 1, y) `elem` forced && (x, y - 1) `elem` forced]
        ++ [BottomRightCorner | (x - 1, y) `elem` forced && (x, y - 1) `elem` forced]
  | length forced == 1 =
      [UpDown | (x, y - 1) `elem` cs && (x, y + 1) `elem` cs && ((x, y - 1) `elem` forced || (x, y + 1) `elem` forced)]
        ++ [LeftRight | (x - 1, y) `elem` cs && (x + 1, y) `elem` cs && ((x - 1, y) `elem` forced || (x + 1, y) `elem` forced)]
        ++ [TopLeftCorner | (x + 1, y) `elem` cs && (x, y + 1) `elem` cs && ((x + 1, y) `elem` forced || (x, y + 1) `elem` forced)]
        ++ [TopRightCorner | (x - 1, y) `elem` cs && (x, y + 1) `elem` cs && ((x - 1, y) `elem` forced || (x, y + 1) `elem` forced)]
        ++ [BottomLeftCorner | (x + 1, y) `elem` cs && (x, y - 1) `elem` cs && ((x + 1, y) `elem` forced || (x, y - 1) `elem` forced)]
        ++ [BottomRightCorner | (x - 1, y) `elem` cs && (x, y - 1) `elem` cs && ((x - 1, y) `elem` forced || (x, y - 1) `elem` forced)]
  | otherwise =
      [UpDown | (x, y - 1) `elem` cs && (x, y + 1) `elem` cs]
        ++ [LeftRight | (x - 1, y) `elem` cs && (x + 1, y) `elem` cs]
        ++ [TopLeftCorner | (x + 1, y) `elem` cs && (x, y + 1) `elem` cs]
        ++ [TopRightCorner | (x - 1, y) `elem` cs && (x, y + 1) `elem` cs]
        ++ [BottomLeftCorner | (x + 1, y) `elem` cs && (x, y - 1) `elem` cs]
        ++ [BottomRightCorner | (x - 1, y) `elem` cs && (x, y - 1) `elem` cs]

toChar :: Trace -> Char
toChar UpDown = '|'
toChar LeftRight = '-'
toChar TopLeftCorner = 'F'
toChar TopRightCorner = '7'
toChar BottomLeftCorner = 'L'
toChar BottomRightCorner = 'J'
toChar Damaged = '.'
toChar Blocked = '#'

showGrid :: Input -> String
showGrid input = unlines $ [[(toChar $ input Mat.! (y, x)) | x <- [1 .. Mat.ncols input]] | y <- [1 .. Mat.nrows input]]

dfs :: Int -> (Int, Int) -> Input -> Maybe Input -- 19740 total -- atm : nice 18650 -- Moved to 300 remaining, but looping there for some reason
dfs d start mat
  | unsolvables > 0 = Nothing
  | isLeft eNextCell && finished = Just mat
  | isLeft eNextCell = trace ("Backtrack") Nothing
  | otherwise = fromMaybe Nothing $ find isJust $ map (dfs (d + 1) (damX, damY)) $ matrices
  where -- trace ("At:" ++ show d ++ ", Checking: " ++ show (unsetM, length matrices, (damX, damY), choices) ++ "\n" ++ showGrid mat)
    matrices :: [Input]
    matrices = map (maxFill) $ map (\c -> Mat.setElem c (damY, damX) mat) choices -- {- maxFill -} $
    choices = nub $ connectMultiple (damX, damY) connections (filter (\(x, y) -> Damaged /= mat Mat.! (y, x)) connections)
    connections = filter (\(x', y') -> canConnect (damX, damY) (mat Mat.! (y', x')) (x', y')) $ filter (inBound mat) $ directNeighbours (damX, damY)

    unsolvables = length $ filter (== 0) $ map length $ map findConnections $ nUnsets

    findConnections (tX, tY) = nub $ connectMultiple (tX, tY) cons (filter (\(x, y) -> Damaged /= mat Mat.! (y, x)) cons)
      where
        cons = filter (\(x', y') -> canConnect (tX, tY) (mat Mat.! (y', x')) (x', y')) $ filter (inBound mat) $ directNeighbours (tX, tY)

    -- nUnsets = S.fromList $ unsetCells matFilled
    -- matFilled = fst . fromJust . find (uncurry (==)).  uncurry zip . (id &&& tail)$ iterate  (\m -> foldl fill m unsets) mat
    unsetM = length $ nUnsets
    nUnsets = nub $ unsetCells mat

    (Left finished) = eNextCell
    eNextCell = findNextCell start mat
    (Right (damX, damY)) = eNextCell
    h = Mat.nrows mat
    w = Mat.ncols mat

    -- allCycles =
    setted = filter (\(x, y) -> (mat Mat.! (y, x)) `notElem` [Damaged, Blocked]) [(x, y) | x <- [1 .. w], y <- [1 .. h]]

unsetCells mat = filter (\(x, y) -> (mat Mat.! (y, x)) == Damaged) [(x, y) | x <- [1 .. w], y <- [1 .. h]]
  where
    h = Mat.nrows mat
    w = Mat.ncols mat

-- part2 :: Input -> Int
part2 mat = trace (showGrid $ maxFill mat) evalMat . fromJust $ dfs 1 start (maxFill mat)
  where
    start = head $ filter (\(x, y) -> (mat Mat.! (y, x)) `notElem` [Damaged, Blocked]) [(x, y) | x <- [1 .. w], y <- [1 .. h]]
    h = Mat.nrows mat
    w = Mat.ncols mat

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
