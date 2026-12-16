module Day09.Main (day09) where

import AOC.Cli (defaultUsage, getDefaultFlags, getVisuFlag)
import AOC.Runtime (printRuntime)
import AOC.Utils
import Control.Monad (when)
import Data.Either
import Data.List (find, nub, sortOn)
import Data.List.Extra (groupOn)
import Data.Map (Map)
import Data.Map qualified as M (empty, insert, keys, member, notMember, (!))
import Data.Matrix (Matrix)
import Data.Matrix qualified as Mat
import Data.Maybe (fromJust, fromMaybe, isJust)
import Data.Set (Set)
import Data.Set qualified as S
import Data.Tuple
import Data.Tuple.Extra ((&&&))
import Debug.Trace

data Trace = Damaged | TopLeftCorner | TopRightCorner | BottomLeftCorner | BottomRightCorner | UpDown | LeftRight | Blocked deriving (Eq, Show, Ord)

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

canConnect :: (Int, Int) -> Trace -> (Int, Int) -> Bool
canConnect (_, _) Blocked (_, _) = False
canConnect (_, _) Damaged (_, _) = True
canConnect (x, y) TopLeftCorner (x', y') = x' < x || y' < y -- F
canConnect (x, y) TopRightCorner (x', y') = x' > x || y' < y -- 7
canConnect (x, y) BottomLeftCorner (x', y') = x' < x || y' > y -- L
canConnect (x, y) BottomRightCorner (x', y') = x' > x || y' > y -- J
canConnect (_, y) LeftRight (_, y') = y' == y -- -
canConnect (x, _) UpDown (x', _) = x' == x -- |

connect :: (Int, Int) -> [(Int, Int)] -> Trace
connect xy [] = error ("No possible connection at: " ++ show xy)
connect xy [_] =  error ("Only one possible connection at: " ++ show xy)
connect (x, y) [(x', y'), (x'', y'')]
  | x == x' && x == x'' = UpDown -- |
  | y == y' && y == y'' = LeftRight -- -
  | y < y' && x < x'' = TopLeftCorner -- F
  | y < y' && x > x'' = TopRightCorner -- 7
  | y > y' && x < x'' = BottomLeftCorner -- L
  | y > y' && x > x'' = BottomRightCorner -- J
  | otherwise = connect (x, y) [(x'', y''), (x', y')]
connect _ _ = Damaged

fillDamaged :: Input -> Input
fillDamaged input = foldl fill input [(x, y) | x <- [1 .. w], y <- [1 .. h], Damaged == input Mat.! (y, x)]
  where
    h = Mat.nrows input
    w = Mat.ncols input

    fill :: Input -> (Int, Int) -> Input
    fill mat (x, y)
      | length unDamaged == 2 = Mat.setElem (connect (x, y) unDamaged) (y, x) mat
      | otherwise = Mat.setElem (connect (x, y) connections) (y, x) mat
      where
        connections = filter (\(x', y') -> canConnect (x, y) (mat Mat.! (y', x')) (x', y')) . filter (inBound mat) $ directNeighbours (x, y)
        unDamaged = filter (\(x', y') -> mat Mat.! (y', x') /= Damaged) connections

maxFill :: Input -> Input
maxFill = fst . fromJust . find (uncurry (==)) . uncurry zip . (id &&& tail) . iterate fillDamaged

evalMat :: Input -> Int
evalMat mat = sum [(evalCell (x, y) (mat Mat.! (y, x))) | x <- [1 .. w], y <- [1 .. h]]
  where
    h = Mat.nrows mat
    w = Mat.ncols mat

_evalMult :: (Int, Int) -> Int
_evalMult (x, y) = y + (x - 1) * 1000

evalCell :: (Int, Int) -> Trace -> Int
evalCell xy UpDown = 2 * _evalMult xy
evalCell xy LeftRight = 3 * _evalMult xy
evalCell xy TopLeftCorner = 5 * _evalMult xy
evalCell xy TopRightCorner = 7 * _evalMult xy
evalCell xy BottomLeftCorner = 11 * _evalMult xy
evalCell xy BottomRightCorner = 13 * _evalMult xy
evalCell xy _ = 0 * _evalMult xy

part1 :: Input -> Output
part1 = evalMat . maxFill

setCells :: Input -> [(Int, Int)]
setCells mat = [(x, y) | x <- [1 .. w], y <- [1 .. h], (mat Mat.! (y, x)) `notElem` [Damaged, Blocked]]
  where
    h = Mat.nrows mat
    w = Mat.ncols mat

unsetCells :: Input -> [(Int, Int)]
unsetCells mat = [(x, y) | x <- [1 .. w], y <- [1 .. h], mat Mat.! (y, x) == Damaged]
  where
    h = Mat.nrows mat
    w = Mat.ncols mat

leadingTo :: (Int, Int) -> Trace -> [(Int, Int)]
leadingTo (x, y) UpDown = [(x, y - 1), (x, y + 1)]
leadingTo (x, y) LeftRight = [(x - 1, y), (x + 1, y)]
leadingTo (x, y) TopLeftCorner = [(x + 1, y), (x, y + 1)]
leadingTo (x, y) TopRightCorner = [(x - 1, y), (x, y + 1)]
leadingTo (x, y) BottomLeftCorner = [(x + 1, y), (x, y - 1)]
leadingTo (x, y) BottomRightCorner = [(x - 1, y), (x, y - 1)]
leadingTo (x, y) t = error ("Not supposed to be on trace: " ++ show t ++ " at: " ++ show (x, y))

findNextCell :: Input -> Either [((Int, Int), Trace)] ((Int, Int), [Trace])
findNextCell mat
  | length groups > 0 && (length . snd . head $ head groups) == 1 = Left $ map (\(xy, (c:_)) -> (xy, c)) $ head groups
  | length groups > 0 = Right . head $ head groups
  | otherwise = error ("Have not found any available cell")
  where
    groups = groupOn (length . snd) . sortOn (length . snd) . map (id &&& choices) $ filter (`M.member` colorGroups)$ unsetCells mat

    colorGroups = getAllGroups mat

    choices xy = nub $ connectMultiple xy connections (filter (\(x, y) -> Damaged /= mat Mat.! (y, x)) connections)
      where
        connections = filter avoidCycling $ filter (\(x', y') -> canConnect xy (mat Mat.! (y', x')) (x', y')) $ filter (inBound mat) $ directNeighbours xy
        -- Taking a damaged cell, check that a neighbouring Damage cell is mustn't be connected to the same group
        avoidCycling :: (Int, Int) -> Bool
        avoidCycling xy' = ((/= Damaged) . (mat Mat.!) $ swap xy') || (xy' `M.notMember` colorGroups) || ((colorGroups M.! xy) /= (colorGroups M.! xy' ))

connectMultiple :: (Int, Int) -> [(Int, Int)] -> [(Int, Int)] -> [Trace]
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

dfs :: Int -> Input -> Maybe Input
dfs d mat
  | (length . nub $ unsetCells mat) == 0 = Just mat
  | isLeft eNextCell = dfs (d+1) sureMatrix
  | otherwise = fromMaybe Nothing $ find isJust $ map (dfs (d + 1)) $ matrices
  where
    matrices :: [Input]
    matrices = map maxFill . map (\c -> Mat.setElem c (uY, uX) mat) $ unsureChoices

    sureMatrix = maxFill $ foldl (\m ((x,y), c) -> Mat.setElem c (y, x) m) mat sureChoices

    sureChoices = fromLeft [] eNextCell
    ((uX, uY), unsureChoices) = fromRight ((0,0), []) eNextCell
    eNextCell = findNextCell mat

findGroup :: (Int, Int) -> Input -> Set (Int, Int)
findGroup start mat = S.unions $ map (_findGroup (S.empty) start) (leadingTo start $ (mat Mat.!) $ swap start)
  where
    size = length $ filter (\(x, y) -> Blocked /= mat Mat.! (y, x)) [(x, y) | x <- [1 .. w], y <- [1 .. h]]
    h = Mat.nrows mat
    w = Mat.ncols mat

    _findGroup :: Set (Int, Int) -> (Int, Int) -> (Int, Int) -> Set (Int, Int) -- True : complete; False: not finishable: Int,Int: next cell
    _findGroup seen xy (x', y')
      | mat Mat.! (y', x') == Damaged = seen -- Started here -- trace ("damaged: " ++ show (y',x'))
      | S.size seen == size = trace "Complete cycle" seen -- Finished : cycle complete
      | xy `S.member` seen = seen -- Found a cycle but not complete
      |  otherwise = res -- trace (show ((x', y'), seen, next, res))
      where
        res = S.union (S.insert (x', y') seen) $ S.unions $ map (_findGroup (S.insert xy seen) (x', y')) next
        next = filter (/= xy) $ leadingTo (x', y') (mat Mat.! (y', x'))

getAllGroups :: Input -> Map (Int, Int) Int
getAllGroups input = foldl (\c (k, k') -> M.insert k' (c M.! k) c) mainCycles neighs
  where
    neighs = concatMap (\k -> map (k,) . filter ((== Damaged) . (input Mat.!). swap) $ leadingTo k $ (input Mat.!) $ swap k) $ M.keys mainCycles
    mainCycles = fst $ foldl (\(seen, n) xy -> if xy `M.member` seen then (seen, n) else (foldl (\seen' xy' -> M.insert xy' n seen') (M.insert xy n seen) $ findGroup xy input, n+1)) (M.empty, 0) allSetCells
    allSetCells = setCells input

part2 :: Input -> Int
part2 = evalMat . fromJust . dfs 1 . maxFill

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

showColoredGrid :: Input -> String
showColoredGrid input = ((++) "\n\n") $ unlines $ map concat [[if (x,y) `M.member` cycles then colorise (x,y) else [getC (x,y)]| x <- [1 .. w]] | y <- [1 .. h]]
  where
    h = Mat.nrows input
    w = Mat.ncols input
    allColors = cycle colors
    colorise xy =  color ++ (getC xy) : resetColor
      where
        color = allColors !! (cycles M.! xy)
    cycles = getAllGroups input

    getC (x,y) = (uncoloredGrid !! (y-1)) !! (x-1)
    uncoloredGrid = lines $ showGrid input

visualise :: Input -> String
visualise = showColoredGrid . maxFill

day09 :: [String] -> IO ()
day09 args = do
  let (help, input, p1, p2) = getDefaultFlags 2026 09 args
  let visu = getVisuFlag args
  if help
    then defaultUsage 2026 09
    else do
      content <- readFile input
      let inp = parseInput content
      when p1 $ printRuntime ((++) "2026/Day09 Part1: " . show) (return (part1 inp))
      when p2 $ printRuntime ((++) "2026/Day09 Part2: " . show) (return (part2 inp))
      when visu $ putStrLn $ visualise inp
