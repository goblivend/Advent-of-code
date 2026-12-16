module AOC.Utils (allEq, biject, allNeighbours, binSearch, cartDist, colors, directNeighbours, inBound, mergeSorted, mergeSortedOn, pairs, resetColor, toTuple, (.:), (!)) where

import Data.List (tails)
import Data.Map (Map)
import Data.Map qualified as M (elems, fromList, keysSet, member, null, (!))
import Data.Matrix (Matrix)
import Data.Matrix qualified as Mat
import Data.Maybe (fromJust, isJust)
import Data.Set qualified as S (toList, union, unions)

infixr 8 .:

(.:) :: (c -> d) -> (a -> b -> c) -> a -> b -> d
(.:) f g = \x y -> f (g x y)

allEq :: (Eq b) => [b] -> Bool
allEq [] = True
allEq (e : l) = all (uncurry (==)) $ zip (e : l) l

cartDist :: (Int, Int) -> (Int, Int) -> Int
cartDist (x, y) (x', y') = abs (x - x') + abs (y - y')

directNeighbours :: (Int, Int) -> [(Int, Int)]
directNeighbours (x, y) = [(x - 1, y), (x + 1, y), (x, y - 1), (x, y + 1)]

allNeighbours :: (Int, Int) -> [(Int, Int)]
allNeighbours (x, y) = [(x + i, y + j) | i <- [-1 .. 1], j <- [-1 .. 1], i /= 0 || j /= 0]

pairs :: [a] -> [(a, a)]
pairs l = [(x, y) | (x : rest) <- tails l, y <- rest]

toTuple :: [a] -> (a, a)
toTuple (a : b : _) = (a, b)
toTuple _ = error "Not enough elements in list to call toTuple"

binSearch :: forall a b. (Num a, Integral a, Num b, Ord b) => (a -> b) -> a -> a -> b -> a
binSearch f minn maxn i
  | minn + 1 >= maxn = minn
  | f midn < i = binSearch f midn maxn i
  | otherwise = binSearch f minn midn i
  where
    midn = (maxn + minn) `div` 2

mergeSorted :: Ord a => [a] -> [a] -> [a]
mergeSorted [] l = l
mergeSorted l [] = l
mergeSorted (e:l) (e':l')
  | e == e' = e:e': mergeSorted l l'
  | e < e' = e: mergeSorted l (e':l')
  | otherwise = e': mergeSorted (e:l) l'

mergeSortedOn :: Ord b => (a -> b) -> [a] -> [a] -> [a]
mergeSortedOn _ [] l = l
mergeSortedOn _ l [] = l
mergeSortedOn f (e:l) (e':l')
  | fe == fe' = e:e': mergeSortedOn f l l'
  | fe < fe' = e: mergeSortedOn f l (e':l')
  | otherwise = e': mergeSortedOn f (e:l) l'
    where
      fe = f e
      fe' = f e'

biject :: Ord k => Map k (Map k a) -> Map k (Map k a)
biject mp = {-# SCC biject #-} M.fromList $ filter (not . M.null . snd) [(k, M.fromList [(k', fromJust $ get k k') | k' <- keys, isJust (get k k')]) | k <- keys]
  where
    get k k'
      | k `M.member` mp && k' `M.member` mk = Just $ mk M.! k'
      | k' `M.member` mp && k `M.member` mk' = Just $ mk' M.! k
      | otherwise = Nothing
      where
        mk = mp M.! k
        mk' = mp M.! k'
    keys = S.toList . S.union (M.keysSet mp) . S.unions . map M.keysSet . M.elems $ mp

colors :: [String]
colors = ["\\\\e[31m", "\\\\e[32m", "\\\\e[33m", "\\\\e[34m", "\\\\e[35m", "\\\\e[36m", "\\\\e[90m", "\\\\e[91m", "\\\\e[92m", "\\\\e[93m", "\\\\e[94m", "\\\\e[95m", "\\\\e[96m"]

resetColor :: String
resetColor = "\\\\e[0m"

(!) :: (Ord k, Show k) => Map k a -> k -> a
(!) m k
  | k `M.member` m = m M.! k
  | otherwise = error ("Not a member of map " ++ show k)

inBound :: Matrix a -> (Int, Int) -> Bool
inBound mat (x, y) = x > 0 && y > 0 && x <= w && y <= h
  where
    h = Mat.nrows mat
    w = Mat.ncols mat
