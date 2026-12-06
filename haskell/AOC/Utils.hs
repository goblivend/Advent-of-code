module AOC.Utils (allEq, allNeighbours, cartDist, directNeighbours, pairs, toTuple, (.:)) where

import Data.List (tails)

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
