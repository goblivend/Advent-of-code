module Day03.Main (day03) where

import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Runtime (printRuntime)
import Control.Monad (when)
import Data.Matrix (Matrix, (!))
import Data.Matrix qualified as Mat

type Input = Matrix Bool

type Output = Int

data Square = Square {x :: Int, y :: Int, s :: Int, s' :: Int}

parseInput :: String -> Input
parseInput = Mat.fromLists . map ((== '#') <$>) . lines

isTreeSquare :: Matrix Bool -> Square -> Bool
isTreeSquare forest (Square x y s s') = all (forest !) [(y, x), (y + s', x + s), (y + s, x - s'), (y + s' + s, x + s - s')]

getSquareCorners :: Input -> [Square]
getSquareCorners forest = [Square x y s 0 | x <- [1 .. w - 1], y <- [1 .. h - 1], s <- [1 .. min (w - x) (h - y)]]
  where
    w = Mat.ncols forest
    h = Mat.nrows forest

part1 :: Input -> Output
part1 forest = length . filter (isTreeSquare forest) $ getSquareCorners forest

rotate :: Input -> Square -> [Square]
rotate forest (Square x y s _) = [Square x y s s' | s' <- [max (-y + 1) (x + s - w) .. 0]]
  where
    w = Mat.ncols forest

part2 :: Input -> Output
part2 forest = length . filter (isTreeSquare forest) . concatMap (rotate forest) $ getSquareCorners forest

day03 :: [String] -> IO ()
day03 args = do
  let (help, input, p1, p2) = getDefaultFlags 2026 03 args

  if help
    then defaultUsage 2026 03
    else do
      content <- readFile input
      let inp = parseInput content
      when p1 $ printRuntime ((++) "2026/Day03 Part1: " . show) (return (part1 inp))
      when p2 $ printRuntime ((++) "2026/Day03 Part2: " . show) (return (part2 inp))
