---
title: 2026/Day03
---

## Parsing

Today, we start having to interpret a bit the input, but it a soft start, a simple grid where we have (or not) a tree.

So we can easily represent it as a Boolean matrix

```hs
parseInput :: String -> Input
parseInput = Mat.fromLists . map (map (== '#')) . lines
```

## Part 1

In order to verify how many squares of trees, we have, I decided to find every square with top left corner at `X`,`Y` and size `S`

I created a data type square for ease of use :

```hs
data Square = Square {x :: Int, y :: Int, s :: Int}
```

```hs
tlCorners = [Square x y s | x <- [1 .. w - 1], y <- [1 .. h - 1], s <- [1 .. min (w - x) (h - y)]]
```

Now that I have all possible squares, I just need to verify which ones have trees on all four corners :

```hs
isTreeSquare :: Matrix Bool -> Square -> Bool
isTreeSquare forest (Square x y s) = all (forest !) [(x, y), (x + s, y), (x, y + s), (x + s, y + s)]
```

And I decided to make it more generic instead of manually marking each corners :

```hs
isTreeSquare :: Matrix Bool -> Square -> Bool
isTreeSquare forest (Square x y s) = all (forest !) [(x + i * s, y + j * s) | i <- [0 .. 1], j <- [0 .. 1]]
```

This way I can have every grid of rectangles with increments `S`, but since `S` the grid I am interested has only one cell in each direction (square), then I keep `1` as limit.


With everything that we have, we can easily now find the solution by plugging every part together :

```hs
isTreeSquare :: Matrix Bool -> Square -> Bool
isTreeSquare forest (Square x y s) = all (forest !) [(x + i * s, y + j * s) | i <- [0 .. 1], j <- [0 .. 1]]

part1 :: Input -> Output
part1 forest = length $ filter (isTreeSquare forest) [Square x y s | x <- [1 .. w - 1], y <- [1 .. h - 1], s <- [1 .. min (w - x) (h - y)]]
  where
    w = Mat.nrows forest
    h = Mat.ncols forest
```

## Part 2

Now, part 2, we can also have rotations of squares so I just need to find every rotation of every square that I have

Since I already have the top left corner, I decided to stick with the most left corner, then top, and I will then have the rotation indicated as the number of cells the next corner needs in Y, here for example square with dimensions 3 -1:

```
...#. <- indicatory corner : +3 in X, and -1 in Y
#.... <- base corner
.....
....#
.#...
```

Now that we have a new parameter, we need to update the data type,

```hs
data Square = Square {x :: Int, y :: Int, s :: Int, s' :: Int}
```

With some math to find the bounds for the `s'` (rotation), we land with this formula:

```hs
rotate :: Input -> Square -> [Square]
rotate forest (Square x y s 0) = [Square x y s s' | s' <- [max (-y + 1) (x + s - w) .. 0]]
  where
    w = Mat.nrows forest
```

Now, we also need to build a new checker to calculate all corners for the new squares, but this time making it generic seems too convoluted for nothing :

```hs
isTreeSquare :: Matrix Bool -> Square -> Bool
isTreeSquare forest (Square x y s s') = all (forest !) [(y, x), (y + s', x + s), (y + s, x - s'), (y + s' + s, x + s - s')]
-- with generic
isTreeSquare forest (Square x y s s') = all (forest !) [(y + i * s' + j * s, x + i * s - j * s') | i <- [0 .. 1], j <- [0 .. 1]]
```

Now that we have all the items necessary, we just need to group everything together, and adapt some of part1 to avoid code duplication:

```hs
isTreeSquare :: Matrix Bool -> Square -> Bool
isTreeSquare forest (Square x y s s') = all (forest !) [(y, x), (y + s', x + s), (y + s, x - s'), (y + s' + s, x + s - s')]

part1 :: Input -> Output
part1 forest = length $ filter (isTreeSquare forest) [Square x y s 0 | x <- [1 .. w - 1], y <- [1 .. h - 1], s <- [1 .. min (w - x) (h - y)]]
  where
    w = Mat.nrows forest
    h = Mat.ncols forest

rotate :: Input -> Square -> [Square]
rotate forest (Square x y s 0) = [Square x y s s' | s' <- [max (-y + 1) (x + s - w) .. 0]]
  where
    w = Mat.nrows forest

part2 :: Input -> Output
part2 forest = length $ filter (isTreeSquare forest) [Square x y s s' | x <- [1 .. w - 1], y <- [1 .. h - 1], s <- [1 .. min (w - x) (h - y)], s' <- [max (-y + 1) (x + s - w) .. 0]]
  where
    w = Mat.nrows forest
    h = Mat.ncols forest
```
