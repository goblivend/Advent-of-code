---
title: 2026/Day04
---

## Prerequisites

## Parsing

```hs
data Colors = Red | Orange | Yellow | Green | Blue | Violet | Any deriving (Ord, Eq, Show)

parseInput :: String -> Input
parseInput = map (map parseColor) . lines
  where
    parseColor 'r' = Red
    parseColor 'o' = Orange
    parseColor 'y' = Yellow
    parseColor 'g' = Green
    parseColor 'b' = Blue
    parseColor 'v' = Violet
    parseColor '?' = Any
    parseColor c = error ("color not taken into account:" ++ show c)
```

## Part 1

In order to do part1, I first thought about doing it with brute force: build the correct solution, and validate it.

Since it was impossible to do it this way for part2, I reworked my part1, and landed with this main algorithm:

First, instead of having a list of colors, I will have a map, with the index as key, and a set of possibilities as value (for the any color)

This way, I can try with any solution of length `n`, and verify that all elements of index modulo `n`, have a common subset, otherwise there is no solution `n`

```hs
shortest :: [Colors] -> Int
shortest cs = head $ filter isMatch [1 ..]
  where
    ncs = length cs
    -- build the map :
    mcs = M.fromAscList $ zip [1 ..] $ map fillAny $ map S.singleton cs
    -- Replace the Any color with a complete set (to be able to do intersections on the sets)
    fillAny s
      | Any `S.member` s = S.fromList [Red, Orange, Yellow, Green, Blue, Violet]
      | otherwise = s

    -- For a solution n, verify all indices i from 1 to n, there must be a subset for the intersection of each cell `i+n*j`
    isMatch n = all matchs [1 .. n]
      where
        matchs i = not . S.null $ foldl1 S.intersection [mcs M.! (i + n * j) | j <- [0 .. div ncs n], i + n * j <= ncs]
```

Now that we have the main algorithm, we just need to apply it to all barcodes, and sum the result

```hs
part1 :: Input -> Output
part1 = sum . map shortest
```

## Part 2

With part1 well polished, the part2 is simple enough, we just need to create one big barcode, and apply the same algorithm

```hs
part2 :: Input -> Int
part2 = shortest . concat
```

## Bonus: Shell

This time the shell solution was a whole lot less fun, it works, but 10mins, and nothing interesting except the use of lists

[Day04.sh](https://github.com/goblivend/Advent-of-code/blob/main/2026/Day04/day04.sh)
