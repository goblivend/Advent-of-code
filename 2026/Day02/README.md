---
title: 2026/Day02
---

## Prerequisites

## Parsing

For the parsing, we simply need no know which waypoint color it is, so an easy thing is to have it as ints

```hs
type Input = [Int]

type Output = Int

parseInput :: String -> Input
parseInput = catMaybes . map ((flip elemIndex) "oygbvr")
```

## Part 1

For part 1, we need to calculate the distance between each 2 waypoints we follow, and sum it up at the end, so for the individual sums, we can have this:

```hs
travel :: Int -> Int -> Int
travel pos way = dep (way - pos)
  where
    dep dist
      | dist < 1 = dist + 6
      | otherwise = dist
```

A dist of `0` meaning we have the same waypoint, so we need to find the next one -> `6` spots further

And this can be summarized as :

```hs
travel :: Int -> Int -> Int
travel = ((+) 1) . (`mod` 6) . ((+) (-1)) .: (flip (-))
```

Now that we have the single operation, we can now split the work and calculate the result

```hs
part1 :: Input -> Output
part1 = sum . uncurry (zipWith travel) . first (-1 :) . dupe
```

And we end up with this for part1:

```hs
travel :: Int -> Int -> Int
travel = ((+) 1) . (`mod` 6) . ((+) (-1)) .: (flip (-))

part1 :: Input -> Output
part1 = sum . uncurry (zipWith travel) . first (-1 :) . dupe
```

## Part 2

Part 2 is more or less the same, but with sorting the waypoints, so that we make as much distance each step, so we can just order them

```hs
part2 :: Input -> Int
part2 = part1 . reverse . sort
```

## Bonus part in Shell

As per yesterday, I had fun making it also in shell

```sh
M='while read c;do N=$((N+1+(c-C+5)%6)) C=$c;done;echo $N';tr roygbv 612345|fold -w1|(tee >(sh -c "$M">&3)|sort -r|sh -c "$M")3>&1
```
