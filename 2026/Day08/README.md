---
title: 2026/Day08
---

This day was a nice puzzle, it put some spaghetti into my brain when I was trying to find a pattern on paper for a few hours (including in the subway...), but I find the solution very elegant.

## Parsing

A nice day where the input is easily parsed

```hs
type Input = (String, Integer, Integer)

type Output = String

parseInput :: String -> Input
parseInput input = (seed, read start, read len)
  where
    [_ : seed : _, _ : start : _, _ : len : _] = map (splitOn ": ") $ lines input

```

## Part 1

Initially, for part1, I had the naive string building method as explained in the subject, but needless to say, it was useless for part2, and still slower for part 1 than my new solution

## Part 2

Now goes the fun stuff, at first I thought

> Yeah well that's not too bad, I can just discard what's already been used, and keep going

...

Well actually no... and as can be seen with my input, I did not use `Int`, it took me quite some time to understand that my result was incorrect simply because of unplanned and un-notified overflow...

So I found a nice pattern :

when you have a seed, no matter the size of the seed the next elements will always follow some pattern :

```txt
0 | 2 1 | 4 3 2 | 6 5 4 3 | ...
1   2 3   4 5 6   7 8 9 10| ...
```

With this we can notice a few things:

- Each new set begins with the char at position `(set - 1) * 2`
- The position of each new set can be easily calculated as the sum from 1 to n : `n*(n+1)/2`

With this, its just a matter of building the string backwards :
- To build Id `8`, I need to build id `5`, to build Id `5`, I just need to build id `3`...

(When using the new Id, I still need to subtract the actual size of the seed, to verify that we are not already using it, but otherwise)

```hs
binSearch :: (Integer -> Integer) -> Integer -> Integer -> Integer -> Integer
binSearch f minn maxn i
  | minn + 1 >= maxn = minn
  | f midn < i = binSearch f midn maxn i
  | otherwise = binSearch f minn midn i
  where
    midn = div (maxn + minn) 2

retro :: String -> Integer -> Char
retro seed id
  | id <= toInteger (length seed) = (seed !! (integerToInt id - 1))
  | otherwise = retro seed ni
  where
    f n = div (n * (n + 1)) 2
    ni = ((n - 1) * 2) - dn + 1
    fn = f (n - 1) + 1
    dn = iforn - fn
    iforn = id - toInteger (length seed)
    n = 1 + binSearch f 0 iforn iforn

part1 :: Input -> Output
part1 (seed, start, len) = map (retro seed) $ ids
  where
    ids = take (integerToInt len) [start ..]

part2 :: Input -> Output
part2 (seed, start, len) = part1 (seed, start + 100000000000000, len)
```
