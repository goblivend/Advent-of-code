---
title: 2026/Day06
---

[Main.hs](https://github.com/goblivend/Advent-of-code/blob/main/2026/Day06/Main.hs)

## Parsing

Today, we have a graph, so a nice representation is a Map with an id as key, and a list of neighbour ids as value (we use a set for later).

```hs
type Links = Map Int (Set Int)

type Input = Links

parseInput :: String -> Input
parseInput = M.fromList . map (getLight . splitOn "-") . lines
  where
    getLight [l, s] = (read l, S.fromList values)
      where
        values = map read $ splitOn "," s
```

But, we know the input is supposed to be a bijection, the given data is not necessarily bijected, so we need to ensure it manually:

```hs
parseInput :: String -> Input
parseInput = M.fromListWith (S.union) . concatMap (getLight . splitOn "-") . lines
  where
    getLight [l, s] = (read l, S.fromList values) : (map (\k -> (k, S.singleton (read l))) values)
      where
        values = map read $ splitOn "," s
```

Now, technically the parsing is over, except we could have a bonus information, useful for both parts: distance between lights:

So we need a type, which will allow us, for each pair of light to have its distance, we could go with tuple, but lists will allow us to easily order them, so our type will be:

```hs
type Distances = Map [Int] Int
```

Now, its a simple BFS to find the shortest path

```hs
getDistances :: Links -> Distances
getDistances links = M.fromList [([i, j], bfs i S.empty (S.singleton j)) | i <- (M.keys links), j <- (M.keys links), i < j]
  where
    bfs :: Int -> Set Int -> Set Int -> Int
    bfs d seen curr
      | d `S.member` curr = 0
      | otherwise = 1 + bfs d nSeen (S.difference nCurr nSeen)
      where
        nSeen = S.union seen curr
        nCurr = S.unions $ S.map (links M.!) curr
```

> Note that if we were to do this in python, this step would be very long, since we are explicitly asking to compute every single distance, but in haskell, we are lazy, so this function does not actually calculate it when you call it, but only when you ask for a specific result. So unused distances, will not be calculated.

and to complete our parsing, we just need to add the distances to our input:

```hs
type Input = (Links, Distances)

parseInput :: String -> Input
parseInput str = (links, getDistances links)
  where
    links = -- as previously
```

## Part 1

For part1, we need to find the center of the square grid, so we now the grid is odd (one center).

And a nice property, is that from the center, the distance to each corner is the same, so we just need to find the corners (2 links only), and to find the first light that matches this description:

```hs
part1 :: Input -> Output
part1 (links, distances) = head $ filter (\i -> allEq $ map ((distances M.!) . sort . (: [i])) corners) insiders
  where
    insiders = M.keys $ M.filter (((==) 4) . S.size) links
    corners = M.keys $ M.filter (((==) 2) . S.size) links
```

## Part 2

Now we reach the big boy.

This part took quite some time, and was the longest to clean-up, speed-up, and generally improve.

We need to find the coordinates of the `2026` light based on 3 lights for which we know the coordinates:

### Prepare high level

```hs
lightPresets :: Map (Int, Int) Int
lightPresets = M.fromList [((47, 30), 1), ((29, 59), 2), ((56, 35), 3)]
```

Let's do it step by step, first, we want to place as many lights as possible, let's keep with BFS style

```hs
part2 :: Input -> (Int, Int)
part2 (links, dists) = place (S.fromDistinctAscList [1 .. 3]) lightPresets
  where
    place :: Set Int -> Map (Int, Int) Int -> Maybe (Map (Int, Int) Int)
    place seen placed
      | S.member 2026 seen = Just placed -- We placed 2026, we can just return if we want
      | S.null sAdjacents = Just placed -- there is no more neighbours to place, we finished
      | otherwise = place newSeen newPlaced -- recursive call to place more
      where
        -- ...
```

### Recursive place call

To simplify let's say we have found the possible new lights we could place this round, we first need to filter them to only get the ones with the least number of possible positions (to simplify, assume, we already made enough filters to always have some)

And after filtering them we can simply place them in the grid, and keep going

```hs
place :: Set Int -> Map (Int, Int) Int -> Maybe (Map (Int, Int) Int)
place seen placed
  | -- ...
  | otherwise = place newSeen newPlaced
  where
    -- ...
    newSeen = S.union seen . S.fromList $ map fst singleLights
    newPlaced = foldl (\m (l, p) -> M.insert p l m) placed singleLights

    -- For when we have only one position per light, easier to unpack the lists here
    singleLights :: [(Int, (Int, Int))]
    singleLights = map (second head) . findLight $ M.toAscList poss2

    -- find all the lights with the least amount of possible positions (all 1 position, all 2 positions, ...)
    findLight :: [(Int, [(Int, Int)])] -> [(Int, [(Int, Int)])]
    findLight = head . groupOn (length . snd) . sortOn (length . snd)
```

### Find lights' possible positions

Now the big work begins, we need to find all lights that are adjacent to already placed ones

```hs
-- Find all new light numbers to place
sAdjacents :: Set Int
sAdjacents = (`S.difference` seen) . S.unions $ S.map (links M.!) seen
```

#### Filter based on direct neighbours

Now that we have all adjacent lights that we have not yet seen (all possible lights this round), we need to know where each could go based on its placed neighbours

```hs
-- For each light, find the position of its neighbour(s)
neighbourPositions :: Map Int [(Int, Int)]
neighbourPositions = M.fromSet (\c -> M.keys . M.filter (`S.member` (links M.! c)) $ placed) sAdjacents

-- Based on the neighbour's positions, filter the remaining position for each new light (intersection of the cells between all of the neighbours)
poss :: Map Int [(Int, Int)]
poss = M.map (S.toAscList . foldl1 S.intersection . map (S.fromList . directNeighbours)) neighbourPositions
```

Now that based on the placed direct neighbours we have narrowed down the possibilities, we could stop here and use this as results, but sometimes it would not be enough.

#### Filter based on distances

To keep filtering, we will now verify based on other placed lights, their distances to these

first, we need to select the lights that will be our base :

After some thoughts and trials, I found that this was the most time consuming part, so having the least number of elements is critical, and having them well separated helps for the accuracy

So I decided to use the 4 lights closest to each corner

(another solution, was to use the first and last, which would, I assume match the top left, and bottom right)

```hs
-- to filter by distance, having points spread out is better, finding the most spread out light placed
corners = [tl, tr, bl, br] -- [head l, last l]
  where
    l = M.assocs placed
    l1 = sortOn (uncurry (+) . fst) l
    l2 = sortOn (uncurry (-) . fst) l
    tl = head l1
    br = last l1
    tr = last l2
    bl = head l2
```

Now that I have the locked lights, let's calculate their distances using the graph:

```hs
-- Find distance of already set lights, to narrow which positions are possible for the new lights
dis :: Map Int [((Int, Int), Int)]
dis = {-# SCC dists #-} M.fromSet (\c -> map (second ((dists M.!) . sort . (:[c]))) corners) sAdjacents
```

And now let's compare the distances based on cartesian coordinates, and filter only the positions that have the same distance using both calculations

```hs
-- For each light position, verify that its cartesian distance would match with the graph
poss2 :: Map Int [(Int, Int)]
poss2 = M.fromSet (\c -> filter (\xy -> all (uncurry (==)) $ map (first (cartDist xy)) (dis M.! c)) (poss M.! c)) sAdjacents
```

And that's it, we have filtered enough our lights, we now have a nice `place` function that recursively adds our lights to the grid

### Clean up the result

And finally to cleanup, we just want the `x,y` coordinates of the `2026` light for the result

```hs
part2 :: Input -> String
part2 (links, dists) = (tail . init) . show . fst . head . M.assocs . M.filter (== 2026) . fromJust $ place (S.fromDistinctAscList [1 .. 3]) lightPresets
  where
    -- ....
```

### Additional edge cases

We've seen the best case scenario (and the one that happens with my input), but we could have other possibilities with less lenient inputs

It could happen, that no matter our efforts to clean up the possible positions, we find no light containing only one possibility.

If this is the case, we need to choose only one position, commit, and backtrack if necessary:

```hs
place :: Set Int -> Map (Int, Int) Int -> Maybe (Map (Int, Int) Int)
place seen placed
  | length positions > 1 = fmap fromJust $ find isJust recs -- no light have only 1 possible position, need to try, and potentially backtrack
  -- ...
  where
    -- if we have more than 1 possibility at least, we only place one of the lights, and we backtrack if necessary
    recs = map (\k -> place (S.insert light seen) (M.insert k light placed)) positions
    (light, positions) = head lights

    -- For when we have only one position per light, easier to unpack the lists here
    singleLights = map (second head) lights
    lights = findLight $ M.toAscList poss2
```

### Bonus: Visualisation

I wanted to look at how the grid got filled, so I added some lines of code to log each step of the process, and created a script to parse it, and generate a gif:

![visualisation](https://raw.githubusercontent.com/goblivend/Advent-of-code/refs/heads/main/2026/Day06/visualisation.gif)

I will not explain it in details, but basically, I print the grid as a matrix of `0` and `1` (whether I have a light placed or not), and then for each of these input, I generate an image and I add it to the gif:

[Visu.hs](https://github.com/goblivend/Advent-of-code/blob/main/2026/Day06/Visu.hs)

```hs
generate :: String -> Image PixelRGB8
generate input = generateImage (\x y -> pixel (x + 25, y + 19)) (length (head m) - 30) (length m - 26)
  where
    (_ : m) = lines input

    pixel (30, 47) = PixelRGB8 0 0 255
    pixel (59, 29) = PixelRGB8 0 255 0
    pixel (35, 56) = PixelRGB8 255 0 0
    pixel (x, y)
      | (x, y) == (50, 33) && c == '1' = PixelRGB8 255 255 0
      | c == '0' = PixelRGB8 0 0 0
      | c == '1' = PixelRGB8 255 255 255
      | otherwise = error (show c)
      where
        c = ((m !! (y - 1)) !! (x - 1))

main :: IO ()
main = do
  [file] <- getArgs
  content <- readFile file
  let matrices = splitOn "\n\n" content

  let res = writeGifAnimation "out.gif" 1 LoopingForever $ map (upScale 5 . generate) matrices
  case res of
    Left s -> putStrLn s
    Right io -> io
```

And, to use it, you just need to add this to the .cabal, at the root of the project:

```cabal
executable 2026-d02-visu
    import:           warnings
    hs-source-dirs:   .

    main-is:          ./2026/Day06/Visu.hs

    build-depends:    time,
                      containers,
                      base,
                      extra,
                      JuicyPixels,
                      AOC,
                      AOC2025,
                      AOC2026

    default-language: GHC2021
```
