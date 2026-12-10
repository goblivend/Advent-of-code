---
title: 2026/Day10
---

Back to some easier days...

## Parsing

Today, we have a labyrinth, and we need to find some path, as with any labyrinth, we cannot go through wall, so the best representation I found was a `Map`, which contains only the possible cells a robot can pass through, and the list of robots' starting positions

```hs
data Cell = Path | Shelter | Robot | Crystal deriving (Eq, Show, Ord)

type Region = Map (Int, Int) Cell
type Bots = [(Int, Int)]

type Input = [(Region, Bots)]
```

For the parsing nothing easier, each region is separated by 2 new lines, then each region is simply a char grid, after, just a question of filtering the crystals, and getting the robots out of the maze.

```hs
parseInput :: String -> Input
parseInput = map (makeInput . mapRegion . lines) . splitOn "\n\n"
  where
    mapC '.' = Path
    mapC '@' = Robot
    mapC 'S' = Shelter
    mapC '#' = Crystal
    mapC c = error ("Not supposed to see :" ++ show c)

    mapRegion = M.fromList . filter ((/= Crystal) . snd) . concat  . map (\(y, l) -> map (\(x, c) -> ((x, y), mapC c)) $ zip [0 ..] l) . zip [0 ..]
    makeInput region = (grid, bots)
      where
        bots = map fst . filter ((== Robot) . snd) $ M.toList region
        grid = foldl (\g b -> M.insert b Path g) region bots

```

## Part 1

For the part1 I first tried to do something more complicated than I should have because of a single phrase in the subject:

> Two robots may not simultaneously occupy the same path or shelter.

But looking at the input, by only going through paths, the robots cannot go on each other's shelters nor paths, so this brings unnecessary bother.

The solution I found was to simply do a bfs on each robot and sum the total

```hs
findShelter :: Region -> [(Int, Int)] -> Int -- input malformed, need to be careful about bot collision, but bots seem to be separated
findShelter grid bots = sum $ map (uncurry bfs) paramBots
  where
    paramBots = map (S.singleton &&& const S.empty) bots
    bfs ps seen
      | any ((== Shelter) . (grid M.!))  ps = 0
      | otherwise = 1 + bfs (nps) (S.union ps seen)
      where
        botsPos = filter (`S.notMember` seen) . filter (`M.member` grid) . directNeighbours
        nps = S.fromList $ concatMap botsPos $ S.toList ps

part1 :: Input -> Int
part1 = product . map (uncurry findShelter)
```

## Part 2

For part2, the game got worse, now we need to control all robots of a region at once (this was expected seeing how 2 robots of a region were otherwise isolated)

Naturally, the first thing I thought of was a simple bfs, as per part1

```hs
findShelter2 :: Set [(Int, Int)] -> Int -> Region -> Set [(Int, Int)] -> Int
findShelter2 seen grid bots
  | any (all ((== Shelter) . (grid M.!))) bots = 0
  | otherwise = 1 + findShelter2 nseen grid nBots
  where
    nseen = S.union seen bots
    nBots = S.difference nbotsPotential nseen
    move op b = if b' `M.notMember` grid then b else b'
      where
        b' = op b
    nbotsPotential = S.fromList . concat $ S.map (\bs -> [map (move op) bs | op <- [left, right, up, down]]) $ bots

part2 :: Input -> Int
part2 = product . map (uncurry (findShelter2 S.empty). second (S.singleton))
```

As can be expected this solution brings too many possible positions, especially seeing how high the part1 solutions went (~200) and ~2 to 6 new positions per position -> this goes exponential real fast, and only at 20 moves, we already have tens of millions of bots positions to calculate.

I tried, a few things, but the most effective solution I found was to score each set of bots against part1, and only take the bests looking solutions:

```hs
findShelter2 :: Set [(Int, Int)] -> Int -> Region -> Set [(Int, Int)] -> Int
findShelter2 seen acc grid bots
  | S.size bots == 0 = 0 -- in case my conditions are too restrictive I would like some indication, and not go into an infinite loop
  | any (all ((== Shelter) . (grid M.!))) bots = acc
  | otherwise = findShelter2 nseen (acc + 1) grid nBots
  where
    nseen = S.union seen bots
    nBots = S.difference nbotsPotential nseen
    move op b = if b' `M.notMember` grid then b else b'
      where
        b' = op b
    nbotsPotential = S.fromList . concat $ S.map (\bs -> [map (move op) bs | op <- [left, right, up, down]]) $ bts

    bts = if (acc >= 10 && acc <= 30) || (acc `mod` 30 == 0) then goodBots else bots -- since it is costly I need to limit when to clean off, and these parameters seemed to give the best results
    goodBots = S.fromList $ take 500 $ sortOn (findShelter grid) $ S.toList bots

part2 :: Input -> Int
part2 = product . map (uncurry (findShelter2 S.empty 0). second (S.singleton))
```
