---
title: 2026/Day12
---

## Prerequisites

For this day, I added 2 new function to my utils:

First, I noticed that merging 2 sorted arrays by concatenating, then sorting was quite long and inefficient, so I quickly made this to help save a few cycles

```hs
mergeSorted :: Ord a => [a] -> [a] -> [a]
mergeSorted [] l = l
mergeSorted l [] = l
mergeSorted (e:l) (e':l')
  | e == e' = e:e': mergeSorted l l'
  | e < e' = e: mergeSorted l (e':l')
  | otherwise = e': mergeSorted (e:l) l'
```

Then, I decided to store today's graphs as Maps, but since they are un directed, I need to have the same exact result for the distance between k/k' and k'/k:

```hs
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
```

## Parsing

The parsing was quite straight forward, each subsection is split by a decreasing number of newline, just as usual

```hs
type RecursiveMap = Map (Int, Int) Char

type MundaneMap = Set (Int, Int)

type Input = Map Char (RecursiveMap, MundaneMap)

parseMundane :: [String] -> MundaneMap
parseMundane m = S.fromList [(x, y) | y <- [0 .. length m - 1], x <- [0 .. length m - 1], (m !! y) !! x == '.']

parseInput :: String -> Input
parseInput = M.fromList . map parseMap . splitOn "\n\n\n"
  where
    parseRecursive m = M.fromList [((x, y), (m !! y) !! x) | y <- [0 .. length m - 1], x <- [0 .. length m - 1]]
    parseMap map = (roomName, (parseRecursive $ lines recursive, parseMundane . filter (/= []) $ lines mundane))
      where
        [room, recursive, mundane] = splitOn "\n\n" map
        (roomName : _) = drop 6 room
```

## Main solving part

As it's the last day, there is only one part (good enough to be a usual 2 parts, but well).

To begin, we are given 2 types of maps:
- First one, is a simple labyrinth
- Second one, is a recursive blueprint for maps

### Mundane Maps

So, for the first map, its a simple path-finding algorithm

```hs
-- Bfs to find potential path distance between 2 points
solveMundane :: MundaneMap -> (Int, Int) -> (Int, Int) -> Int
solveMundane mp start end =  _solveMundane S.empty (S.singleton start)
  where
    _solveMundane seen curr
      | end `S.member` curr = 0
      | S.null curr || recCall == -1 = -1
      | otherwise = 1 + recCall
      where
        recCall = _solveMundane (S.union seen curr) . S.filter (`S.notMember` seen) . S.filter (`S.member` mp) . S.unions $ S.map (S.fromList . directNeighbours) curr

-- Find all the sides, and find all the paths through from one entry to another
solveMundanes :: MundaneMap -> Map (Int, Int) (Map (Int, Int) Int)
solveMundanes mp = biject . M.fromList $ filter (not . M.null . snd) [(start,) . M.fromList $ filter ((/= -1) . snd) [(end, solveMundane mp start end) | end <- anySide, end < start] | start <- anySide]
  where
    anySide = left ++ up ++ down ++ right
    mapl = S.toList mp
    left = head . groupOn fst $ sortOn fst mapl
    up = head . groupOn snd$ sortOn snd mapl
    right = head . groupOn fst $ reverse $ sortOn fst mapl
    down = head . groupOn snd $ reverse $ sortOn snd mapl
```

### Recursive Maps: Building

Now, to easily solve the recursive maps, we first need to build them, so from the recursive input, I take each of the previous recursion's results and update and merge them to fit in the new map:

```hs
buildMap :: Int -> RecursiveMap -> Map Char (Map (Int, Int) (Map (Int, Int) Int)) -> Map (Int, Int) (Map (Int, Int) Int)
buildMap d recMp acc = {-# SCC buildMap #-}  bridge . M.unions $ map buildSecMap $ M.keys recMp
  where
    recMapSide = (+ 1) . maximum $ map fst $ M.keys recMp
    mapSide = recMapSide ^ d -- Here is the line that took me soo long to find, since I had to debug with huge maps have results displaying the issue
    moveTo (i, j) (x', y') = (mapSide * i + x', mapSide * j + y')

    bridge mp = foldr (\(k, k') -> addLink k k' . addLink k' k) mp [(k, k') | k <- ks, k' <- ks, k < k', cartDist k k' == 1]
      where
        addLink k k'= M.upsert (\(Just m') -> M.insert k' 1 m') k
        ks = sort $ M.keys mp

    buildSecMap :: (Int, Int) -> Map (Int, Int) (Map (Int, Int) Int)
    buildSecMap ij = M.fromList [(moveTo ij k, M.fromList [(moveTo ij k', v) | (k', v) <- M.assocs m']) | (k, m') <- M.assocs m]
      where
        m = acc M.! (recMp M.! ij)
```

### Recursive Maps: Solving

Now that we have built the recursive maps, we just have to solve them, as for the Mundane maps, I just solve each path that go all the way through the map

```hs
solve :: Map (Int, Int) (Map (Int, Int) Int) -> Map (Int, Int) (Map (Int, Int) Int)
solve acc = biject $ M.fromList [(startP,) $ M.fromList $ bfs S.empty (S.fromList $ filter (< startP) anySide) [(startP, 0)] | startP <- anySide]
  where
    bfs _ _ [] = [] -- Have no more leads
    bfs seen ends ((e, d):tailCurr)
      | S.null ends = [] -- Found everything I needed to find
      | e `S.member` seen = bfs seen ends tailCurr
      | otherwise = [(e, d) | e `S.member` ends] ++ bfs (S.insert e seen) (S.delete e ends) nCurr
      where
        neighbsMp = acc M.! e
        neighbsK = M.keys neighbsMp
        nCurr = mergeSortedOn snd tailCurr . map (second (+d) . (id &&& (neighbsMp M.!))) $ neighbsK

    accK = M.keys acc
    maxX = maximum $ map fst accK
    maxY = maximum $ map snd accK

    anySide = lefts ++ ups ++ downs ++ rights
    lefts = filter ((== 0) . fst) accK
    rights = filter ((== maxX) . fst) accK
    ups = filter ((== 0) . snd) accK
    downs = filter ((== maxY) . snd) accK
```

### Main puzzle: Manage the puzzle

Now that we have each building block, we just have to call the correct functions at the correct time, and we end up with a pretty simple algorithm

- For each map I need to expand, I expand its dependencies, then I solve it with its newly built map

```hs
solveRec :: Input -> Int -> Char -> Map (Char, Int) (Map (Int, Int) (Map (Int, Int) Int)) -> Map (Char, Int) (Map (Int, Int) (Map (Int, Int) Int))
solveRec input depth cell acc
  | (cell, depth) `M.member` acc = acc
  | depth == 0 = M.insert (cell, 0) (solveMundanes . snd $ input M.! cell) acc
  | otherwise = M.insert (cell, depth) (solve $ buildMap depth recMp unDepthed) nacc
  where
    unDepthed :: Map Char (Map (Int, Int) (Map (Int, Int) Int))
    unDepthed = M.fromList . map (first fst) . filter ((== depth - 1) . snd . fst) $ M.assocs nacc
    recMp = fst $ input M.! cell
    nacc = foldl (\a c -> solveRec input (depth - 1) c a) acc $ filter ((`M.notMember` acc) . (,depth - 1)) $ M.elems recMp
```

### Main Call

Now, I just need to solve the grid for a specific map, and recursion level, then find any link between left and right sides:

```hs
part1 :: Input -> Output
part1 input = head $ sort [(resMp M.! l) M.! r | l <- leftKs, r <- rightKs, r `M.member` (resMp M.! l)]
  where
    ks = M.keys resMp
    right = maximum $ map fst ks
    leftKs = filter ((== 0) . fst) ks
    rightKs = filter ((== right) . fst) ks
    resMp = (M.! (c, n)) $ solveRec input n c M.empty
    c = 'T'
    n = 9 -- 1 + 8
```

## Bonus

I decided to also build mundane maps after some recursions, it was mainly for fun and debugging, I never intended to use it.

```hs
buildMundane :: Input -> Char -> Int -> [String]
buildMundane input c 0 = [[if (x,y) `S.member` mundane then '.' else '#' | x <- [0 .. s]] | y <- [0 .. s]]
  where
    s = maximum $ concatMap (\(x, y) -> [x,y]) $ S.toList mundane
    (_, mundane)= input M.! c
buildMundane input c d = concat [buildLine i | i<-[0..s]]
  where
    buildLine y = map concat $ transpose [db M.! (recc M.! (x,y)) | x<-[0..s]]
    s = maximum $ concatMap (\(x, y) -> [x,y]) $ M.keys recc
    (recc, _)= input M.! c
    db = M.fromList[(c', buildMundane input c' (d-1)) | c'<- (M.keys input)]
```
