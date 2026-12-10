---
title: 2026/Day07
---

Today, I did not manage to finish in time, it took me several more days to finish, and even then I had to fall back to some already made solvers in order to have a chance.

My earlier solutions for part1 are available in the history:

- Trying to solve each equations 1 by 1, but for part2 equations might solve each others (2 equations, 2 unknowns) [Main.hs](https://github.com/goblivend/Advent-of-code/blob/2101c20406cc4fadf188fb800600ebf1081985f5/2026/Day07/Main.hs)
- Trying with matrices to solve the equations: but for part2, we have simply too many unknowns/equations even when trimming down as much as possible, matrices still too long to invert, and we have more unknowns than equations so I had uninvertible matrices  [Main.hs](https://github.com/goblivend/Advent-of-code/blob/c12c04b50e2cd68b6f830c3869059a8c65801ed6/2026/Day07/Main.hs)

## Parsing

This day, I created a custom data type to fit all the necessary information together.

For the line parsing, I used regex, but I think I might go toward Parsec which seems like what I should be doing, or at least one package I should know in order to say that I know Haskell.

```hs
data Point = At {srcAt :: String, xy :: (Int, Int)} | Delta {srcDelta :: String, delta :: (Int, Int), destDelta :: String} | Between {srcBetween :: String, half :: String, destBetween :: String} deriving (Eq, Show)

isAt :: Point -> Bool
isAt (At _ _) = True
isAt _ = False

type Input = [Point]

parseInput :: String -> Input
parseInput = map readPoint . lines
  where
    splitPointAt :: String -> [[String]]
    splitPointAt s = s =~ "(.*) is at (.*),(.*)" :: [[String]]

    splitDelta :: String -> [[String]]
    splitDelta s = s =~ "(.*) is \\+*(.*),\\+*(.*) from (.*)" :: [[String]]

    splitBetween :: String -> [[String]]
    splitBetween s = s =~ "(.*) is between (.*) and (.*)" :: [[String]]

    readPoint :: String -> Point
    readPoint s
      | "is at" `isInfixOf` s = let [[_, k, x, y]] = splitPointAt s in (At k (read x, read y))
      | "from" `isInfixOf` s = let [[_, key, x, y, k2]] = splitDelta s in (Delta key (read x, read y) k2)
      | "between" `isInfixOf` s = let [[_, k, k2, k3]] = splitBetween s in (Between k2 k k3)
      | otherwise = error "nooo"
```

## Puzzle filtering

Since this day brings a lot of information, we need to filter out what's actually needed for each step if we don't want the solving part to take too long:

```hs
keysOf (At k _) = [k]
keysOf (Delta k _ k') = [k, k']
keysOf (Between k k' k'') = [k, k', k'']

relatedTo :: Set String -> String -> [Point] -> Set String
relatedTo seen key input = foldl (\s k -> relatedTo s k input) (S.union seen (S.fromList new)) new
  where
    new = filter (not . (`S.member` seen)) $ concatMap _related input
    _related (At _ _) = []
    _related (Delta k _ k')
      | key `elem` [k, k'] = [k, k']
      | otherwise = []
    _related (Between k k' k'')
      | key `elem` [k, k', k''] = [k, k', k'']
      | otherwise = []

opsOf :: [Point] -> String -> [Point]
opsOf input key = filter _related input
  where
    _related (At k _) = key == k
    _related (Delta k _ k') = key `elem` [k, k']
    _related (Between k k' k'') = key `elem` [k, k', k'']
```

## Using solvers

### Defining equations

in order to solve the equations, we first need to define them for the tool we are going to use : `SBV` (then by default z3 behind)

For the equations, I could not use `Int`, for some reason, this puzzle is unsolvable using them for SBV, and I had to fallback on Real (even Float did not work...)

```hs
evalEq env (At k (x, y)) = (kx .== fromIntegral x) .&& (ky .== fromIntegral y)
  where
    (kx, ky) = env M.! k
evalEq env (Delta k (x, y) k') = (kx .== fromIntegral x + kx') .&& (ky .== fromIntegral y + ky')
  where
    (kx, ky) = (env M.! k)
    (kx', ky') = (env M.! k')
evalEq env (Between k' k k'') = (kx * (literal 2) .== kx' + kx'') .&& (ky * (literal 2) .== ky' + ky'')
  where
    (kx, ky) = env M.! k
    (kx', ky') = env M.! k'
    (kx'', ky'') = env M.! k''
```

### Calling the solver

Then, it's just a matter of calling the solver with our equations, and let it do its work.

Sadly for me, the whole SBV is using lots of Monads, so I had to fall back and change my routine to include them, including `do` blocks that I prefer not to use.

Also, an other tweak I had to make was to change my variables. SBV does not by default have the ability to solve tuples, so, for each value, I had to hide it behind its `_x` and `_y` component, same goes for the data extraction.

```hs
sbvSolve input key = do
  let inpList = input

  let keys = S.toList $ relatedTo (S.singleton key) key inpList
  let eqs = nub $ concatMap (opsOf inpList) keys

  res <- sat $ do
    symvar <- mapM (\k -> fmap (,) (sReal (k ++ "_x")) <*> (sReal (k ++ "_y"))) keys
    let env = M.fromList (zip keys symvar)
    let constraints = [evalEq env eq | eq <- eqs]
    return $ sAnd constraints
  return $ (\m -> (m M.! (key ++ "_x"), m M.! (key ++ "_y"))) $ getModelDictionary $ res
```
