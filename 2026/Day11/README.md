---
title: 2026/Day11
---

## Parsing

Today, we need to parse some assembly code, which is easy to do, just a bit verbose, perhaps here Parsec would have been good (or regex...)

```hs
data Instruction = Add (Int) | Subtract (Int) deriving (Eq, Show, Ord)

data Cond = Lower (Int) | Higher (Int) deriving (Eq, Show, Ord)

type Input = [(Instruction, Maybe Cond)]

type Output = Int

parseInput :: String -> Input
parseInput = map (parseLine . splitOn " = ") . lines
  where
    parseCond "" = Nothing
    parseCond ('<' : _ : v) = Just (Lower (read v))
    parseCond ('>' : _ : v) = Just (Higher (read v))

    parseInstruct instruct
      | "acc + " `isPrefixOf` instruct = (Add $ read (drop 6 instruct))
      | " - acc" `isSuffixOf` instruct = (Subtract $ read minus)
      | otherwise = error instruct
      where
        (minus : _) = splitOn " - acc" instruct

    parseLine :: [String] -> (Instruction, Maybe Cond)
    parseLine (_ : expr : _)
      | length cond > 0 = (parseInstruct instr, parseCond (head cond))
      | otherwise = (parseInstruct instr, Nothing)
      where
        (instr : cond) = splitOn " if acc " expr
```

## Part 1

With this input, part1 might be one of the easiest days this year:

```hs
execInstr (Add n) acc = acc + n
execInstr (Subtract n) acc = n - acc

execCond Nothing _ = True
execCond (Just (Higher n)) acc = acc > n
execCond (Just (Lower n)) acc = acc < n

mapInstr acc (f, cond)
  | execCond cond acc = execInstr f acc
  | otherwise = acc

part1 :: Input -> Output
part1 = foldl mapInstr 2026
```


## Part 2

Now part 2, we get into some fun stuff, since the result is the order 10^14, there is no way a brute force approach is going to work

The easiest way is going backward, and use bounds as much as possible, and this year I've learnt a new way to use list comprehension that will come in handy here :

Since we need to go back, we need to undo operations, so we have this 10s math to do it

```hs
unExecInstr (Add n) acc = acc - n
unExecInstr (Subtract n) acc = n - acc
```

And now the main logic, we need to filter from a range, depending on the condition, which inputs could have given a number in this range.

Since you can have a number that would have passed through the operation, and get the same result with a number that did not go through, if you were to list all the cases, it would be endless to write

So, using list comprehension to filter each element, and add them to the list is the most elegant solution I found

```hs
solutionsOf :: (Instruction, Maybe Cond) -> [Int] -> [[Int]]
solutionsOf (e, Nothing) [mini, maxi] = [sort [unExecInstr e mini, unExecInstr e maxi]]
solutionsOf (e, Just (Higher n)) [mini, maxi] =
  [[mini, maxi] | maxi <= n]
    ++ [sort [umini, umaxi] | n < umini]
    ++ [sort [n + 1, umaxi] | umini < n && n < umaxi]
    ++ [sort [mini, n] | mini <= n && n <= maxi]
  where
    [umini, umaxi] = sort [unExecInstr e mini, unExecInstr e maxi]
solutionsOf (e, Just (Lower n)) [mini, maxi] =
  [[mini, maxi] | min mini maxi >= n]
    ++ [sort [umini, umaxi] | umaxi < n]
    ++ [sort [umini, n - 1] | umini <= n && n <= umaxi]
    ++ [sort [n, maxi] | mini <= n && n <= maxi]
  where
    [umini, umaxi] = sort [unExecInstr e mini, unExecInstr e maxi]
```

Some cleanup necessary to merge some bounds, and keep the benefits of the bounds, to avoid having many thousands of single number bounds that could all be in the same operation

```hs
mergeBounds [] = []
mergeBounds [e] = [e]
mergeBounds ([mini, maxi] : [mini', maxi'] : l)
  | maxi < mini' - 1 = [mini, maxi] : mergeBounds ([mini', maxi'] : l)
  | otherwise = mergeBounds ([mini, max maxi maxi'] : l)
```

And a simple call to each necessary operation to finish the day

```hs
part2 :: Input -> Output
part2 = sum . map (\[i, j] -> j - i + 1) . foldl (\vs op -> mergeBounds . sort $ concatMap (solutionsOf op) vs) [[2026, 2026]] . reverse
```
