---
title: 2026/Day05
---

## Parsing

Today, the input has a real meaningful representation, which is useful to keep

So I created a custom data type to represent it:

```hs
data Op = Oct | Bksp | Append (Int) | Mult (Int) | Div (Int) | Replace {src :: Int, dst :: Int} deriving (Show, Eq)
```

Now I need to pass from each string : `"[oct]"`, `"[bksp]"`... to this representation

At first I thought about using the instance `Read`, to make it clean, but it was not as clean as I wanted, so I ended up with this (which is still not great...):

```hs
readOp :: String -> Op
readOp "[oct]" = Oct
readOp "[bksp]" = Bksp
readOp ('[' : '*' : l) = Mult (read $ dropEnd1 l)
readOp ('[' : '/' : l) = Div (read $ dropEnd1 l)
readOp ('[' : l)
  | '-' `elem` l = Replace s d
  | otherwise = Append (read $ dropEnd1 l)
  where
    s = read $ takeWhile isDigit l
    d = read . takeWhile isDigit . drop 2 $ dropWhile isDigit l
readOp str = error ("Unknown str: " ++ show str)
```

Then, it's just a matter of splitting each operation:

```hs
parseInput :: String -> Input
parseInput = map readOp . splitOn " " . filter (/= '\n')
```

## Part 1

With our correct input, we have a few steps:
- evaluate an operation
- find all possible values when adding 1 operation
- list all values, for every number of operations
- clamp to have at most 3 iterations
- clean up the result to have the sum of numbers

### Evaluate Op

Pretty simple, for each Op we just apply it's meaning, making sure that for `Bksp` we never end-up with an empty value (easier for other ops)

```hs
exec :: String -> Op -> String
exec (_ : []) Bksp = "0"
exec s Bksp = dropEnd1 s
exec s Oct = showOct (read s :: Int) ""
exec s (Append a) = s ++ show a
exec s (Mult a) = show $ (read s) * a
exec s (Div a) = show $ div (read s) a
exec s (Replace sr de) = replace (show sr) (show de) s
```

### Adding 1 operation

Since we are doing 1 step of potentially many, beeing able to iterate with the result of the previous iteration is important, and the result should give all the information we need for the new iteration

Each time, we will need :
- The operations available
- The current accessible numbers

And we want to output :
- The accessible numbers after the iteration

Something to keep in mind is that if we just output all the values available after an iteration, then it would potentially re-doing some work: once we have seen 0 and where it can lead, no need to recalculate it

So we also keep track of all the numbers seen so far, in order to remove the values seen previously in the new iteration to the new result

```hs
getPossibilities :: Input -> (Set String, Set String) -> (Set String, Set String)
getPossibilities ops (seen, curr) = (S.union seen nseen, S.difference nseen seen)
  where
    nseen :: Set String
    nseen = S.fromList $ concatMap (\c -> map (exec c) ops) $ S.toAscList curr
```

### List all iterations

Now that we can do 1 iteration as we want, we can simply iterate over, and list everything (since haskell is lazy, it won't calculate everything at this stage):

```hs
getValues :: Input -> [(Set String, Set String)]
getValues ops = iterate (getPossibilities ops) $ dupe (S.singleton "0")
```

### Keep only 3 operations

Iterate, outputs each result as one item in a list, so we just need the 3rd result, but it also outputs the input, so the 4th result is the one we want:

```hs
part1 :: Input -> Output
part1 = cleanRes . take 4 . getValues
```

### Cleaning up

Now the final part, since we have the result we want, we just have to take the final one, list all the numbers inside, and sum them:

```hs
cleanRes :: [(Set String, Set String)] -> Output
cleanRes = sum . S.toAscList . S.map read . last . map fst
```

## Part 2

With what we have done for part1, there is only a few modifications to do:

First, when evaluating an operation, the value has at most 4 digit for part 2, otherwise the operation is cancelled :

And since for part1, we have at most 3 operations, that can at most add 1 digit -> we have at most 3 digits

It's just a matter of creating a wrapper, that will clamp under each operation (this way we can also cleanup the `Bksp` op)

```hs
exec :: String -> Op -> String
exec s = validate . _exec
  where
    validate ns
      | ns == "" = "0"
      | length ns > 4 = s
      | otherwise = ns
    _exec Oct = showOct (read s :: Int) ""
    _exec Bksp = dropEnd1 s
    _exec (Append a) = s ++ show a
    _exec (Mult a) = show $ (read s) * a
    _exec (Div a) = show $ div (read s) a
    _exec (Replace sr de) = replace (show sr) (show de) s
```

and for the actual results we want, we just need to take everything, until the new iterations have no new possible numbers

```hs
part2 :: Input -> Output
part2 = cleanRes . takeWhile (not . S.null . snd) . getValues
```
