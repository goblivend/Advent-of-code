---
title: 2026/Day01
---

## Parsing

Today, the input is a simple list of numbers, nothing special

```hs
parseInput :: String -> [Int]
parseInput = map read . lines
```

But, after looking at the subject a bit more, step 1 and 2 care more about how many times each number appears rather than their actual ordered appearance so we can prepare a bit more:

```hs
type Input = [(Int, Int)]

type Output = Int

parseInput :: String -> Input
parseInput = sortOn fst . map (length &&& head) . group . sort . map read . lines
```

Here I decide to group together every group of numbers -> `group . sort` (group cares about the order, but I don't so I sort before hand)

Then for each group, I only care about the element and the number of times it was seen : `map (length &&& head)`

And for each step, I will need either the top 3 or the bottom 3, so I might as well sort it here.

## Part 1

Pretty simple part code, since we want the 3 numbers that appear the most:

```hs
part1 :: Input -> Output
part1 = product . map snd . take 3 . reverse
```

I just want to take the last 3 elements of my sorted list : `take 3 . reverse`

Then I make sure I only take the number and not the number of times it was seen `map snd`

And finally I perform a product on all the values.

## Part 2

Part2 is the same, except that my input is already correctly sorted

```hs
part2 :: Input -> Output
part2 = product . take 3 . map snd
```

## Bonus part in shell

For fun I decided to also make it in shell, and make it with as few chars as possible having the input as stdin

```sh
sort|uniq -c|sort|cut -sd\  -f8|(tee >(tail -3|paste -sd* ->&3)|head -3|paste -sd* -)3>&1|bc
```

and I landed on 93 characters for both solutions : single issue, the order between part1 and part2 is non deterministic
