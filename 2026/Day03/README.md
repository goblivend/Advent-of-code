---
title: 2026/Day03
---

## Parsing

Today, we start having to interpret a bit the input, but it a soft start, a simple grid where we have (or not) a tree.

So we can easily represent it as a Boolean matrix

```hs
parseInput :: String -> Input
parseInput = Mat.fromLists . map (map (== '#')) . lines
```

## Part 1

In order to verify how many squares of trees, we have, I decided to find every square with top left corner at `X`,`Y` and size `S`

I created a data type square for ease of use :

```hs
data Square = Square {x :: Int, y :: Int, s :: Int}
```

```hs
tlCorners = [Square x y s | x <- [1 .. w - 1], y <- [1 .. h - 1], s <- [1 .. min (w - x) (h - y)]]
```

Now that I have all possible squares, I just need to verify which ones have trees on all four corners :

```hs
isTreeSquare :: Matrix Bool -> Square -> Bool
isTreeSquare forest (Square x y s) = all (forest !) [(x, y), (x + s, y), (x, y + s), (x + s, y + s)]
```

And I decided to make it more generic instead of manually marking each corners :

```hs
isTreeSquare :: Matrix Bool -> Square -> Bool
isTreeSquare forest (Square x y s) = all (forest !) [(x + i * s, y + j * s) | i <- [0 .. 1], j <- [0 .. 1]]
```

This way I can have every grid of rectangles with increments `S`, but since `S` the grid I am interested has only one cell in each direction (square), then I keep `1` as limit.


With everything that we have, we can easily now find the solution by plugging every part together :

```hs
isTreeSquare :: Matrix Bool -> Square -> Bool
isTreeSquare forest (Square x y s) = all (forest !) [(x + i * s, y + j * s) | i <- [0 .. 1], j <- [0 .. 1]]

part1 :: Input -> Output
part1 forest = length $ filter (isTreeSquare forest) [Square x y s | x <- [1 .. w - 1], y <- [1 .. h - 1], s <- [1 .. min (w - x) (h - y)]]
  where
    w = Mat.nrows forest
    h = Mat.ncols forest
```

## Part 2

Now, part 2, we can also have rotations of squares so I just need to find every rotation of every square that I have

Since I already have the top left corner, I decided to stick with the most left corner, then top, and I will then have the rotation indicated as the number of cells the next corner needs in Y, here for example square with dimensions 3 -1:

```
...#. <- indicatory corner : +3 in X, and -1 in Y
#.... <- base corner
.....
....#
.#...
```

Now that we have a new parameter, we need to update the data type,

```hs
data Square = Square {x :: Int, y :: Int, s :: Int, s' :: Int}
```

With some math to find the bounds for the `s'` (rotation), we land with this formula:

```hs
rotate :: Input -> Square -> [Square]
rotate forest (Square x y s 0) = [Square x y s s' | s' <- [max (-y + 1) (x + s - w) .. 0]]
  where
    w = Mat.nrows forest
```

Now, we also need to build a new checker to calculate all corners for the new squares, but this time making it generic seems too convoluted for nothing :

```hs
isTreeSquare :: Matrix Bool -> Square -> Bool
isTreeSquare forest (Square x y s s') = all (forest !) [(y, x), (y + s', x + s), (y + s, x - s'), (y + s' + s, x + s - s')]
-- with generic
isTreeSquare forest (Square x y s s') = all (forest !) [(y + i * s' + j * s, x + i * s - j * s') | i <- [0 .. 1], j <- [0 .. 1]]
```

Now that we have all the items necessary, we just need to group everything together, and adapt some of part1 to avoid code duplication:

```hs
isTreeSquare :: Matrix Bool -> Square -> Bool
isTreeSquare forest (Square x y s s') = all (forest !) [(y, x), (y + s', x + s), (y + s, x - s'), (y + s' + s, x + s - s')]

part1 :: Input -> Output
part1 forest = length $ filter (isTreeSquare forest) [Square x y s 0 | x <- [1 .. w - 1], y <- [1 .. h - 1], s <- [1 .. min (w - x) (h - y)]]
  where
    w = Mat.nrows forest
    h = Mat.ncols forest

rotate :: Input -> Square -> [Square]
rotate forest (Square x y s 0) = [Square x y s s' | s' <- [max (-y + 1) (x + s - w) .. 0]]
  where
    w = Mat.nrows forest

part2 :: Input -> Output
part2 forest = length $ filter (isTreeSquare forest) [Square x y s s' | x <- [1 .. w - 1], y <- [1 .. h - 1], s <- [1 .. min (w - x) (h - y)], s' <- [max (-y + 1) (x + s - w) .. 0]]
  where
    w = Mat.nrows forest
    h = Mat.ncols forest
```

## Bonus: shell

Today, the puzzle was too complex for a oneliner solution, so instead I decided to have fun with the file system as variable store :

This was a terrible idea for performance (12mins for part2) but it was a bit of fun

### Parsing

I will have a temporary folder, in which I will create files/folders to store variables :
- Files with content for simple variables (not much use)
- Folders for lists
- Empty files are used as booleans (here or not)

```sh
WORKDIR=`mktemp -d`
y=1
mkdir $WORKDIR/forest
cat | while read line; do
  mkdir $WORKDIR/forest/$y
  x=1
  echo $line | fold -w1 | while read c; do
    [ $c == \# ] && touch $WORKDIR/forest/$y/$x
    x=$((x+1))
  done

  echo $((y++)) > $WORKDIR/W
done

W=`cat $WORKDIR/W`

rm -r $WORKDIR
```

Now that I have my forest in my file system, I can implement the logic of the algorithm, let's go with part1

### Part1

Instead of building a list of possible squares, and then verifying them, I can do it directly:

If I have a starter square (top left corner, as in haskell), then find the square

So I just loop through all lines, and all trees in these lines, and then I try to find every square size this corner can belong to:

```sh

for y in `ls $WORKDIR/forest/`; do
  for x in `ls $WORKDIR/forest/$y/`; do
    for s in `seq 1 "$(echo -e $((W-y))\\\\n$((W-x))|sort|head -1)"`; do
        [ -f "$WORKDIR/forest/$y/$((x+s))" ] && [ -f "$WORKDIR/forest/$((y+s))/$x" ] && [ -f "$WORKDIR/forest/$((y+s))/$((x+s))" ] && echo "x=$x, y=$y, s=$s" >> "$WORKDIR/squares"
    done
  done
done
echo `cat $WORKDIR/squares | wc -l`
```

The main issue I had was with the use of `min`, and `max`, since there is no equivalent in shell I had to do something else :

Print the number on separate lines, then sort, and take the first line...

```sh
echo -e $N1\\\\n$N2|sort|head -1
```

As per the content of squares, I don't think the performances, are too much impacted by the content of the square file, so I left it.
In a way it's good to debug

### Part2

Now, for the second part's logic, I can simply re-do the haskell logic, add every square to the `squares` file, and filter which ones are for part1, and which for part2:

```sh
for y in `ls $WORKDIR/forest/`; do
  for x in `ls $WORKDIR/forest/$y/`; do
    for s in `seq 1 "$(echo -e $((W-y))\\\\n$((W-x))|sort|head -1)"`; do
      for s2 in `seq "$(echo -e $((1-y))\\\\n$((x+s-W))|sort|tail -1)" 0`; do
        [ -f "$WORKDIR/forest/$((y+s2))/$((x+s))" ] && [ -f "$WORKDIR/forest/$((y+s))/$((x-s2))" ] && [ -f "$WORKDIR/forest/$((y+s+s2))/$((x+s-s2))" ] && echo "x=$x, y=$y, s=$s, s2=$s2" >> "$WORKDIR/squares"
      done
    done
  done
done

echo `cat $WORKDIR/squares |grep 's2=0'| wc -l`
echo `cat $WORKDIR/squares | wc -l`
```
