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



rm -r $WORKDIR
