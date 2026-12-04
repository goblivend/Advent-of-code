readarray -t main < <(cat)

function algo() {
  readarray curr < <(cat | fold -w1| sed 's/?/roygbv/')
  i=1
  L="${#curr[@]}"
  while true; do
    NB_L=$(for j in `seq 0 $((i-1))`; do
           for c in r o y g b v; do
             lines="`for n in $(seq $j $i $L); do echo ${curr[n]}; done`"
             N_MATCH=`echo "$lines" | grep $c|wc -l`
             N_SHOULD=`echo "$lines" | wc -l`
             [ $N_MATCH -eq $N_SHOULD ] && echo ok && break
           done | grep  -q ok || break && echo ok
         done | grep -c ok)
    [ $i -eq $NB_L ] && echo $i && break
    #echo failed on i=$i >&2
    i=$((i+1))
  done
}

p1=0

for elt in `seq 0 "$((${#main[@]} - 1))"`; do
  p1=$((`echo "${main[$elt]}" | algo` + p1))
done
echo $p1

echo "${main[@]}" | sed "s/ //g" | algo
