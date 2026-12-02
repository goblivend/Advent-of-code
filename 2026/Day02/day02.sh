M='while read c;do N=$((N+1+(c-C+5)%6)) C=$c;done;echo $N';tr roygbv 612345|fold -w1|(tee >(sh -c "$M">&3)|sort -r|sh -c "$M")3>&1
