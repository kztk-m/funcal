CMD=./run_experiment_uncal.sh 
TIMEOUT=gtimeout
DUR=300

function bench() {
    ITER=$1 
    NAME=$2

    FILEB="./res/${NAME}_bulk.txt"
    FILER="./res/${NAME}_rec.txt"

    echo "Executing ${NAME} ..."
    echo "--- ${ITER} --------------" >> $FILEB
    $TIMEOUT $DUR $CMD $NAME          >> $FILEB
    echo "Executing ${NAME} -rec ..."
    echo "--- ${ITER} --------------" >> $FILER
    $TIMEOUT $DUR $CMD $NAME -rec     >> $FILER 
}

for i in `seq 1 10`; do 
    echo "$i-th iteration"
    bench $i "pim2psm"
    bench $i "class2rdb"
    bench $i "c2o"
done 

for j in `seq 1 5`; do 
    echo "$j-th iteration"
    bench $j "s30k"
    bench $j "m200"
    bench $j "c200"
done
