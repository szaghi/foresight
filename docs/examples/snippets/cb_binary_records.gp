set terminal svg size 560,320; set output 'cb_binary_records.svg'
# two runs in one binary file (files/runs.bin), each after a header: record= their lengths, skip= the header bytes
# before each one, origin= each run's offset (the second moved 2 up); the records are one curve, as gnuplot
set key bottom right
plot 'runs.bin' binary record=41:41 skip=16:8 origin=(0,0):(0,2) format='%float%float' using 1:2 \
     with points pt 7 ps 0.6 title 'two runs, the second 2 up'
