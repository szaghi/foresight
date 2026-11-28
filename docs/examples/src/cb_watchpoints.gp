set terminal svg size 560,320; set output 'cb_watchpoints.svg'
# when a growth curve reaches 25, 50 and 75 percent: gnuplot 6.0's watchpoints, the hits labelled
set xrange [0:12]
set yrange [0:1.05]
set key bottom right
set grid
set style watchpoint labels
f(t) = 1/(1 + exp(-1.3*(t - 5)))
plot f(x) with lines lw 1.5 watch y=0.25 watch y=0.5 watch y=0.75 title "growth"
print sprintf("half way at t = %.3f", real(WATCH_2[1]))
