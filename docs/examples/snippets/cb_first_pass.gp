# a first pass on gnuplot's unknown terminal: the ranges of the plot, no file written
set terminal unknown
plot [0:12] 3*exp(-x/4)*sin(2*x) + 0.6
# the second pass: the y range symmetric about zero, the first one's reported
ymax = (abs(GPVAL_Y_MIN) > abs(GPVAL_Y_MAX)) ? abs(GPVAL_Y_MIN) : abs(GPVAL_Y_MAX)
set label 1 sprintf("first pass: y from %g to %g", GPVAL_Y_MIN, GPVAL_Y_MAX) at graph 0.3, 0.1
set yrange [-ymax:ymax]
set xzeroaxis
set terminal svg size 560,320; set output 'cb_first_pass.svg'
replot
