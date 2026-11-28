set terminal svg size 600,400; set output 'cb_test_palette.svg'
# a palette's red, green, blue and gray profiles over its color box: gnuplot's test palette
set palette cubehelix start 0.5 cycles -1.5 saturation 1
test palette
