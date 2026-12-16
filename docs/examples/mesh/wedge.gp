# the steady flow past a 10 degree wedge at Mach 1.96, computed by ADAM's FLUME on 256 blocks and 6 ranks
f = 'wedge-000006553-proc000000.h5'                  # any rank's file of the checkpoint
gamma = 1.4
p = '(gamma-1)*(rE - 0.5*(ru**2 + rv**2)/r)'         # the pressure, from what the solver stores

set terminal svg size 720,640
set output 'wedge.svg'
set multiplot layout 2,1
set xrange [0:1]
set yrange [0:0.5]
set size ratio -1
set palette viridis
set cblabel 'pressure'
set cbtics 0.2
set ylabel 'y'
plot f mesh ghosts 3 null z field p, \
     '' mesh field 'r' contour (1.5, 1.7, 1.9) lc 'white', \
     'wedge.loop' with filledcurves closed lc 'gray40' notitle
set size noratio
unset colorbox
set yrange [0.9:1.9]
set xlabel 'x'
set ylabel 'pressure at y = 0.25'
set key bottom right
plot f mesh ghosts 3 null z field p line (0,0.25) to (1,0.25) title 'foresight' lw 2, \
     1.6963 title 'behind the shock, theory' dt 2 lc 'gray40'
unset multiplot
