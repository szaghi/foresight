set terminal svg size 560,400; set output 'cb_view3d_molecule.svg'
# a ball-and-stick benzene ring: atoms as circles, bonds as vectors without heads, drawn far to near by hidden3d
c(k) = 1.4 * cos(k * pi / 3); s(k) = 1.4 * sin(k * pi / 3)
set print $ring
do for [k=0:5] { print c(k), s(k) }
unset print
set hidden3d
set view 55, 25, 1.8
set view equal xyz
unset border; unset tics; unset key
set style fill solid 1 border lc 'black'
splot $ring using 1:2:(0):(c($0+1)-$1):(s($0+1)-$2):(0) with vectors nohead lw 3 lc 'black', \
      $ring using 1:2:(0):(0.77*$1):(0.77*$2):(0) with vectors nohead lw 3 lc 'black', \
      $ring using (1.77*$1):(1.77*$2):(0):(0.25) with circles fc 'white', \
      $ring using 1:2:(0):(0.4) with circles fc 'gray50'
