# Tutorial 6.2: derived vortex criterion + 3D line-of-sight schlieren in a script
set terminal png size 920,420
set output 'tut6_02_script.png'
set multiplot layout 1,2 title 'Derived Fields via foresight Script'
set size ratio -1
set palette vik
set cbrange [-1.5:1.5]
set title 'Q-criterion(u, v, w) at z = 0'
plot 'tut6_flow.vti' mesh field 'q_criterion(u,v,w)' slice z 0.0 with image
set palette gray
set cbrange [0:1]
unset colorbox
set title '3D LOS |grad(rho)| schlieren (along z)'
plot 'tut6_flow.vti' mesh field 'grad(r)' los z optical schlieren gain 5.0 with image
unset multiplot
