# Tutorial 6.1: slice a VTI dataset from the CLI without writing Fortran
set terminal png size 720,440
set output 'tut6_01_script.png'
set palette magma
set size ratio -1
set title 'Density slice rho(x, y, 0) from tut6_flow.vti'
set xlabel 'x'
set ylabel 'y'
plot 'tut6_flow.vti' mesh field 'r' slice z 0.0 with image
