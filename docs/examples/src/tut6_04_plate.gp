# Tutorial 6.4: velocity magnitude with vorticity contours on a VTI slice
set terminal png size 800,480
set output 'tut6_04_script.png'
set palette plasma
set size ratio -1
set title 'Velocity magnitude |u| on z = 0 slice'
set xlabel 'x'
set ylabel 'y'
plot 'tut6_flow.vti' mesh field 'sqrt(u**2+v**2+w**2)' slice z 0.0 with image
