# Tutorial 6.3: optical flow modes (knife, darkfield, rainbow, log1p shadowgraph)
set terminal png size 960,640
set output 'tut6_03_script.png'
set multiplot layout 2,2 title 'Optical Diagnostics via foresight CLI'
set size ratio -1
unset colorbox

set palette gray
set cbrange [0:1]
set title 'Oblique knife schlieren (45 deg)'
plot 'tut6_flow.vti' mesh field 'r' slice z 0.0 optical schlieren knife 45 cutoff 0.5 gain 2.0 with image

set title 'Toepler darkfield schlieren'
plot 'tut6_flow.vti' mesh field 'r' slice z 0.0 optical schlieren darkfield cutoff 0.08 gain 2.2 with image

set title 'Rainbow HSV schlieren'
plot 'tut6_flow.vti' mesh field 'r' slice z 0.0 optical schlieren rainbow gain 3.5 with rgbimage

set title 'Shadowgraph (tone = log1p, blur = 0.6)'
plot 'tut6_flow.vti' mesh field 'laplacian(r)' slice z 0.0 optical shadowgraph tone log1p gain 6.0 blur 0.6 with image
unset multiplot
