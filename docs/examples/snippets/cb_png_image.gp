set terminal svg size 560,380; set output 'cb_png_image.svg'
# a picture under a plot: a PNG read as data (each pixel a cell of 0.5 x 0.5 km from the origin), a track over it
set xrange [0:60]
set yrange [0:40]
set size ratio -1
set xlabel "x [km]"
set ylabel "y [km]"
unset key
$track << EOD
4 30
12 27
20 20
31 17
40 22
52 12
EOD
plot 'terrain.png' binary filetype=png dx=0.5 dy=0.5 with rgbimage, \
     $track with linespoints lw 2 pt 7 lc "black"
