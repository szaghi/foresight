# The color box of an image: its tick labels a h_char right of the box (graph 1.025 to 1.075), the label beyond the
# widest of them.
set title 'Color box'
set xlabel 'x'
set ylabel 'y'
set cblabel 'Score'
set cbrange [0:250]
set xrange [-0.5:3.5]; set yrange [-0.5:2.5]
$m << EOD
10 60 110 160
40 90 140 190
70 120 170 220
EOD
plot $m matrix with image notitle
