set terminal svg size 880,380; set output 'cb_gpu_speedup.svg'
# FUNDAL GPU (RTX 4070 sm_89: OpenACC & OpenMP target) vs CPU wall-time benchmark (v0.29.0, wait-bracketed)
$gpu << EOD
"Volume u8\n256^3 720p"        2.4659 0.6513 0.0253 0.0180
"Volume FP32\n256^3 720p"      2.5993 0.6920 0.0132 0.0084
"Vol Shadows+HG\n256^3 720p"   4.8670 1.2130 0.0175 0.0132
"Curved-Ray\n128^3 512^2"      6.8143 1.8148 0.0453 0.0187
"Marching Cubes\n160^3"        0.1733 0.1769 0.0305 0.0289
"Deferred+SSAO\n720p"          0.0674 0.0226 0.0258 0.0134
EOD

set title 'FUNDAL GPU vs CPU Wall Time (RTX 4070 sm\_89, wait-bracketed)'
set ylabel 'wall time [s] (log scale, lower is better)'
set logscale y
set yrange [0.005:12]
set grid ytics
set style data histograms
set style histogram clustered gap 1.5
set style fill solid 0.82 border -1
set key top right
plot $gpu using 2:xtic(1) title 'CPU 1 thread' lc rgb '#94a3b8', \
     ''   using 3         title 'CPU 4 threads' lc rgb '#475569', \
     ''   using 4         title 'RTX 4070 OpenACC (FUNDAL)' lc rgb '#2563eb', \
     ''   using 5         title 'RTX 4070 OpenMP-target (FUNDAL)' lc rgb '#16a34a'
