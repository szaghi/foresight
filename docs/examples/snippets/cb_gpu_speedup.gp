set terminal svg size 740,360; set output 'cb_gpu_speedup.svg'
# FUNDAL GPU (RTX 4070 sm_89: OpenACC & OpenMP target) vs CPU wall-time benchmark (Gate G2, wait-bracketed)
$gpu << EOD
"Volume 256^3\n(1280x720)"   2.2800 0.2197 0.0243 0.0219
"Marching Cubes\n(160^3)"    0.1675 0.1768 0.0310 0.0300
"Deferred+SSAO+PCF\n(1280x720)" 0.0666 0.0114 0.0276 0.0144
EOD

set title 'FUNDAL GPU vs CPU Wall Time (RTX 4070 sm\_89, wait-bracketed)'
set ylabel 'wall time [s] (log scale, lower is better)'
set logscale y
set yrange [0.005:5]
set grid ytics
set style data histograms
set style histogram clustered gap 1.5
set style fill solid 0.82 border -1
set key top right
plot $gpu using 2:xtic(1) title 'CPU 1 thread' lc rgb '#94a3b8', \
     ''   using 3         title 'CPU 16 threads' lc rgb '#475569', \
     ''   using 4         title 'RTX 4070 OpenACC (FUNDAL)' lc rgb '#2563eb', \
     ''   using 5         title 'RTX 4070 OpenMP-target (FUNDAL)' lc rgb '#16a34a'
