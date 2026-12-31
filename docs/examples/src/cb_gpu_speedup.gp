set terminal svg size 880,380; set output 'cb_gpu_speedup.svg'
# FUNDAL GPU (RTX 4070 sm_89: OpenACC & OpenMP target) vs CPU wall-time benchmark (v0.30.0, wait-bracketed)
$gpu << EOD
"Volume u8\n256^3 720p"        2.4158 0.6361 0.0161 0.0121
"Volume FP32\n256^3 720p"      2.5817 0.6793 0.0126 0.0085
"Vol Shadows+HG\n256^3 720p"   4.8172 1.2050 0.0427 0.0144
"Curved-Ray\n128^3 512^2"      6.7043 1.7917 0.0519 0.0194
"Opaque 500k\n720p SSAA"       0.6757 0.1951 0.0779 0.0640
"Marching Cubes\n160^3"        0.1734 0.1801 0.0302 0.0340
"Deferred+SSAO\n720p"          0.0668 0.0206 0.0078 0.0045
EOD

set title 'FUNDAL GPU vs CPU Wall Time (RTX 4070 sm\_89, wait-bracketed)'
set ylabel 'wall time [s] (log scale, lower is better)'
set logscale y
set yrange [0.003:12]
set grid ytics
set style data histograms
set style histogram clustered gap 1.5
set style fill solid 0.82 border -1
set key top right
plot $gpu using 2:xtic(1) title 'CPU 1 thread' lc rgb '#94a3b8', \
     ''   using 3         title 'CPU 4 threads' lc rgb '#475569', \
     ''   using 4         title 'RTX 4070 OpenACC (FUNDAL)' lc rgb '#2563eb', \
     ''   using 5         title 'RTX 4070 OpenMP-target (FUNDAL)' lc rgb '#16a34a'
