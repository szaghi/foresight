set terminal svg size 880,380; set output 'cb_gpu_speedup.svg'
# FUNDAL GPU (RTX 4070 sm_89: OpenACC & OpenMP target) vs CPU wall-time benchmark (v0.30.0, wait-bracketed)
$gpu << EOD
"Volume u8\n256^3 720p"        2.4226 0.6346 0.0170 0.0116
"Volume FP32\n256^3 720p"      2.5878 0.6743 0.0126 0.0082
"Vol Shadows+HG\n256^3 720p"   4.8245 1.1976 0.0424 0.0142
"Curved-Ray\n128^3 512^2"      7.7277 1.8052 0.0380 0.0188
"K-buf+FP32 Vol\n128^3 720p"   1.9404 0.4460 0.0248 0.0108
"Opaque 500k\n720p SSAA"       0.6720 0.1942 0.0779 0.0647
"Marching Cubes\n160^3"        0.1735 0.1726 0.0325 0.0302
"Deferred+SSAO\n720p"          0.0683 0.0199 0.0082 0.0042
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
