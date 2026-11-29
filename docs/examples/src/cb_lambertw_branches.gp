set terminal svg size 560,400; set output 'cb_lambertw_branches.svg'
# the branches k = 0, 1, 2 of Lambert's W over the complex plane (gnuplot's complex functions), titled at their ends
set view 70, 290, 1, 1.2
set samples 30, 30
set isosamples 30, 30
set xrange [-6:6]
set yrange [-6:6]
set zrange [0:*] noextend
set xyplane at 0
set pm3d depthorder border lt black lw 0.25
unset colorbox
set title "|LambertW(x + iy, k)|"
splot for [k=0:2] abs(LambertW(x + y*{0,1}, k)) with pm3d lc k title sprintf("k = %d", k) at end
