# figure 241 of Van Dyke's An Album of Fluid Motion, computed by ADAM's FLUME: a shock of Mach number 1.5 passing a wedge,
# on up to 1708 blocks of 6 levels. A shadowgraph records the laplacian of the density
set terminal svg size 960,330 deflate best
set output 'shadowgraph.svg'
set multiplot layout 1,3
set palette gray negative
set cbrange [-2600:2600]
unset colorbox
unset tics
set xrange [-0.4:2.2]
set yrange [-1.3:1.3]
set size ratio -1
do for [s in "1484 2756 3604"] {
   stats 'fig241' mesh step int(s) ghosts 3 null z field 'r'
   set title sprintf('t = %.2f', MESH_time)
   plot 'fig241' mesh step int(s) ghosts 3 null z field 'laplacian(r)', \
        'wedge.loop' with filledcurves closed lc 'gray30' notitle
}
unset multiplot
