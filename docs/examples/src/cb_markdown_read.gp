set terminal svg size 560,320; set output 'cb_markdown_read.svg'
# a table of a Markdown page plotted as data: its header row names the columns
set logscale xy; set grid
set xlabel 'cells'; set ylabel 'error'; set key top right
plot 'runs.md' using 'cells':'error' with linespoints pt 7 title 'error', \
     'runs.md' using 'cells':'error':(strcol('case')) with labels offset 0,1 notitle
