set terminal html size 560,320 caption; set output 'cb_caption_html.html'
# the caption under the plot of the html page, its Markdown rendered (a foresight extension, off by default)
set title 'Decay'
set caption 'A *damped* oscillation and its envelope, see [the reports path](/tutorial/03-papers-and-reports/08-a-figure-in-a-report).'
set xrange [0:6]
plot exp(-x/2)*cos(3*x) title 'measured', exp(-x/2) title 'envelope' dt 2
