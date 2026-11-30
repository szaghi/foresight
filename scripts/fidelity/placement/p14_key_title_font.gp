# A boxed key whose title has its own font (`set key title "..." font`), the entries at the terminal's: gnuplot's title
# row is the title font's v_char, the entries keep their size (#10 step 2.1).
set key top right box title 'Small title' right font ',7'
set xrange [0:1]; set yrange [0:5]
plot 1+x title 'alpha', 2+x title 'beta', 3+x title 'gamma'
