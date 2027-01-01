# Tutorial 9.5: compute Welch PSD from a time-series file and plot the spectrum
temporal psd 'tut9_signal.dat' col 2 fs 100 nperseg 128 window hann output 'tut9_psd.csv'
set terminal png size 740,420
set output 'tut9_05_script.png'
set datafile separator ','
set logscale y
set grid
set title 'Welch PSD via temporal psd Script Directive'
set xlabel 'Frequency [Hz]'
set ylabel 'PSD'
plot 'tut9_psd.csv' using 1:2 with lines lw 2 title 'S_{xx}(f)'
