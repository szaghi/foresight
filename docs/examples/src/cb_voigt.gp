set terminal svg size 560,320; set output 'cb_voigt.svg'
# Voigt profiles VP(x, sigma, gamma) of libcerf, their full widths at half maximum by VP_fwhm
set xrange [-5:5]
set yrange [0:0.3]
set ytics format "%.2f"
set style arrow 1 heads size screen 0.008,90 lw 1
do for [k=1:3] {
   s = word("1.53 1.0 0.0", k) + 0; g = word("0.0 1.0 1.8", k) + 0
   w = VP_fwhm(s, g)
   set arrow k from -w/2, VP(w/2, s, g) to w/2, VP(w/2, s, g) as 1 lc k
}
set label 1 "FWHM" at 0, 0.07 center
plot VP(x, 1.53, 0.0) title "σ=1.53 γ=0", VP(x, 1.0, 1.0) title "σ=1 γ=1", VP(x, 0.0, 1.8) title "σ=0 γ=1.8"
