# complexfun_refs.gp: the reference table of foresight_complexfun_test (src/tests/complexfun_refs.txt), gnuplot 6.0's
# complexfun.c values, %.17g, the finite ones of a grid on both half-planes. Regenerate with
#   gnuplot src/tests/complexfun_refs.gp > src/tests/complexfun_refs.txt
# (a gnuplot 6.0 with +COMPLEX_FUNCS: GPVAL_COMPILE_OPTIONS).
set print "-"
print "# gnuplot 6.0 complexfun.c values (src/tests/complexfun_refs.gp), %.17g, the finite ones of a grid"
print "# L x y k LambertW(re im) | G x y lnGamma(re im) | Z x y zeta(re im) | S x y Sign(re im) | I ar ai x y igamma(re im)"
ok(w) = (real(w) == real(w) && imag(w) == imag(w) && abs(real(w)) < 1e300 && abs(imag(w)) < 1e300)
array R[11] = [-60., -12., -4.5, -1.3, -0.37, 0., 0.25, 0.9, 2.2, 7.5, 31.]
do for [i=1:11] { do for [j=1:11] {
   x = R[i]; y = R[j]; z = x + y*{0,1}
   if (x != 0 || y != 0) {
      do for [k=-2:2] {
         w = LambertW(z, k)
         if (ok(w)) { print sprintf("L %.17g %.17g %d %.17g %.17g", x, y, k, real(w), imag(w)) }
      }
   }
   w = lnGamma(z)
   if (ok(w)) { print sprintf("G %.17g %.17g %.17g %.17g", x, y, real(w), imag(w)) }
   w = zeta(z)
   if (ok(w)) { print sprintf("Z %.17g %.17g %.17g %.17g", x, y, real(w), imag(w)) }
   w = Sign(z)
   print sprintf("S %.17g %.17g %.17g %.17g", x, y, real(w), imag(w))
}}
array A[5] = [0.5, 1.7, 4., 12., 120.]
array B[3] = [0., 0.8, -2.5]
array C[9] = [-40., -6., -1.1, -0.2, 0.3, 1.4, 5., 18., 125.]
do for [a=1:5] { do for [b=1:3] { do for [i=1:9] { do for [j=1:9] {
   x = C[i]; y = C[j]
   if (abs(y) < 50) {
      w = igamma(A[a] + B[b]*{0,1}, x + y*{0,1})
      if (ok(w)) { print sprintf("I %.17g %.17g %.17g %.17g %.17g %.17g", A[a], B[b], x, y, real(w), imag(w)) }
   }
}}}}
