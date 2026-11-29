!< foresight_complexfun test: gnuplot 6.0's complex special functions against gnuplot itself
!< (src/tests/complexfun_refs.txt).
program foresight_complexfun_test
!< foresight_complexfun test: gnuplot 6.0's complex special functions against gnuplot itself
!< (src/tests/complexfun_refs.txt).
!<
!< The table (src/tests/complexfun_refs.gp writes it) holds gnuplot 6.0's values, %.17g, of LambertW(z, k) for the
!< branches -2 to 2, lnGamma(z), zeta(z) and Sign(z) on an 11 x 11 grid of both half-planes (moduli 0.25 to 85), and
!< igamma(a, z) for 15 complex a and 81 z: 2032 values, the finite ones. Each must be within 1e-12 of gnuplot's,
!< relative to its modulus (1e-12 absolute below 1). gfortran reproduces them bit for bit (the same glibc complex
!< functions); nvfortran's own complex exp, log and power differ by ulps, which the iterations and the reflection
!< formulas amplify to a few 1e-14.
!<
!< igamma for real(z) < 0 sums the alternating series of A&S 6.5.29, whose terms grow to about e^|z| before they
!< cancel: each value is good to eps times sum|t_k| / |sum t_k| only, and the same digits are noise in gnuplot's own
!< value. Those points take that tolerance (64 eps times the cancellation factor, at least 1e-12), and the points
!< where it exceeds 1e-6 (|z| = 40: factors near 1e17) are counted as noise, not compared. ifx's complex arithmetic
!< differs from glibc's by ulps there.
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use penf, only : I4P, R8P
use foresight_complexfun

implicit none
real(R8P), parameter :: TOL = 1.0e-12_R8P  !< Tolerance.
real(R8P), parameter :: NOISE = 1.0e-6_R8P !< Tolerance above which a value is noise, not compared.
character(len=512)   :: line               !< A line of the table.
real(R8P)            :: v(7)               !< Its numbers.
real(R8P)            :: worst(5)           !< Worst error of each kind (L, G, Z, S, I).
integer(I4P)         :: counts(5)          !< Values checked of each kind.
integer(I4P)         :: bad                !< Values off.
integer(I4P)         :: noisy              !< igamma values not compared, noise in gnuplot's own.
real(R8P)            :: tolerance          !< Tolerance of a value.
integer(I4P)         :: u                  !< Unit.
integer(I4P)         :: ios                !< I/O status.
complex(R8P)         :: w                  !< A value.
logical              :: ok                 !< igamma defined.
logical              :: test_passed(1)     !< List of passed tests.

worst = 0.0_R8P
counts = 0_I4P
bad = 0_I4P
noisy = 0_I4P
open(newunit=u, file='src/tests/complexfun_refs.txt', action='read', status='old', iostat=ios)
if (ios /= 0_I4P) error stop 'foresight_complexfun_test: cannot open src/tests/complexfun_refs.txt'
do
   read(u, '(A)', iostat=ios) line
   if (ios /= 0_I4P) exit
   if (line(1:1) == '#') cycle
   select case (line(1:1))
   case ('L')
      read(line(2:), *) v(1:5)
      w = cf_lambertw(cmplx(v(1), v(2), R8P), nint(v(3), I4P))
      call check(1_I4P, w, cmplx(v(4), v(5), R8P), TOL)
   case ('G')
      read(line(2:), *) v(1:4)
      call check(2_I4P, cf_lngamma(cmplx(v(1), v(2), R8P)), cmplx(v(3), v(4), R8P), TOL)
   case ('Z')
      read(line(2:), *) v(1:4)
      call check(3_I4P, cf_zeta(cmplx(v(1), v(2), R8P)), cmplx(v(3), v(4), R8P), TOL)
   case ('S')
      read(line(2:), *) v(1:4)
      call check(4_I4P, cf_sign(cmplx(v(1), v(2), R8P)), cmplx(v(3), v(4), R8P), TOL)
   case ('I')
      read(line(2:), *) v(1:6)
      tolerance = TOL
      if (v(3) < 0.0_R8P .and. v(2) == 0.0_R8P .and. v(1) < 75.0_R8P) &
         tolerance = max(TOL, 64.0_R8P * epsilon(1.0_R8P) * cancellation(v(1), cmplx(v(3), v(4), R8P)))
      call cf_igamma(cmplx(v(1), v(2), R8P), cmplx(v(3), v(4), R8P), w, ok)
      if (.not. ok) then
         bad = bad + 1_I4P
         write(error_unit, '(A,A)') 'igamma undefined: ', trim(line)
      elseif (tolerance > NOISE) then
         noisy = noisy + 1_I4P
      else
         call check(5_I4P, w, cmplx(v(5), v(6), R8P), tolerance)
      endif
   endselect
enddo
close(u)
write(output_unit, '(A,5I6)') 'values checked (L G Z S I):', counts
write(output_unit, '(A,5ES10.2)') 'worst errors:              ', worst
write(output_unit, '(A,I6)') 'igamma values of noise, not compared:', noisy
test_passed(1) = bad == 0_I4P .and. all(counts > 0_I4P) .and. sum(counts) + noisy == 2032_I4P .and. noisy < 100_I4P
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(test_passed)
if (.not. all(test_passed)) error stop 1
contains
   pure function cancellation(a, z) result(c)
   !< sum|t_k| / |sum t_k| of the A&S 6.5.29 series foresight_complexfun sums for igamma(a, z), real(z) < 0.
   real(R8P),    intent(in) :: a !< Parameter.
   complex(R8P), intent(in) :: z !< Argument.
   real(R8P)                :: c !< Cancellation factor.
   complex(R8P)             :: t !< Term.
   complex(R8P)             :: s !< Sum.
   real(R8P)                :: m !< Sum of the moduli.
   integer(I4P)             :: k !< Term index.

   t = cmplx(1.0_R8P / a, 0.0_R8P, R8P)
   s = t
   m = abs(t)
   do k = 0_I4P, 999_I4P
      t = t * (-z * ((a + real(k, R8P)) / (a + real(k, R8P) + 1.0_R8P)) / real(k + 1_I4P, R8P))
      s = s + t
      m = m + abs(t)
      if (abs(t / s) < 1.0e-14_R8P) exit
   enddo
   c = m / abs(s)
   endfunction cancellation

   subroutine check(kind, got, want, tolerance)
   !< Compare `got` with `want` (relative to its modulus, absolute below 1); count and report.
   integer(I4P), intent(in) :: kind !< Kind of value.
   complex(R8P), intent(in) :: got  !< foresight's.
   complex(R8P), intent(in) :: want      !< gnuplot's.
   real(R8P),    intent(in) :: tolerance !< Tolerance.
   real(R8P)                :: e    !< Error.

   counts(kind) = counts(kind) + 1_I4P
   e = abs(got - want) / max(abs(want), 1.0_R8P)
   if (.not. (e <= tolerance)) then
      bad = bad + 1_I4P
      write(error_unit, '(A,ES12.4,A,A)') 'off by ', e, ': ', trim(line)
   endif
   if (e > worst(kind)) worst(kind) = e
   endsubroutine check
endprogram foresight_complexfun_test
