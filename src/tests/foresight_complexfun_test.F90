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
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use penf, only : I4P, R8P
use foresight_complexfun

implicit none
real(R8P), parameter :: TOL = 1.0e-12_R8P  !< Tolerance.
character(len=512)   :: line               !< A line of the table.
real(R8P)            :: v(7)               !< Its numbers.
real(R8P)            :: worst(5)           !< Worst error of each kind (L, G, Z, S, I).
integer(I4P)         :: counts(5)          !< Values checked of each kind.
integer(I4P)         :: bad                !< Values off.
integer(I4P)         :: u                  !< Unit.
integer(I4P)         :: ios                !< I/O status.
complex(R8P)         :: w                  !< A value.
logical              :: ok                 !< igamma defined.
logical              :: test_passed(1)     !< List of passed tests.

worst = 0.0_R8P
counts = 0_I4P
bad = 0_I4P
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
      call check(1_I4P, w, cmplx(v(4), v(5), R8P))
   case ('G')
      read(line(2:), *) v(1:4)
      call check(2_I4P, cf_lngamma(cmplx(v(1), v(2), R8P)), cmplx(v(3), v(4), R8P))
   case ('Z')
      read(line(2:), *) v(1:4)
      call check(3_I4P, cf_zeta(cmplx(v(1), v(2), R8P)), cmplx(v(3), v(4), R8P))
   case ('S')
      read(line(2:), *) v(1:4)
      call check(4_I4P, cf_sign(cmplx(v(1), v(2), R8P)), cmplx(v(3), v(4), R8P))
   case ('I')
      read(line(2:), *) v(1:6)
      call cf_igamma(cmplx(v(1), v(2), R8P), cmplx(v(3), v(4), R8P), w, ok)
      if (.not. ok) then
         bad = bad + 1_I4P
         write(error_unit, '(A,A)') 'igamma undefined: ', trim(line)
      else
         call check(5_I4P, w, cmplx(v(5), v(6), R8P))
      endif
   endselect
enddo
close(u)
write(output_unit, '(A,5I6)') 'values checked (L G Z S I):', counts
write(output_unit, '(A,5ES10.2)') 'worst errors:              ', worst
test_passed(1) = bad == 0_I4P .and. all(counts > 0_I4P) .and. sum(counts) == 2032_I4P
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(test_passed)
if (.not. all(test_passed)) error stop 1
contains
   subroutine check(kind, got, want)
   !< Compare `got` with `want` (relative to its modulus, absolute below 1); count and report.
   integer(I4P), intent(in) :: kind !< Kind of value.
   complex(R8P), intent(in) :: got  !< foresight's.
   complex(R8P), intent(in) :: want !< gnuplot's.
   real(R8P)                :: e    !< Error.

   counts(kind) = counts(kind) + 1_I4P
   e = abs(got - want) / max(abs(want), 1.0_R8P)
   if (.not. (e <= TOL)) then
      bad = bad + 1_I4P
      write(error_unit, '(A,ES12.4,A,A)') 'off by ', e, ': ', trim(line)
   endif
   if (e > worst(kind)) worst(kind) = e
   endsubroutine check
endprogram foresight_complexfun_test
