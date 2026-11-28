!< foresight_cerf test: gnuplot 6.0's libcerf functions against libcerf 2.4 itself (src/tests/cerf_refs.txt).
program foresight_cerf_test
!< foresight_cerf test: gnuplot 6.0's libcerf functions against libcerf 2.4 itself (src/tests/cerf_refs.txt).
!<
!< The table holds libcerf's values as gnuplot calls them (its libcerf.c wrappers: faddeeva of a real argument beyond 27
!< by Im w alone, FresnelC and FresnelS with gnuplot's sqrt(pi)/2 constant, VP_fwhm by its regula falsi), %.17g, on a grid
!< of both half-planes with moduli from 1e-12 to 1e4: 600 complex points for faddeeva, cerf and cdawson, 261 reals for
!< erfi, FresnelC, FresnelS and voigt(x, 0.7) (libcerf's Re w), 250 Voigt profiles, 255 widths. Each value must be within
!< 1e-13 relative (1e-300 absolute about a zero). gfortran reproduces nearly all of them bit for bit; nvfortran's own
!< exp, sin and cos differ from glibc's by an ulp, which the Fresnel integrals near 0 amplify (S(x) ~ x**3 is the
!< difference of two parts of cerf of order x): those are held to 4e-16 absolute, an ulp of their scale, 1.
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use penf, only : I4P, R8P
use foresight_cerf

implicit none
real(R8P), parameter :: TOL = 1.0e-13_R8P  !< Relative tolerance.
character(len=512)   :: line               !< A line of the table.
real(R8P)            :: v(9)               !< Its numbers.
real(R8P)            :: worst(4)           !< Worst relative error of each kind (Z, X, V, F).
integer(I4P)         :: counts(4)          !< Values checked of each kind.
integer(I4P)         :: bad                !< Values off.
integer(I4P)         :: u                  !< Unit.
integer(I4P)         :: ios                !< I/O status.
complex(R8P)         :: w                  !< A complex value.
logical              :: test_passed(1)     !< List of passed tests.

worst = 0.0_R8P
counts = 0_I4P
bad = 0_I4P
open(newunit=u, file='src/tests/cerf_refs.txt', action='read', status='old', iostat=ios)
if (ios /= 0_I4P) error stop 'foresight_cerf_test: cannot open src/tests/cerf_refs.txt'
do
   read(u, '(A)', iostat=ios) line
   if (ios /= 0_I4P) exit
   if (line(1:1) == '#') cycle
   select case (line(1:1))
   case ('Z')
      read(line(2:), *) v(1:8)
      if (v(2) == 0.0_R8P .and. abs(v(1)) > 27.0_R8P) then
         w = cmplx(0.0_R8P, cerf_im_w(v(1)), R8P)
      else
         w = cerf_w(cmplx(v(1), v(2), R8P))
      endif
      call check(1_I4P, real(w, R8P), v(3))
      call check(1_I4P, aimag(w), v(4))
      w = cerf_cerf(cmplx(v(1), v(2), R8P))
      call check(1_I4P, real(w, R8P), v(5))
      call check(1_I4P, aimag(w), v(6))
      w = cerf_cdawson(cmplx(v(1), v(2), R8P))
      call check(1_I4P, real(w, R8P), v(7))
      call check(1_I4P, aimag(w), v(8))
   case ('X')
      read(line(2:), *) v(1:5)
      call check(2_I4P, cerf_erfi(v(1)), v(2))
      w = cerf_fresnel(v(1))
      call check(2_I4P, real(w, R8P), v(3))
      call check(2_I4P, aimag(w), v(4))
      call check(2_I4P, real(cerf_w(cmplx(v(1), 0.7_R8P, R8P)), R8P), v(5))
   case ('V')
      read(line(2:), *) v(1:4)
      call check(3_I4P, cerf_voigt(v(1), v(2), v(3)), v(4))
   case ('F')
      read(line(2:), *) v(1:3)
      call check(4_I4P, cerf_vp_fwhm(v(1), v(2)), v(3))
   endselect
enddo
close(u)
write(output_unit, '(A,4I6)') 'values checked (complex, real, VP, VP_fwhm):', counts
write(output_unit, '(A,4ES10.2)') 'worst relative errors:', worst
test_passed(1) = bad == 0_I4P .and. all(counts > 0_I4P)
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(test_passed)
if (.not. all(test_passed)) error stop 1

contains
   subroutine check(kind, got, expected)
   !< One value: within TOL relative of the expected one, or within 1e-300 of a zero.
   integer(I4P), intent(in) :: kind     !< Kind of value.
   real(R8P),    intent(in) :: got      !< Value.
   real(R8P),    intent(in) :: expected !< libcerf's.
   real(R8P)                :: err      !< Error.

   counts(kind) = counts(kind) + 1_I4P
   if (abs(expected) > 1.0e-300_R8P) then
      err = abs(got - expected) / abs(expected)
   else
      err = abs(got - expected)
      if (err <= 1.0e-300_R8P) err = 0.0_R8P
   endif
   ! the real functions (erfi, the Fresnel integrals, voigt) within an ulp of their scale
   if (kind == 2_I4P .and. abs(got - expected) <= 4.0e-16_R8P) err = min(err, TOL)
   if (.not. (err <= TOL)) then
      bad = bad + 1_I4P
      write(error_unit, '(A,I2,A,ES26.17E3,A,ES26.17E3,A,A)') 'kind', kind, ': ', got, ' vs ', expected, ' at ', &
                                                                trim(line)
   endif
   if (err > worst(kind)) worst(kind) = err
   endsubroutine check
endprogram foresight_cerf_test
