!< foresight svg scale test: an SVG of n markers written in time linear in n (szaghi/foresight#3 bug 22).
program foresight_svg_scale_test
!< foresight svg scale test: an SVG of n markers written in time linear in n (szaghi/foresight#3 bug 22).
!<
!< A scatter of N and 4 N point-type markers saved as SVG, each the best of two saves: the second takes less than
!< RATIO times the first (linear: about 4; the markers' path regrown at every point, as nvfortran 26.9 did when
!< `move_alloc` left a deferred-length buffer at its old length: about 16). Run from the repository root.
use, intrinsic :: iso_fortran_env, only : int64, output_unit
use foresight, only : figure_object, I4P, R8P

implicit none
integer(I4P),     parameter :: N = 20000_I4P                    !< Markers of the small save.
real(R8P),        parameter :: RATIO = 10.0_R8P                 !< Largest time ratio of the 4 N save to the N one.
character(len=*), parameter :: FILE = 'foresight_svg_scale_test.svg' !< Output file.
real(R8P)                   :: t1, t4                           !< Best times [s].
logical                     :: test_passed(1)                   !< Per-check outcome.
integer                     :: u, ios                           !< Unit, status.

t1 = min(save_time(N), save_time(N))
t4 = min(save_time(4_I4P * N), save_time(4_I4P * N))
test_passed(1) = t4 < RATIO * max(t1, 1.0e-3_R8P)
write(output_unit, '(A,F0.3,A,F0.3,A,F0.2,A)') 'save of N markers ', t1, ' s, of 4 N ', t4, ' s (ratio ', &
                                               t4 / max(t1, 1.0e-3_R8P), ')'
open(newunit=u, file=FILE, status='old', iostat=ios)
if (ios == 0) close(u, status='delete')
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(test_passed)
if (.not. all(test_passed)) error stop 1

contains
   function save_time(m) result(t)
   !< The time of saving a scatter of `m` point-type markers as SVG [s].
   integer(I4P), intent(in) :: m      !< Markers.
   real(R8P)                :: t      !< Time [s].
   type(figure_object)      :: fig    !< Figure.
   real(R8P), allocatable   :: x(:), y(:) !< Points.
   integer(int64)           :: c0, c1, rate !< Clock.
   integer(I4P)             :: i      !< Counter.

   allocate(x(m), y(m))
   do i = 1_I4P, m
      x(i) = real(i, R8P) / real(m, R8P)
      y(i) = sin(37.0_R8P * x(i)) * x(i)
   enddo
   call fig%plot(x, y, with='points', pt=7_I4P)
   call system_clock(c0, rate)
   call fig%save(FILE)
   call system_clock(c1)
   t = real(c1 - c0, R8P) / real(rate, R8P)
   endfunction save_time
endprogram foresight_svg_scale_test
