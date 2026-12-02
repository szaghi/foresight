!< foresight save benchmark: median save times of a line plot and an image, for scripts/bench_save.sh.
program save_bench
!< foresight save benchmark: median save times of a line plot and an image, for scripts/bench_save.sh.
!<
!< A line plot (3 series of 5000 points, title, labels, key, grid) and a 400x400 image, each saved 20 times to svg, html
!< and pdf; prints the median time [ms] and the file size [bytes] of each.
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight, only : figure_object, I4P, I8P, R8P

implicit none
integer(I4P), parameter     :: SAVES = 20_I4P !< Saves timed.
character(len=4), parameter :: FORMATS(3) = ['svg ', 'html', 'pdf '] !< Formats.
character(len=5), parameter :: CASES(2) = ['line ', 'image'] !< Figures.
type(figure_object)         :: fig            !< Figure.
real(R8P)                   :: x(5000)        !< Abscissae.
real(R8P)                   :: z(400, 400)    !< Field.
real(R8P)                   :: times(SAVES)   !< Times [ms].
integer(I8P)                :: t0             !< Clock.
integer(I8P)                :: t1             !< Clock.
integer(I8P)                :: rate           !< Clock rate.
integer(I4P)                :: c              !< Case.
integer(I4P)                :: f              !< Format.
integer(I4P)                :: s              !< Save.
integer(I4P)                :: i              !< Counter.
integer(I4P)                :: j              !< Counter.
integer(I4P)                :: bytes          !< File size.
character(len=:), allocatable :: file         !< Output.

x = [(20.0_R8P * (i - 1) / 4999.0_R8P, i = 1, 5000)]
do j = 1, 400
   do i = 1, 400
      z(i, j) = sin(0.03_R8P * i) * cos(0.03_R8P * j)
   enddo
enddo
write(output_unit, '(A)') 'case   format  median_ms     bytes'
do c = 1, 2
   call fig%init
   if (c == 1) then
      call fig%set_title('Damped')
      call fig%set_xlabel('t')
      call fig%set_ylabel('u')
      call fig%set_grid()
      call fig%plot(x, sin(x), title='sin')
      call fig%plot(x, cos(x), title='cos')
      call fig%plot(x, exp(-x / 5.0_R8P) * sin(3.0_R8P * x), title='damped')
   else
      call fig%image(z)
   endif
   do f = 1, 3
      file = 'save_bench_'//trim(CASES(c))//'.'//trim(FORMATS(f))
      do s = 1, SAVES
         call system_clock(t0, rate)
         call fig%save(file)
         call system_clock(t1)
         times(s) = 1000.0_R8P * real(t1 - t0, R8P) / real(rate, R8P)
      enddo
      inquire(file=file, size=bytes)
      write(output_unit, '(A6,1X,A6,F11.2,I10)') CASES(c), FORMATS(f), median(times), bytes
      call remove(file)
   enddo
enddo
contains
   function median(v) result(m)
   !< Median of `v`.
   real(R8P), intent(in) :: v(:) !< Values.
   real(R8P)             :: m    !< Median.
   real(R8P)             :: w(size(v)) !< Sorted copy.
   real(R8P)             :: t    !< Swap.
   integer(I4P)          :: a    !< Counter.
   integer(I4P)          :: b    !< Counter.

   w = v
   do a = 2, size(w)
      t = w(a)
      b = a - 1
      do while (b >= 1)
         if (w(b) <= t) exit
         w(b + 1) = w(b)
         b = b - 1
      enddo
      w(b + 1) = t
   enddo
   m = 0.5_R8P * (w((size(w) + 1) / 2) + w(size(w) / 2 + 1))
   endfunction median

   subroutine remove(file)
   !< Delete `file`.
   character(len=*), intent(in) :: file   !< File.
   integer                      :: u      !< Unit.
   integer                      :: status !< I/O status.

   open(newunit=u, file=file, status='old', iostat=status)
   if (status == 0) close(u, status='delete')
   endsubroutine remove
endprogram save_bench
