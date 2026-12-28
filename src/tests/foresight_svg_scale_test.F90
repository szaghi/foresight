!< foresight svg/pdf/script scale test: output and datablock assembly scale linearly in N (szaghi/foresight#3 bug 22, #16 2.1).
program foresight_svg_scale_test
!< foresight scale test: SVG markers/errorbars, PDF markers/dots/errorbars, and script inline datablocks scale linearly
!< in the number of points (best of three runs at N and 4*N, ratio < 10). Run from the repository root.
use, intrinsic :: iso_fortran_env, only : int64, output_unit
use foresight, only : figure_object, I4P, R8P, script_object
use foresight_buffer, only : byte_buffer

implicit none
integer(I4P),     parameter :: N           = 20000_I4P  !< Points of the small save (SVG/PDF/zsort/filledcurves).
integer(I4P),     parameter :: N_DATABLOCK = 350000_I4P !< Rows for inline datablock (ensures N >= 15 ms at -O2/-O3).
integer(I4P),     parameter :: N_BOXPLOT   = 500000_I4P !< Values for boxplot sort (ensures N >= 15 ms at -O2/-O3).
real(R8P),        parameter :: RATIO       = 10.0_R8P   !< Largest time ratio of 4*N to N.
character(len=*), parameter :: SVG_FILE = 'foresight_svg_scale_test.svg' !< Temporary SVG file.
character(len=*), parameter :: PDF_FILE = 'foresight_svg_scale_test.pdf' !< Temporary PDF file.
real(R8P)                   :: t1, t4                                 !< Best times [s].
logical                     :: test_passed(9)                         !< Per-check outcome.

call check_case(1_I4P, 'SVG markers',      save_markers_time(N, SVG_FILE, 7_I4P),    save_markers_time(4_I4P * N, SVG_FILE, 7_I4P))
call check_case(2_I4P, 'SVG errorbars',    save_bars_time(N, SVG_FILE),              save_bars_time(4_I4P * N, SVG_FILE))
call check_case(3_I4P, 'PDF markers',      save_markers_time(N, PDF_FILE, 7_I4P),    save_markers_time(4_I4P * N, PDF_FILE, 7_I4P))
call check_case(4_I4P, 'PDF round dots',   save_markers_time(N, PDF_FILE, -1_I4P),   save_markers_time(4_I4P * N, PDF_FILE, -1_I4P))
call check_case(5_I4P, 'PDF errorbars',    save_bars_time(N, PDF_FILE),              save_bars_time(4_I4P * N, PDF_FILE))
call check_case(6_I4P, 'inline datablock', datablock_time(N_DATABLOCK),              datablock_time(4_I4P * N_DATABLOCK))
call check_case(7_I4P, 'script zsort',     zsort_time(N),                            zsort_time(4_I4P * N))
call check_case(8_I4P, 'boxplot sort',     boxplot_time(N_BOXPLOT),                  boxplot_time(4_I4P * N_BOXPLOT))
call check_case(9_I4P, 'filledcurves',     filledcurves_time(N),                     filledcurves_time(4_I4P * N))

call remove_file(SVG_FILE)
call remove_file(PDF_FILE)
write(output_unit, '(A,9L2)') 'foresight_scale checks:', test_passed
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(test_passed)
if (.not. all(test_passed)) error stop 1

contains
   subroutine check_case(idx, label, a, b)
   !< Record whether `b / max(a, 1e-3)` is below `RATIO` and print the timings.
   integer(I4P),     intent(in) :: idx   !< Check index.
   character(len=*), intent(in) :: label !< Case name.
   real(R8P),        intent(in) :: a     !< Time for N [s].
   real(R8P),        intent(in) :: b     !< Time for 4*N [s].

   t1 = a
   t4 = b
   test_passed(idx) = t4 < RATIO * max(t1, 1.0e-3_R8P)
   write(output_unit, '(A,": N=",F0.3," s, 4N=",F0.3," s (ratio ",F0.2,")")') label, t1, t4, t4 / max(t1, 1.0e-3_R8P)
   endsubroutine check_case

   function save_markers_time(m, file, pt) result(t)
   !< Best of three times saving a scatter of `m` points with point type `pt` to `file` [s].
   integer(I4P),     intent(in) :: m    !< Points.
   character(len=*), intent(in) :: file !< Output file.
   integer(I4P),     intent(in) :: pt   !< Point type (`-1` for round dots).
   real(R8P)                    :: t    !< Time [s].

   t = min(once_markers(m, file, pt), once_markers(m, file, pt), once_markers(m, file, pt))
   endfunction save_markers_time

   function once_markers(m, file, pt) result(t)
   !< Single timed scatter save [s].
   integer(I4P),     intent(in) :: m        !< Points.
   character(len=*), intent(in) :: file     !< Output file.
   integer(I4P),     intent(in) :: pt       !< Point type.
   real(R8P)                    :: t        !< Time [s].
   type(figure_object)          :: fig      !< Figure.
   real(R8P), allocatable       :: x(:), y(:) !< Points.
   integer(int64)               :: c0, c1, rate !< Clock.
   integer(I4P)                 :: i        !< Counter.

   allocate(x(m), y(m))
   do i = 1_I4P, m
      x(i) = real(i, R8P) / real(m, R8P)
      y(i) = sin(37.0_R8P * x(i)) * x(i)
   enddo
   if (pt >= 0_I4P) then
      call fig%plot(x, y, with='points', pt=pt)
   else
      call fig%plot(x, y, with='points')
   endif
   call system_clock(c0, rate)
   call fig%save(file)
   call system_clock(c1)
   t = real(c1 - c0, R8P) / real(rate, R8P)
   endfunction once_markers

   function save_bars_time(m, file) result(t)
   !< Best of three times saving `m` yerrorbars to `file` [s].
   integer(I4P),     intent(in) :: m    !< Error bars.
   character(len=*), intent(in) :: file !< Output file.
   real(R8P)                    :: t    !< Time [s].

   t = min(once_bars(m, file), once_bars(m, file), once_bars(m, file))
   endfunction save_bars_time

   function once_bars(m, file) result(t)
   !< Single timed yerrorbars save [s].
   integer(I4P),     intent(in) :: m          !< Error bars.
   character(len=*), intent(in) :: file       !< Output file.
   real(R8P)                    :: t          !< Time [s].
   type(figure_object)          :: fig        !< Figure.
   real(R8P), allocatable       :: x(:), y(:), dy(:) !< Points and deltas.
   integer(int64)               :: c0, c1, rate !< Clock.
   integer(I4P)                 :: i          !< Counter.

   allocate(x(m), y(m), dy(m))
   do i = 1_I4P, m
      x(i) = real(i, R8P) / real(m, R8P)
      y(i) = sin(37.0_R8P * x(i)) * x(i)
      dy(i) = 0.05_R8P
   enddo
   call fig%plot(x, y, ylow=y - dy, yhigh=y + dy, with='yerrorbars')
   call system_clock(c0, rate)
   call fig%save(file)
   call system_clock(c1)
   t = real(c1 - c0, R8P) / real(rate, R8P)
   endfunction once_bars

   function datablock_time(m) result(t)
   !< Best of three times parsing a script datablock of `m` rows [s].
   integer(I4P), intent(in) :: m !< Rows.
   real(R8P)                :: t !< Time [s].

   t = min(once_datablock(m), once_datablock(m), once_datablock(m))
   endfunction datablock_time

   function once_datablock(m) result(t)
   !< Single timed script datablock parse [s].
   integer(I4P), intent(in)      :: m      !< Rows.
   real(R8P)                     :: t      !< Time [s].
   type(byte_buffer)             :: src    !< Script source.
   type(script_object)           :: script !< Interpreter.
   character(len=32)             :: row    !< Formatted row.
   character(len=:), allocatable :: text   !< Script text.
   character(len=:), allocatable :: iomsg  !< Error message.
   integer(I4P)                  :: iostat !< Status.
   integer(I4P)                  :: i      !< Counter.
   integer(int64)                :: c0, c1, rate !< Clock.

   call src%put_line('$data << EOD')
   do i = 1_I4P, m
      write(row, '(I0," ",I0)') i, i * 2_I4P
      call src%put_line(trim(row))
   enddo
   call src%put_line('EOD')
   text = src%to_string()
   call script%init(SVG_FILE)
   call system_clock(c0, rate)
   call script%run_text(text, iostat, iomsg)
   call system_clock(c1)
   if (iostat /= 0_I4P) error stop 'foresight_svg_scale_test: datablock failed: '//iomsg
   t = real(c1 - c0, R8P) / real(rate, R8P)
   endfunction once_datablock

   function zsort_time(m) result(t)
   !< Best of three times running script `smooth zsort` on `m` reverse-ordered rows [s].
   integer(I4P), intent(in) :: m !< Rows.
   real(R8P)                :: t !< Time [s].

   t = min(once_zsort(m), once_zsort(m), once_zsort(m))
   endfunction zsort_time

   function once_zsort(m) result(t)
   !< Single timed script `zsort` run [s].
   integer(I4P), intent(in)      :: m      !< Rows.
   real(R8P)                     :: t      !< Time [s].
   type(byte_buffer)             :: src    !< Script source.
   type(script_object)           :: script !< Interpreter.
   character(len=48)             :: row    !< Formatted row.
   character(len=:), allocatable :: text   !< Script text.
   character(len=:), allocatable :: iomsg  !< Error message.
   integer(I4P)                  :: iostat !< Status.
   integer(I4P)                  :: i      !< Counter.
   integer(int64)                :: c0, c1, rate !< Clock.

   call src%put_line('$z << EOD')
   do i = 1_I4P, m
      write(row, '(I0," ",I0," ",I0)') i, mod(i, 97_I4P), m - i + 1_I4P
      call src%put_line(trim(row))
   enddo
   call src%put_line('EOD')
   call src%put_line('plot $z using 1:2:3 smooth zsort with lines')
   text = src%to_string()
   call script%init(SVG_FILE)
   call system_clock(c0, rate)
   call script%run_text(text, iostat, iomsg)
   call system_clock(c1)
   if (iostat /= 0_I4P) error stop 'foresight_svg_scale_test: zsort failed: '//iomsg
   t = real(c1 - c0, R8P) / real(rate, R8P)
   endfunction once_zsort

   function boxplot_time(m) result(t)
   !< Best of three times plotting a boxplot of `m` reverse-sorted values [s].
   integer(I4P), intent(in) :: m !< Values.
   real(R8P)                :: t !< Time [s].

   t = min(once_boxplot(m), once_boxplot(m), once_boxplot(m))
   endfunction boxplot_time

   function once_boxplot(m) result(t)
   !< Single timed boxplot construction and save [s].
   integer(I4P), intent(in) :: m        !< Values.
   real(R8P)                :: t        !< Time [s].
   type(figure_object)      :: fig      !< Figure.
   real(R8P), allocatable   :: x(:), y(:) !< Boxplot data.
   integer(int64)           :: c0, c1, rate !< Clock.
   integer(I4P)             :: i        !< Counter.

   allocate(x(m), y(m))
   do i = 1_I4P, m
      x(i) = 1.0_R8P
      y(i) = real(m - i + 1_I4P, R8P) / real(m, R8P)
   enddo
   call system_clock(c0, rate)
   call fig%plot(x, y, with='boxplot')
   call fig%save(SVG_FILE)
   call system_clock(c1)
   t = real(c1 - c0, R8P) / real(rate, R8P)
   endfunction once_boxplot

   function filledcurves_time(m) result(t)
   !< Best of three times saving a `filledcurves above` polygon crossing its baseline `m` points long [s].
   integer(I4P), intent(in) :: m !< Points.
   real(R8P)                :: t !< Time [s].

   t = min(once_filledcurves(m), once_filledcurves(m), once_filledcurves(m))
   endfunction filledcurves_time

   function once_filledcurves(m) result(t)
   !< Single timed `filledcurves` save [s].
   integer(I4P), intent(in) :: m          !< Points.
   real(R8P)                :: t          !< Time [s].
   type(figure_object)      :: fig        !< Figure.
   real(R8P), allocatable   :: x(:), y(:) !< Curve points.
   integer(int64)           :: c0, c1, rate !< Clock.
   integer(I4P)             :: i          !< Counter.

   allocate(x(m), y(m))
   do i = 1_I4P, m
      x(i) = real(i, R8P) / real(m, R8P)
      y(i) = sin(200.0_R8P * x(i))
   enddo
   call fig%plot(x, y, with='filledcurves', base=0.0_R8P, curve='above')
   call system_clock(c0, rate)
   call fig%save(SVG_FILE)
   call system_clock(c1)
   t = real(c1 - c0, R8P) / real(rate, R8P)
   endfunction once_filledcurves

   subroutine remove_file(path)
   !< Remove `path` if it exists.
   character(len=*), intent(in) :: path !< File path.
   integer                      :: u    !< Unit.
   integer                      :: ios  !< Status.

   open(newunit=u, file=path, status='old', iostat=ios)
   if (ios == 0) close(u, status='delete')
   endsubroutine remove_file
endprogram foresight_svg_scale_test
