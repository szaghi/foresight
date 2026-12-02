!< foresight threads test: distinct figures saved on threads write what they write on one thread.
program foresight_threads_test
!< foresight threads test: distinct figures saved on threads write what they write on one thread.
!<
!< 64 figures (svg, pdf, html, tex, txt; an image, a log axis, boxes, dashes and a grid, a pm3d surface, points; TeX
!< math and a Latin-1 letter in every title) and 32 script interpreters (each its own function block called by a
!< plotted function, an assignment inside an expression, `rand` seeded by its number, `palette(z)`, `set overflow`
!< and custom dash patterns)
!< are saved once on one thread, then again on 16 threads, and the files are compared byte for byte. Built with
!< OpenMP by the `threads-nvf` and `threads-intel` modes (nvfortran -mp, ifx -qopenmp); without OpenMP it says so and
!< passes. gfortran 11 to 16.2 keep the length of a deferred-length character
!< function result in a static variable (GCC PR 113797): built by them with -fopenmp the test fails, as it should.
!< Run from the repository root.
!$ use omp_lib, only : omp_set_num_threads
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use befor64, only : b64_init
use foresight, only : figure_object, I4P, R8P, script_object

implicit none
integer, parameter         :: FIGURES = 64            !< Figures saved.
integer, parameter         :: SCRIPTS = 32            !< Interpreters run.
character(len=5), parameter :: EXTENSIONS(5) = ['.svg ', '.pdf ', '.html', '.tex ', '.txt '] !< Formats.
character(len=*), parameter :: BASE = 'foresight_threads_test' !< Output files' base name.
logical                    :: threaded                !< Built with OpenMP.
integer                    :: k                       !< Figure counter.
integer                    :: differ                  !< Files differing from the one-thread run.

threaded = .false.
!$ threaded = .true.
if (.not. threaded) then
   write(output_unit, '(A)') 'built without OpenMP: nothing to compare'
   write(output_unit, '(A)') 'All tests passed'
   stop
endif
! BeFoR64's tables, initialised once before any thread encodes an image
call b64_init
!$ call omp_set_num_threads(1)
!$omp parallel do schedule(dynamic, 1)
do k = 1, FIGURES + SCRIPTS
   if (k <= FIGURES) then
      call save_figure(k, 's')
   else
      call run_script(k - FIGURES, 's')
   endif
enddo
!$omp end parallel do
!$ call omp_set_num_threads(16)
!$omp parallel do schedule(dynamic, 1)
do k = 1, FIGURES + SCRIPTS
   if (k <= FIGURES) then
      call save_figure(k, 'p')
   else
      call run_script(k - FIGURES, 'p')
   endif
enddo
!$omp end parallel do
differ = 0
do k = 1, FIGURES
   if (.not. same_files(file_name(k, 's'), file_name(k, 'p'))) then
      differ = differ + 1
      write(error_unit, '(A)') 'differs: '//file_name(k, 'p')
   endif
enddo
do k = 1, SCRIPTS
   if (.not. same_files(script_name(k, 's'), script_name(k, 'p'))) then
      differ = differ + 1
      write(error_unit, '(A)') 'differs: '//script_name(k, 'p')
   endif
enddo
do k = 1, FIGURES
   call remove(file_name(k, 's'))
   call remove(file_name(k, 'p'))
   if (EXTENSIONS(1 + mod(k / 5, 5)) == '.tex ') then
      call remove(BASE//'_s'//two_digits(k)//'.pdf')
      call remove(BASE//'_p'//two_digits(k)//'.pdf')
   endif
enddo
do k = 1, SCRIPTS
   call remove(script_name(k, 's'))
   call remove(script_name(k, 'p'))
enddo
write(output_unit, '(A,I0,A,I0,A,I0,A)') 'threads: ', FIGURES, ' figures and ', SCRIPTS, &
                                       ' interpreters on 16 threads, ', differ, ' differing'
if (differ == 0) then
   write(output_unit, '(A)') 'All tests passed'
else
   error stop 'foresight_threads_test: FAILED'
endif
contains
   subroutine save_figure(k, run)
   !< Draw figure `k` and save it in the format of its group, in run `run` (`s` one thread, `p` many).
   integer,          intent(in) :: k   !< Figure.
   character(len=1), intent(in) :: run !< Run.
   type(figure_object)          :: f   !< Figure.
   real(R8P)                    :: x(200) !< Abscissae.
   real(R8P)                    :: z(30, 30) !< A field.
   integer                      :: i   !< Counter.
   integer                      :: j   !< Counter.

   do i = 1, 200
      x(i) = i * 0.03_R8P
   enddo
   do j = 1, 30
      do i = 1, 30
         z(i, j) = sin(0.2_R8P * i * (1.0_R8P + k * 0.01_R8P)) * cos(0.2_R8P * j)
      enddo
   enddo
   call f%init
   call f%set_title('case '//two_digits(k)//' $\frac{a}{b}$ é')
   call f%set_xlabel('x_{'//two_digits(k)//'}')
   select case (mod(k, 5))
   case (0)
      call f%image(z)
      call f%set_palette('viridis')
   case (1)
      call f%plot(x, abs(sin(k * x)) + 0.1_R8P, title='log', with='linespoints')
      call f%set_logscale('y')
   case (2)
      call f%plot(x(1:20), sin(x(1:20)), title='boxes', with='boxes')
   case (3)
      call f%plot(x, x * k, title='a')
      call f%plot(x, x**2, title='b', dt=3_I4P)
      call f%set_grid()
   case default
      if (k < 33) then
         call f%splot(x(1:30), x(1:30), z, with='pm3d')
      else
         call f%plot(x(1:40), sin(x(1:40)), with='points', title='p', pt=7_I4P)
      endif
   endselect
   call f%save(file_name(k, run))
   endsubroutine save_figure

   subroutine run_script(k, run)
   !< Run script `k` in an interpreter of its own, in run `run` (`s` one thread, `p` many): a function block called by
   !< a plotted function, an assignment inside an expression counting the samples, `rand` seeded by `k`, the palette's
   !< color of a value and an overflow mode, all written in the titles of an SVG, its lines in custom dash patterns.
   integer,          intent(in) :: k      !< Script.
   character(len=1), intent(in) :: run    !< Run.
   character(len=1), parameter   :: nl = new_line('a') !< New line.
   type(script_object)           :: s      !< Interpreter.
   integer(I4P)                  :: iostat !< Status.
   character(len=:), allocatable :: iomsg  !< Message.

   call s%init(script_name(k, run))
   ! numbers without a leading zero: 08 is an octal literal, an error (gnuplot's)
   call s%run_text('function $scaled << EOF'//nl//'  return ARGV[1] * '//number(k)//' / 10.0'//nl//'EOF'//nl// &
                   'n = 0; seed = rand('//number(k)//'); set samples 40 + '//number(k)//nl// &
                   merge('set overflow undefined', 'set overflow float    ', mod(k, 2) == 0)//nl// &
                   'set palette rgb '//two_digits(mod(k, 30) + 3)//',13,10; set cbrange [0:1]'//nl// &
                   'f(x) = (n = n + 1, $scaled(sin(x)))'//nl// &
                   'set title sprintf("k '//two_digits(k)//' rand %.12f %.12f palette %d", rand(0), rand(0), '// &
                   'palette(0.'//two_digits(k)//'))'//nl// &
                   'plot f(x) title "f" dt ('//number(k + 1)//', 4), n * 0.01 title sprintf("n %d", n) dt "-'// &
                   repeat('.', mod(k, 4) + 1)//'"', iostat, iomsg)
   if (iostat /= 0_I4P) write(error_unit, '(A)') 'script '//two_digits(k)//': '//iomsg
   endsubroutine run_script

   function number(k) result(text)
   !< `k` as written in a script, without a leading zero.
   integer, intent(in)           :: k    !< Number, 0 to 99.
   character(len=:), allocatable :: text !< Digits.

   text = trim(adjustl(two_digits(k)))
   if (text(1:1) == '0' .and. len(text) > 1) text = text(2:)
   endfunction number

   function script_name(k, run) result(name)
   !< The SVG of script `k` in run `run`.
   integer,          intent(in) :: k    !< Script.
   character(len=1), intent(in) :: run  !< Run.
   character(len=:), allocatable :: name !< File name.

   name = BASE//'_'//run//'i'//two_digits(k)//'.svg'
   endfunction script_name

   function file_name(k, run) result(name)
   !< The file of figure `k` in run `run`.
   integer,          intent(in) :: k    !< Figure.
   character(len=1), intent(in) :: run  !< Run.
   character(len=:), allocatable :: name !< File name.

   name = BASE//'_'//run//two_digits(k)//trim(EXTENSIONS(1 + mod(k / 5, 5)))
   endfunction file_name

   pure function two_digits(k) result(text)
   !< `k` in two digits.
   integer, intent(in) :: k    !< Number, 0 to 99.
   character(len=2)    :: text !< Digits.

   text = achar(48 + k / 10)//achar(48 + mod(k, 10))
   endfunction two_digits

   function same_files(a, b) result(same)
   !< Whether files `a` and `b` hold the same bytes.
   character(len=*), intent(in) :: a     !< File.
   character(len=*), intent(in) :: b     !< File.
   logical                      :: same  !< Same bytes.
   character(len=:), allocatable :: ta   !< Bytes of a.
   character(len=:), allocatable :: tb   !< Bytes of b.

   call read_bytes(a, ta)
   call read_bytes(b, tb)
   ! a LaTeX picture names its graphics file, which carries the run's letter
   call unmark(ta)
   call unmark(tb)
   same = len(ta) == len(tb) .and. len(ta) > 0
   if (same) same = ta == tb
   endfunction same_files

   subroutine unmark(text)
   !< `text` with the run's letter of every file name it holds (`BASE_s` or `BASE_p`) made `BASE_x`.
   character(len=*), intent(inout) :: text !< Text.
   integer                         :: i    !< Position.

   do i = 1, len(text) - len(BASE) - 1
      if (text(i:i + len(BASE)) == BASE//'_') then
         if (text(i + len(BASE) + 1:i + len(BASE) + 1) == 's' .or. text(i + len(BASE) + 1:i + len(BASE) + 1) == 'p') &
            text(i + len(BASE) + 1:i + len(BASE) + 1) = 'x'
      endif
   enddo
   endsubroutine unmark

   subroutine read_bytes(file, bytes)
   !< The bytes of `file`, empty if it cannot be read.
   character(len=*),              intent(in)  :: file  !< File.
   character(len=:), allocatable, intent(out) :: bytes !< Bytes.
   integer                                    :: u     !< Unit.
   integer                                    :: n     !< Size.
   integer                                    :: status !< I/O status.

   bytes = ''
   open(newunit=u, file=file, access='stream', form='unformatted', action='read', status='old', iostat=status)
   if (status /= 0) return
   inquire(unit=u, size=n)
   if (n > 0) then
      deallocate(bytes)
      allocate(character(len=n) :: bytes)
      read(u, iostat=status) bytes
   endif
   close(u)
   endsubroutine read_bytes

   subroutine remove(file)
   !< Delete `file`, if it exists.
   character(len=*), intent(in) :: file   !< File.
   integer                      :: u      !< Unit.
   integer                      :: status !< I/O status.

   open(newunit=u, file=file, status='old', iostat=status)
   if (status == 0) close(u, status='delete')
   endsubroutine remove
endprogram foresight_threads_test
