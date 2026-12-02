!< foresight save test: what `save(file, iostat=, iomsg=)` returns when a file cannot be written.
program foresight_save_test
!< foresight save test: what `save(file, iostat=, iomsg=)` returns when a file cannot be written.
!<
!< A missing directory on every device, an unsupported extension, the script's error, a short file (a full disk, whose
!< lost writes gfortran does not report) leaving the published one as it was. Run from the repository root.
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use foresight, only : figure_object, I4P, I8P, R8P, script_object
use foresight_sys, only : publish_file

implicit none
character(len=*), parameter   :: base = 'foresight_save_test' !< Output files' base name.
character(len=4), parameter   :: extension(6) = ['svg ', 'html', 'pdf ', 'tex ', 'txt ', 'htm '] !< Formats.
type(figure_object)           :: fig                          !< Library figure.
type(script_object)           :: interpreter                  !< Interpreter.
character(len=:), allocatable :: iomsg                        !< Error message.
character(len=256)            :: message                      !< Error message of publish_file.
integer(I4P)                  :: iostat                       !< Status.
integer(I4P)                  :: unit                         !< File unit.
real(R8P)                     :: x(5)                         !< Abscissae.
integer(I4P)                  :: i                            !< Counter.
logical                       :: there                        !< A file exists.
logical                       :: test_passed(9)               !< Per-check outcome.

test_passed = .false.
x = [(real(i, R8P), i = 1, 5)]
call fig%init
call fig%plot(x, x, title='y = x')

! 1: every format into a directory that does not exist: a status and a message naming the file
test_passed(1) = .true.
do i = 1, size(extension)
   call fig%save(base//'_nodir/a.'//trim(extension(i)), iostat=iostat, iomsg=iomsg)
   if (iostat == 0_I4P .or. index(iomsg, base//'_nodir/a') == 0) test_passed(1) = .false.
enddo

! 2: the figure is still good: saved afterwards, the status 0, the message empty
call fig%save(base//'.svg', iostat=iostat, iomsg=iomsg)
inquire(file=base//'.svg', exist=there)
test_passed(2) = iostat == 0_I4P .and. len(iomsg) == 0 .and. there
inquire(file=base//'.svg.tmp', exist=there)
test_passed(2) = test_passed(2) .and. .not. there

! 3: every format written with a status 0
test_passed(3) = .true.
do i = 1, size(extension)
   call fig%save(base//'.'//trim(extension(i)), iostat=iostat)
   inquire(file=base//'.'//trim(extension(i)), exist=there)
   if (iostat /= 0_I4P .or. .not. there) test_passed(3) = .false.
enddo

! 4: an unsupported extension
call fig%save(base//'.bmp', iostat=iostat, iomsg=iomsg)
test_passed(4) = iostat /= 0_I4P .and. index(iomsg, 'unsupported output format') > 0

! 5: a script's output into a missing directory: the interpreter's error, the program goes on
call interpreter%init('x.html')
call interpreter%run_text("set terminal svg; set output '"//base//"_nodir/b.svg'"//new_line('a')//"plot x", iostat, iomsg)
test_passed(5) = iostat /= 0_I4P .and. index(iomsg, base//'_nodir/b.svg') > 0

! 6: a short file (bytes lost unreported): an error, the published file as it was, the temporary one deleted
call write_file(base//'.txt', 'good')
open(newunit=unit, file=base//'.txt.tmp', access='stream', form='formatted', action='write', status='replace')
write(unit, '(A)') 'cut'
iostat = 0_I4P
message = ''
call publish_file(unit, base//'.txt.tmp', base//'.txt', iostat, message, bytes=1000_I8P)
test_passed(6) = iostat /= 0_I4P .and. index(message, 'shorter') > 0 .and. first_line(base//'.txt') == 'good'
inquire(file=base//'.txt.tmp', exist=there)
test_passed(6) = test_passed(6) .and. .not. there

! 7: failed writes: the same
open(newunit=unit, file=base//'.txt.tmp', access='stream', form='formatted', action='write', status='replace')
write(unit, '(A)') 'cut'
iostat = 28_I4P
message = 'no space'
call publish_file(unit, base//'.txt.tmp', base//'.txt', iostat, message)
test_passed(7) = iostat == 28_I4P .and. trim(message) == 'no space' .and. first_line(base//'.txt') == 'good'
inquire(file=base//'.txt.tmp', exist=there)
test_passed(7) = test_passed(7) .and. .not. there

! 8: a whole file: published, its bytes counted by the stream's position
open(newunit=unit, file=base//'.txt.tmp', access='stream', form='formatted', action='write', status='replace')
write(unit, '(A)') 'whole'
iostat = 0_I4P
call publish_file(unit, base//'.txt.tmp', base//'.txt', iostat, message)
test_passed(8) = iostat == 0_I4P .and. first_line(base//'.txt') == 'whole'

! 9: a target that cannot be replaced (a directory): an error, the temporary file deleted
call fig%save('src', iostat=iostat)
test_passed(9) = iostat /= 0_I4P
open(newunit=unit, file=base//'.txt.tmp', access='stream', form='formatted', action='write', status='replace')
write(unit, '(A)') 'x'
iostat = 0_I4P
call publish_file(unit, base//'.txt.tmp', 'src', iostat, message)
inquire(file=base//'.txt.tmp', exist=there)
test_passed(9) = test_passed(9) .and. iostat /= 0_I4P .and. index(message, 'cannot rename') > 0 .and. .not. there

do i = 1, size(extension)
   call remove(base//'.'//trim(extension(i)))
enddo
if (all(test_passed)) then
   write(output_unit, '(A)') 'All tests passed'
else
   do i = 1, size(test_passed)
      if (.not. test_passed(i)) write(error_unit, '(A,I0,A)') 'check ', i, ' failed'
   enddo
   error stop 'foresight_save_test: FAILED'
endif
contains
   subroutine write_file(file, text)
   !< Write `file` with the line `text`.
   character(len=*), intent(in) :: file !< File.
   character(len=*), intent(in) :: text !< Line.
   integer                      :: u    !< Unit.

   open(newunit=u, file=file, action='write', status='replace')
   write(u, '(A)') text
   close(u)
   endsubroutine write_file

   function first_line(file) result(text)
   !< First line of `file`.
   character(len=*), intent(in) :: file !< File.
   character(len=32)            :: text !< Line.
   integer                      :: u    !< Unit.

   open(newunit=u, file=file, action='read', status='old')
   read(u, '(A)') text
   close(u)
   endfunction first_line

   subroutine remove(file)
   !< Delete `file`.
   character(len=*), intent(in) :: file   !< File.
   integer                      :: u      !< Unit.
   integer                      :: status !< I/O status.

   open(newunit=u, file=file, status='old', iostat=status)
   if (status == 0) close(u, status='delete')
   endsubroutine remove
endprogram foresight_save_test
