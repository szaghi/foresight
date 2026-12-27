!< foresight_sys test: atomic rename over an existing file, sleep duration, the theme of FORESIGHT_THEME.
program foresight_sys_test
!< foresight_sys test: atomic rename over an existing file, sleep duration, the theme of FORESIGHT_THEME.
use, intrinsic :: iso_c_binding, only : c_char, c_int, c_null_char
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use foresight, only : figure_object, I4P, I8P, R8P, rename_file, sleep_ms
use foresight_sys, only : file_bytes, list_directory, temp_file_path

implicit none
character(len=*), parameter   :: old = 'foresight_sys_test.tmp'     !< Source of the rename.
character(len=*), parameter   :: new = 'foresight_sys_test.out.tmp' !< Pre-existing target of the rename.
character(len=*), parameter   :: bin = 'foresight_sys_test.bin.tmp' !< Binary byte-count scratch file.
character(len=16)             :: line                               !< Line read back from the target.
character(len=:), allocatable :: tmp1, tmp2, listing                !< Generated temporary paths and dir listing.
logical                       :: test_passed(10)                    !< Per-check outcome.
logical                       :: exists                             !< File existence flag.
integer(I4P)                  :: unit                               !< Scratch unit.
integer(I4P)                  :: iostat                             !< I/O status.
integer(I8P)                  :: count_rate                         !< Clock ticks per second.
integer(I8P)                  :: t0                                 !< Clock at sleep start.
integer(I8P)                  :: t1                                 !< Clock at sleep end.
integer(I8P)                  :: nbytes                             !< Measured binary size.
real(R8P)                     :: elapsed_ms                         !< Measured sleep [ms].
type(figure_object)           :: fresh                              !< Figure never initialized.
type(figure_object)           :: reset                              !< Figure initialized.
type(figure_object)           :: chosen                             !< Figure with a theme set.
interface
   function setenv(name, value, overwrite) bind(c, name='setenv') result(status)
   !< POSIX setenv, for the test only.
   import :: c_char, c_int
   character(kind=c_char), intent(in) :: name(*)   !< Variable name, null-terminated.
   character(kind=c_char), intent(in) :: value(*)  !< Value, null-terminated.
   integer(c_int), value              :: overwrite !< Replace an existing value.
   integer(c_int)                     :: status    !< 0 on success.
   endfunction setenv
endinterface

test_passed = .false.

! rename must replace an existing target
open(newunit=unit, file=new, action='write', status='replace')
write(unit, '(A)') 'old'
close(unit)
open(newunit=unit, file=old, action='write', status='replace')
write(unit, '(A)') 'new'
close(unit)
call rename_file(old=old, new=new, iostat=iostat)
test_passed(1) = iostat == 0_I4P
inquire(file=old, exist=exists)
test_passed(2) = .not. exists
open(newunit=unit, file=new, action='read', status='old')
read(unit, '(A)') line
close(unit, status='delete')
test_passed(3) = trim(line) == 'new'

! sleep must last at least the requested interval
call system_clock(t0, count_rate)
call sleep_ms(50_I8P)
call system_clock(t1)
elapsed_ms = real(t1 - t0, R8P) * 1000.0_R8P / real(count_rate, R8P)
test_passed(4) = elapsed_ms >= 50.0_R8P

! FORESIGHT_THEME names the theme of a new figure (initialized or not) unless one is set; an unknown name is ignored
test_passed(5) = setenv('FORESIGHT_THEME'//c_null_char, 'night'//c_null_char, 1_c_int) == 0_c_int
call fresh%plot([0.0_R8P, 1.0_R8P], [0.0_R8P, 1.0_R8P])
call reset%init
call chosen%set_theme(name='vfd')
call chosen%plot([0.0_R8P, 1.0_R8P], [0.0_R8P, 1.0_R8P])
test_passed(5) = test_passed(5) .and. fresh%theme%name == 'night' .and. reset%theme%name == 'night' .and. &
                 chosen%theme%name == 'vfd'
test_passed(6) = setenv('FORESIGHT_THEME'//c_null_char, 'sepia'//c_null_char, 1_c_int) == 0_c_int
call reset%init
test_passed(6) = test_passed(6) .and. reset%theme%is_classic()
test_passed(6) = test_passed(6) .and. setenv('FORESIGHT_THEME'//c_null_char, ''//c_null_char, 1_c_int) == 0_c_int
call chosen%init
test_passed(6) = test_passed(6) .and. chosen%theme%is_classic()

! non-positive sleeps must return immediately
call system_clock(t0, count_rate)
call sleep_ms(0_I8P)
call sleep_ms(-10_I8P)
call system_clock(t1)
test_passed(7) = real(t1 - t0, R8P) * 1000.0_R8P / real(count_rate, R8P) < 50.0_R8P

! file_bytes counts exact binary bytes (including CR/LF and NUL)
open(newunit=unit, file=bin, access='stream', form='unformatted', action='write', status='replace')
write(unit) 'ab'//achar(13)//achar(10)//achar(0)//'cd'
close(unit)
nbytes = file_bytes(bin)
open(newunit=unit, file=bin, status='old')
close(unit, status='delete')
test_passed(8) = nbytes == 7_I8P .and. file_bytes('foresight_sys_test_missing.nope') == -1_I8P

! temp_file_path prefixes `<file>.tmp.` and separates distinct tags
tmp1 = temp_file_path('plot.svg', 1_I4P)
tmp2 = temp_file_path('plot.svg', 2_I4P)
test_passed(9) = index(tmp1, 'plot.svg.tmp.') == 1 .and. index(tmp2, 'plot.svg.tmp.') == 1 .and. tmp1 /= tmp2

! list_directory lists existing directories and fails explicitly on missing ones
call list_directory('src/tests/mesh', listing, iostat)
test_passed(10) = iostat == 0_I4P .and. index(listing, 'plane.h5'//achar(0)) > 0
call list_directory('src/tests/no_such_directory_xyz', listing, iostat)
test_passed(10) = test_passed(10) .and. iostat /= 0_I4P .and. len(listing) == 0

write(output_unit, '(A,10L2)') 'foresight_sys checks:', test_passed
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(test_passed)
if (.not. all(test_passed)) then
   write(error_unit, '(A,F0.3,A)') 'measured sleep: ', elapsed_ms, ' ms'
   error stop 1
endif
endprogram foresight_sys_test
