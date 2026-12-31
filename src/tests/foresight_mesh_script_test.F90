!< The fields of a simulation in scripts: `plot 'file' mesh ...`, `stats 'file' mesh ...`.
program foresight_mesh_script_test
!< The fields of a simulation in scripts: `plot 'file' mesh ...`, `stats 'file' mesh ...`.
!<
!< The files are those of foresight_mesh_test (src/tests/mesh): `f` is the linear field 1 + 2 x - 3 y + z / 2 on two
!< levels. Built without HDF5 the options are still read, and the file refused with the reason. Run from the repository
!< root.
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight, only : figure_object, I4P, mesh_object, R8P, script_object, xh5f_object

implicit none
character(len=*), parameter   :: FILE = 'src/tests/mesh/two-000000007-proc000001.h5' !< A checkpoint.
character(len=*), parameter   :: OUT = 'foresight_mesh_script.svg'     !< Output of the scripts.
character(len=*), parameter   :: OTHER = 'foresight_mesh_fortran.svg'  !< Output of the library.
character(len=*), parameter   :: TABLE = 'foresight_mesh_script.dat'   !< Table of a script.
type(script_object)           :: s               !< Interpreter.
type(figure_object)           :: fig             !< The same figure by the library.
type(xh5f_object)             :: checkpoint      !< The same files.
type(mesh_object)             :: mesh            !< Their mesh.
integer(I4P)                  :: iostat          !< Status.
character(len=:), allocatable :: iomsg           !< Message.
logical                       :: test_passed(31) !< Per-check outcome.
integer(I4P)                  :: ghosts(2, 3)    !< Ghosts.
logical, allocatable          :: wanted(:)       !< Every block.
real(R8P)                     :: v(5)            !< Values.
integer(I4P)                  :: i               !< Counter.

test_passed = .true.
call s%init(OUT)
call s%run_text('set terminal svg size 500,400; set output "'//OUT//'"', iostat, iomsg)
test_passed(1) = iostat == 0_I4P

! the options, read before the file
test_passed(2) = refused("mesh ghosts 2", 'what to show is missing')
test_passed(3) = refused("mesh ghosts (1,2) field 'f'", 'ghosts takes the layers')
test_passed(4) = refused("mesh ghosts 1.5 field 'f'", 'a number of layers')
test_passed(5) = refused("mesh ghosts 2 null w field 'f'", 'null takes axes')
test_passed(6) = refused("mesh ghosts 2 field 'f' slice w 0.3", 'slice takes an axis')
test_passed(7) = refused("mesh ghosts 2 field 'f' slice z", 'needs a position')
test_passed(8) = refused("mesh ghosts 2 field 'f' line (0,0,0)", 'line needs two points')
test_passed(9) = refused("mesh ghosts 2 field 'f' slice z 0.3 contour 0", 'contour takes levels')
test_passed(10) = refused("mesh ghosts 2 field", 'field needs a value')

! what the file does not say, the fields it has
test_passed(11) = refused("mesh field 'f' slice z 0.3", 'how many ghost layers') .and. &
                  refused("mesh ghosts 2 field 'w' slice z 0.3", 'its fields are f, h') .and. &
                  refused("mesh ghosts 2 field 'f'", 'a 3D run needs the axis')
   ! a slice with contours, and the same figure by the library: the same bytes
   call run('plot "'//FILE//'" mesh ghosts 2 field "2*f" slice z 0.3, '// &
            '"" mesh field "2*f" slice z 0.3 contour (-1, 0.5, 3) lc "white" lw 2')
   test_passed(12) = iostat == 0_I4P
   ghosts = 2_I4P
   call checkpoint%open(FILE, mesh, ghosts, iostat=iostat, iomsg=iomsg)
   allocate(wanted(size(mesh%blocks)))
   wanted = .true.
   call checkpoint%load(mesh, [mesh%field_index('f')], wanted, iostat, iomsg)
   fig = s%figure
   call fig%clear
   call fig%mesh_slice(mesh, '2*f', 3_I4P, 0.3_R8P, title='', levels=[-1.0_R8P, 0.5_R8P, 3.0_R8P], contour_lc='white', &
                       contour_lw=2.0_R8P, equal=.false., iostat=iostat, iomsg=iomsg)
   call fig%save(OTHER)
   test_passed(13) = iostat == 0_I4P
   if (test_passed(13)) test_passed(13) = text_of(OUT) == text_of(OTHER)
   ! the variables it leaves: 2 f on the centres of the finest cells, x and y from 1/32 to 31/32
   v(1) = value('MESH_min')
   v(2) = value('MESH_max')
   v(3) = value('MESH_time')
   v(4) = value('MESH_iteration')
   test_passed(14) = abs(v(1) - 2.0_R8P * (1.0_R8P + 2.0_R8P / 32.0_R8P - 93.0_R8P / 32.0_R8P + 0.15_R8P)) < 1.0e-12_R8P .and. &
                     abs(v(2) - 2.0_R8P * (1.0_R8P + 62.0_R8P / 32.0_R8P - 3.0_R8P / 32.0_R8P + 0.15_R8P)) < 1.0e-12_R8P .and. &
                     abs(v(3) - 0.125_R8P) < 1.0e-15_R8P .and. nint(v(4)) == 7
   ! a line, its table: x, y, z, distance, value
   call run('set table "'//TABLE//'"; plot "'//FILE//'" mesh ghosts 2 field "f" line (0,0.1,0.2) to (1,0.9,0.4) '// &
            'points 5 using 1:2:3:4:5 with table; unset table')
   test_passed(15) = iostat == 0_I4P
   if (test_passed(15)) then
      v = last_row(TABLE)
      test_passed(15) = abs(v(1) - 1.0_R8P) + abs(v(2) - 0.9_R8P) + abs(v(3) - 0.4_R8P) < 1.0e-5_R8P .and. &
                        abs(v(4) - sqrt(1.68_R8P)) < 1.0e-5_R8P .and. abs(v(5) - 0.5_R8P) < 1.0e-5_R8P
   endif
   ! positions, fields and functions from the script; the line drawn with its default style and title
   call run('where = 0.6/2; tw(a) = 2*a; what = "tw(f) - f"; '// &
            'plot "'//FILE//'" mesh ghosts 2 null none field what line (0,0.5,where) to (1,0.5,where)')
   test_passed(16) = iostat == 0_I4P .and. index(text_of(OUT), 'tw(f) - f') > 0 .and. &
                     abs(value('MESH_max') - (3.0_R8P - 1.5_R8P + 0.15_R8P)) < 1.0e-12_R8P
   ! statistics of a slice: its values (on the face between two levels: the spacing of the finer one, 16 x 16 points)
   call run('stats "'//FILE//'" mesh ghosts 2 field "f" slice x 0.5')
   test_passed(17) = iostat == 0_I4P .and. nint(value('STATS_records')) == 256 .and. &
                     abs(value('STATS_max') - (1.0_R8P + 1.0_R8P - 3.0_R8P / 32.0_R8P + 31.0_R8P / 64.0_R8P)) < 1.0e-12_R8P
   ! the options of any item: another color scale through using, points asked for; with other items
   call run('plot "'//FILE//'" mesh ghosts (2,2,2) field "f" slice z 0.3 points 8 using 1:2:($3**2) with image, '// &
            '0.5 with lines')
   test_passed(18) = iostat == 0_I4P .and. size(s%figure%panels(1)%series) == 2
   ! the files are watched, every rank's
   test_passed(19) = size(s%data_files) >= 2
   ! a 2D run on one rectilinear block: its plane without a slice
   call run('plot "src/tests/mesh/plane.h5" mesh ghosts 1 null z field "rho-u"')
   test_passed(20) = iostat == 0_I4P .and. abs(value('MESH_min') - 26.0_R8P) < 1.0e-12_R8P
   ! a run by its name: the newest complete checkpoint, or an iteration
   call run('plot "src/tests/mesh/two" mesh step last ghosts 2 field "f" slice z 0.3, "" mesh field "h" slice z 0.3')
   test_passed(21) = iostat == 0_I4P .and. nint(value('MESH_iteration')) == 7 .and. size(s%mesh_runs) == 1
   if (test_passed(21)) test_passed(21) = s%mesh_runs(1)%text == 'src/tests/mesh/two' .and. s%mesh_steps(1) == 7
   call run('plot "'//FILE//'" mesh step 3+4 ghosts 2 field "f" slice z 0.3')
   test_passed(22) = iostat == 0_I4P .and. refused("mesh step 8 ghosts 2 field 'f' slice z 0.3", 'no checkpoint of the')
   call s%run_text('plot "src/tests/mesh/none" mesh step last ghosts 2 field "f" slice z 0.3', iostat, iomsg)
   test_passed(23) = iostat /= 0_I4P .and. index(iomsg, 'no complete checkpoint') > 0 .and. size(s%mesh_runs) == 2
   ! iterations: the options follow the variable, whatever it was before
   call run('i = 9; set table "'//TABLE//'"; plot for [i=1:2] "'//FILE//'" mesh ghosts 2 field "f" '// &
            'line (0,0.1*i,0.3) to (1,0.1*i,0.3) points 3 using 1:2:3:4:5 with table; unset table')
   test_passed(24) = iostat == 0_I4P .and. rows_of(TABLE, 0.1_R8P) == 3_I4P .and. rows_of(TABLE, 0.2_R8P) == 3_I4P .and. &
                     rows_of(TABLE, 0.9_R8P) == 0_I4P .and. nint(value('i')) == 9
   call run('plot [0:1] for [w in "f h"] for [j=1:2] "'//FILE//'" mesh ghosts 2 field w '// &
            'line (0,0.1*j,0.3) to (1,0.1*j,0.3) title w, 0.5, for [k=1:0] "'//FILE//'" mesh ghosts 2 field "f" slice z k')
   test_passed(25) = iostat == 0_I4P .and. size(s%figure%panels(1)%series) == 5
   ! numbers have no header to lose
   call run('set key autotitle columnhead; set table "'//TABLE//'"; plot "'//FILE//'" mesh ghosts 2 field "f" '// &
            'line (0,0.1,0.3) to (1,0.1,0.3) points 5 using 1:2:3:4:5 with table; unset table; set key noautotitle')
   test_passed(26) = iostat == 0_I4P .and. rows_of(TABLE, 0.1_R8P) == 5_I4P
   ! a plane of too many points
   test_passed(27) = refused("mesh ghosts 2 field 'f' slice z 0.3 points 100000", 'at most 16384')
   ! 3D AMR line-of-sight integration and even/odd symmetry mirroring in scripts
   call run('stats "'//FILE//'" mesh ghosts 2 field "f" los z mirror y even')
   test_passed(28) = iostat == 0_I4P .and. nint(value('STATS_records')) == 512
   call run('stats "'//FILE//'" mesh ghosts 2 field "f" los z mirror y odd')
   test_passed(28) = test_passed(28) .and. iostat == 0_I4P .and. abs(value('STATS_min') + value('STATS_max')) < 1.0e-12_R8P
   ! 2D Fast-LIC and Color-LIC in mesh scripts
   call run('plot "'//FILE//'" mesh ghosts 2 slice z 0.3 lic "f" "h" length 8 seed 42')
   test_passed(29) = iostat == 0_I4P .and. value('MESH_min') >= 0.0_R8P .and. value('MESH_max') <= 1.0_R8P .and. &
                     value('MESH_max') > value('MESH_min')
   call run('plot "'//FILE//'" mesh ghosts 2 field "f,h" slice z 0.3 lic length 8 color "sqrt(f**2+h**2)" palette "inferno"')
   test_passed(30) = iostat == 0_I4P .and. size(s%figure%panels(1)%series) == 1
   test_passed(31) = refused("mesh ghosts 2 field 'f' slice z 0.3 lic length 8", 'two velocity expressions') .and. &
                     refused("mesh ghosts 2 slice z 0.3 lic 'f' 'h' length 0", 'positive integer')

do i = 1_I4P, size(test_passed, kind=I4P)
   if (.not. test_passed(i)) write(output_unit, '(A,I0,A)') 'check ', i, ' failed'
enddo
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(test_passed)
if (.not. all(test_passed)) error stop 'foresight_mesh_script_test failed'
call delete(OUT)
call delete(OTHER)
call delete(TABLE)
contains
   subroutine run(statements)
   !< Run statements, telling an error.
   character(len=*), intent(in) :: statements !< Statements.

   call s%run_text(statements, iostat, iomsg)
   if (iostat /= 0_I4P) write(output_unit, '(A)') statements//': '//iomsg
   endsubroutine run

   function refused(options, reason) result(yes)
   !< Whether `plot 'file' options` is an error telling `reason`.
   character(len=*), intent(in) :: options !< Options.
   character(len=*), intent(in) :: reason  !< Part of the message.
   logical                      :: yes     !< It is.

   call s%run_text('plot "'//FILE//'" '//options, iostat, iomsg)
   yes = iostat /= 0_I4P
   if (yes) yes = index(iomsg, reason) > 0
   if (.not. yes) write(output_unit, '(A)') options//': '//iomsg
   endfunction refused

   function value(name) result(v)
   !< A variable of the script, -huge if none.
   character(len=*), intent(in) :: name  !< Name.
   real(R8P)                    :: v     !< Value.
   logical                      :: found !< Found.
   logical                      :: whole !< An integer.

   call s%symbols%value_of(name, v, found, whole)
   if (.not. found) v = -huge(1.0_R8P)
   endfunction value

   function last_row(file) result(row)
   !< The five numbers of the last row of numbers of a table.
   character(len=*), intent(in) :: file   !< Table.
   real(R8P)                    :: row(5) !< Numbers.
   real(R8P)                    :: r(5)   !< Numbers read.
   character(len=256)           :: line   !< A line.
   integer(I4P)                 :: unit   !< Unit.
   integer(I4P)                 :: ios    !< Status.

   row = 0.0_R8P
   open(newunit=unit, file=file, action='read', status='old', iostat=ios)
   if (ios /= 0_I4P) return
   do
      read(unit, '(A)', iostat=ios) line
      if (ios /= 0_I4P) exit
      if (len_trim(line) == 0 .or. index(line, '#') > 0) cycle
      read(line, *, iostat=ios) r
      if (ios == 0_I4P) row = r
   enddo
   close(unit)
   endfunction last_row

   function rows_of(file, y) result(n)
   !< The rows of a table of five numbers whose second is `y`.
   character(len=*), intent(in) :: file   !< Table.
   real(R8P),        intent(in) :: y      !< Value.
   integer(I4P)                 :: n      !< Rows.
   real(R8P)                    :: r(5)   !< Numbers read.
   character(len=256)           :: line   !< A line.
   integer(I4P)                 :: unit   !< Unit.
   integer(I4P)                 :: ios    !< Status.

   n = 0_I4P
   open(newunit=unit, file=file, action='read', status='old', iostat=ios)
   if (ios /= 0_I4P) return
   do
      read(unit, '(A)', iostat=ios) line
      if (ios /= 0_I4P) exit
      if (len_trim(line) == 0 .or. index(line, '#') > 0) cycle
      read(line, *, iostat=ios) r
      if (ios /= 0_I4P) cycle
      if (abs(r(2) - y) < 1.0e-6_R8P) n = n + 1_I4P
   enddo
   close(unit)
   endfunction rows_of

   function text_of(file) result(text)
   !< The content of a file.
   character(len=*), intent(in)  :: file  !< File.
   character(len=:), allocatable :: text  !< Content.
   integer(I4P)                  :: unit  !< Unit.
   integer(I4P)                  :: bytes !< Size.

   open(newunit=unit, file=file, access='stream', form='unformatted', action='read', status='old')
   inquire(unit=unit, size=bytes)
   allocate(character(len=bytes) :: text)
   read(unit) text
   close(unit)
   endfunction text_of

   subroutine delete(file)
   !< Delete a file, if it is there.
   character(len=*), intent(in) :: file !< File.
   integer(I4P)                 :: unit !< Unit.
   integer(I4P)                 :: ios  !< Status.

   open(newunit=unit, file=file, status='old', iostat=ios)
   if (ios == 0_I4P) close(unit, status='delete')
   endsubroutine delete
endprogram foresight_mesh_script_test
