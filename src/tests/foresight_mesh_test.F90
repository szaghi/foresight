!< foresight_mesh test: block-structured data in memory, MOTIOn's XH5F files, what is refused.
program foresight_mesh_test
!< foresight_mesh test: block-structured data in memory, MOTIOn's XH5F files, what is refused.
!<
!< The mesh of the tests: the box [0, 1] x [0, 1] x [0, 1] as 2 x 2 x 2 blocks of 4 x 4 x 4 cells, the one at the origin
!< refined into 8 (15 blocks, two levels), 2 ghost layers on every side. The same mesh is in the files of
!< src/tests/mesh (make_fixtures.py), written by h5py as MOTIOn does, on two ranks, read via pure-Fortran HDFor.
!< Additional checks write and read XH5F v1 checkpoints (multi-rank with empty rank, aliases, constants, units, levels,
!< auto ghosts/null_axis, and single shared file rank=-1) and verify native `find_step`. Run from the repository root.
use, intrinsic :: ieee_arithmetic, only : ieee_is_nan
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight_mesh, only : BLOCK_UNIFORM, mesh_object
use foresight_expression, only : symbols_object
use foresight_mesh_fields, only : field_expression, line_field, los_field, slice_field
use foresight_mesh_slice, only : mesh_line, mesh_plane
use foresight_mesh_xh5f, only : find_step, rank_file, STEP_LAST, xh5f_object, xh5f_swmr_probe, xh5f_swmr_watcher
use hdfor, only : hdf5_dataset, hdf5_error, hdf5_file, HDF5_UNLIMITED
use penf, only : I4P, I8P, R8P

implicit none
integer(I4P), parameter       :: NG = 2_I4P     !< Ghost layers.
integer(I4P), parameter       :: NC = 4_I4P     !< Cells of a block along an axis.
character(len=*), parameter   :: FIXTURE = 'src/tests/mesh/two-000000007-proc000000.h5' !< Its file of rank 0.
type(xh5f_object)             :: files          !< A checkpoint.
type(mesh_object)             :: read_mesh      !< The mesh read from it.
logical, allocatable          :: wanted(:)      !< Blocks wanted.
type(mesh_plane)              :: plane          !< A slice.
type(mesh_line)               :: line           !< A line.
real(R8P)                     :: worst          !< Largest error.
real(R8P)                     :: errors(2)      !< Errors at two resolutions.
type(field_expression)        :: field          !< A derived field.
type(symbols_object)          :: symbols        !< User variables and functions.
real(R8P), allocatable        :: v(:,:,:)       !< Its values on a block.
integer(I4P)                  :: layers(2, 3)   !< Their ghost layers.
integer(I4P)                  :: window(2, 3)   !< Cells computed.
type(mesh_object)             :: mesh           !< Mesh.
type(mesh_object)             :: bad            !< A mesh with a fault.
integer(I4P)                  :: iostat          !< Status.
character(len=:), allocatable :: iomsg           !< Message.
logical                       :: test_passed(58) !< Per-check outcome.
character(len=:), allocatable :: found_file      !< Checkpoint found by find_step.
integer(I8P)                  :: found_step      !< Iteration found by find_step.
real(R8P)                     :: q(8, 8, 8)     !< A field.
real(R8P)                     :: lo(3), hi(3)   !< Corners.
integer(I4P)                  :: g(2, 3)        !< Ghosts.
logical                       :: exact          !< Every value as given.
integer(I4P)                  :: b, i, j, k, n  !< Counters.

! a 2-level mesh filled from arrays: centres and values, the ghosts apart
call two_levels(mesh, NG, NC)
call mesh%check(iostat, iomsg)
test_passed(1) = iostat == 0_I4P .and. size(mesh%blocks) == 15
exact = .true.
n = 0_I4P
do b = 1_I4P, size(mesh%blocks, kind=I4P)
   associate(block => mesh%blocks(b))
      do k = 1_I4P + block%ghosts(1, 3), block%ghosts(1, 3) + block%cells(3)
         do j = 1_I4P + block%ghosts(1, 2), block%ghosts(1, 2) + block%cells(2)
            do i = 1_I4P + block%ghosts(1, 1), block%ghosts(1, 1) + block%cells(1)
               n = n + 1_I4P
               ! spacings are powers of 2: the centres are exact
               exact = exact .and. same(block%center(1_I4P, i), block%lo(1) + (i - NG - 0.5_R8P) * block%spacing(1)) &
                             .and. same(block%fields(1)%v(i, j, k), linear(block%center(1_I4P, i), &
                                                                          block%center(2_I4P, j), block%center(3_I4P, k)))
            enddo
         enddo
      enddo
   end associate
enddo
test_passed(2) = exact .and. n == 15_I4P * NC**3
call mesh%bounds(lo, hi)
test_passed(3) = all(abs(lo) <= 0.0_R8P) .and. all(abs(hi - 1.0_R8P) <= 0.0_R8P)
test_passed(4) = same(mesh%blocks(1)%center(1_I4P, 1_I4P), -0.09375_R8P) .and. all(mesh%blocks(1)%stored() == 8_I4P)
test_passed(5) = mesh%field_index('f') == 1_I4P .and. mesh%field_index('none') == 0_I4P .and. mesh%iteration == 7_I8P .and. &
                 same(mesh%time, 0.5_R8P)
call mesh%set_constant('gamma', 1.4_R8P)
call mesh%set_constant('mu', 0.1_R8P)
call mesh%set_constant('gamma', 1.5_R8P)
test_passed(6) = size(mesh%constant_names) == 2 .and. same(mesh%constant_values(1), 1.5_R8P)

! a rectilinear block: centres between its faces, ghosts outside its corners
call bad%init(1_I4P, ['f'])
g = 0_I4P
g(:, 1) = 1_I4P
call bad%set_rectilinear(1_I4P, 'r', [-1.0_R8P, 0.0_R8P, 1.0_R8P, 3.0_R8P, 6.0_R8P], [0.0_R8P, 1.0_R8P], &
                         [0.0_R8P, 2.0_R8P], g, iostat=iostat, iomsg=iomsg)
test_passed(7) = iostat == 0_I4P .and. all(bad%blocks(1)%cells == [2_I4P, 1_I4P, 1_I4P]) .and. &
                 same(bad%blocks(1)%center(1_I4P, 3_I4P), 2.0_R8P) .and. same(bad%blocks(1)%hi(1), 3.0_R8P) .and. &
                 same(bad%blocks(1)%spacing(1), 1.0_R8P) .and. ieee_is_nan(bad%time)
call bad%set_rectilinear(1_I4P, 'r', [0.0_R8P, 0.0_R8P], [0.0_R8P, 1.0_R8P], [0.0_R8P, 2.0_R8P], iostat=iostat, &
                         iomsg=iomsg)
test_passed(8) = iostat /= 0_I4P .and. index(iomsg, 'do not increase') > 0

! what is refused, each with its own message
q = 0.0_R8P
call mesh%set_field(1_I4P, 'f', q(1:7, :, :), iostat, iomsg)
test_passed(9) = iostat /= 0_I4P .and. index(iomsg, 'shape 7 x 8 x 8, 8 x 8 x 8 expected') > 0
call mesh%set_field(1_I4P, 'w', q, iostat, iomsg)
test_passed(10) = iostat /= 0_I4P .and. index(iomsg, 'no field w') > 0 .and. index(iomsg, 'its fields are f, h') > 0
call bad%init(2_I4P, ['f'])
g = NG
g(1, 2) = -1_I4P
call bad%set_block(1_I4P, 'a', [0.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], [4_I4P, 4_I4P, 4_I4P], g, &
                   iostat=iostat, iomsg=iomsg)
test_passed(11) = iostat /= 0_I4P .and. index(iomsg, 'negative ghost layers') > 0
call bad%set_block(1_I4P, 'a', [0.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 0.0_R8P, 1.0_R8P], [4_I4P, 4_I4P, 4_I4P], &
                   iostat=iostat, iomsg=iomsg)
test_passed(12) = iostat /= 0_I4P .and. index(iomsg, 'the spacing along y is not positive') > 0
call bad%set_block(1_I4P, 'a', [0.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], [4_I4P, 4_I4P, 4_I4P], &
                   iostat=iostat, iomsg=iomsg)
call bad%check(iostat, iomsg)
test_passed(13) = iostat /= 0_I4P .and. index(iomsg, 'the block 2 is not given') > 0
call bad%set_block(2_I4P, 'a', [4.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], [4_I4P, 4_I4P, 4_I4P], &
                   iostat=iostat, iomsg=iomsg)
call bad%check(iostat, iomsg)
test_passed(14) = iostat /= 0_I4P .and. index(iomsg, 'two blocks are named a') > 0
call bad%set_block(2_I4P, 'b', [3.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], [4_I4P, 4_I4P, 4_I4P], &
                   iostat=iostat, iomsg=iomsg)
call bad%check(iostat, iomsg)
test_passed(15) = iostat /= 0_I4P .and. index(iomsg, 'overlap') > 0
call bad%set_block(2_I4P, 'b', [4.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], [4_I4P, 4_I4P, 4_I4P], &
                   iostat=iostat, iomsg=iomsg)
call bad%check(iostat, iomsg)
test_passed(16) = iostat == 0_I4P
call bad%set_block(3_I4P, 'c', [4.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], [4_I4P, 4_I4P, 4_I4P], &
                   iostat=iostat, iomsg=iomsg)
test_passed(16) = test_passed(16) .and. iostat /= 0_I4P .and. index(iomsg, 'no block 3 in a mesh of 2') > 0

! MOTIOn's files: the same mesh on two ranks (always enabled via pure-Fortran HDFor)
g = NG
test_passed(17:24) = .false.
test_passed(46:51) = .false.
test_passed(17) = rank_file('a/b-000000007-proc000000.h5', 12_I4P) == 'a/b-000000007-proc000012.h5' .and. &
                  rank_file('a/b.h5', 1_I4P) == ''
call files%open(FIXTURE, read_mesh, g, iostat=iostat, iomsg=iomsg)
test_passed(18) = iostat == 0_I4P .and. size(files%files) == 2
if (iostat /= 0_I4P) then
   write(output_unit, '(A)') iomsg
   error stop 'foresight_mesh_test: the fixture cannot be read'
endif
test_passed(19) = same_mesh(read_mesh, mesh) .and. read_mesh%iteration == 7_I8P .and. same(read_mesh%time, 0.125_R8P)
! only what is asked for is loaded
allocate(wanted(size(read_mesh%blocks)))
wanted = .false.
wanted(3) = .true.
i = read_mesh%field_index('f')
j = read_mesh%field_index('h')
call files%load(read_mesh, [i], wanted, iostat, iomsg)
test_passed(20) = iostat == 0_I4P .and. allocated(read_mesh%blocks(3)%fields(i)%v) .and. &
                  .not. allocated(read_mesh%blocks(3)%fields(j)%v) .and. .not. allocated(read_mesh%blocks(4)%fields(i)%v)
wanted = .true.
call files%load(read_mesh, [1_I4P, 2_I4P], wanted, iostat, iomsg)
test_passed(21) = iostat == 0_I4P .and. fixture_values(read_mesh)
! what the file does not say, missing or wrong
call files%open(FIXTURE, bad, iostat=iostat, iomsg=iomsg)
test_passed(22) = iostat /= 0_I4P .and. index(iomsg, 'how many ghost layers') > 0
g = 1_I4P
call files%open(FIXTURE, bad, g, iostat=iostat, iomsg=iomsg)
test_passed(22) = test_passed(22) .and. iostat /= 0_I4P .and. index(iomsg, 'overlap') > 0
g = 3_I4P
call files%open(FIXTURE, bad, g, iostat=iostat, iomsg=iomsg)
test_passed(22) = test_passed(22) .and. iostat /= 0_I4P .and. index(iomsg, 'no two blocks touch') > 0
g = 4_I4P
call files%open(FIXTURE, bad, g, iostat=iostat, iomsg=iomsg)
test_passed(22) = test_passed(22) .and. iostat /= 0_I4P .and. index(iomsg, 'no interior') > 0
! a 2D run on rectilinear blocks: its null axis must be given
g = 1_I4P
call files%open('src/tests/mesh/plane.h5', bad, g, iostat=iostat, iomsg=iomsg)
test_passed(23) = iostat /= 0_I4P .and. index(iomsg, 'one cell along z') > 0
call files%open('src/tests/mesh/plane.h5', bad, g, [.false., .false., .true.], iostat, iomsg)
test_passed(23) = test_passed(23) .and. iostat == 0_I4P .and. size(bad%blocks) == 1 .and. &
                  all(bad%blocks(1)%cells == [3_I4P, 2_I4P, 1_I4P]) .and. same(bad%blocks(1)%hi(1), 6.0_R8P) .and. &
                  bad%field_index('rho-u') == 1_I4P .and. ieee_is_nan(bad%time)
! not a checkpoint
call files%open('src/tests/mesh/make_fixtures.py', bad, g, iostat=iostat, iomsg=iomsg)
test_passed(24) = iostat /= 0_I4P .and. index(iomsg, 'not an HDF5 file') > 0
call files%open('src/tests/mesh/none.h5', bad, g, iostat=iostat, iomsg=iomsg)
test_passed(24) = test_passed(24) .and. iostat /= 0_I4P .and. index(iomsg, 'no such file') > 0
! a rank's file missing is an error, never a mesh with a hole: ranks 0 and 2 without 1, whichever is given
g = NG
call copy_file(FIXTURE, 'foresight_mesh_hole-000000007-proc000000.h5')
call copy_file(FIXTURE, 'foresight_mesh_hole-000000007-proc000002.h5')
call files%open('foresight_mesh_hole-000000007-proc000000.h5', bad, g, iostat=iostat, iomsg=iomsg)
test_passed(46) = iostat /= 0_I4P .and. index(iomsg, 'proc000001.h5: no such file: the checkpoint is incomplete') > 0
call files%open('foresight_mesh_hole-000000007-proc000002.h5', bad, g, iostat=iostat, iomsg=iomsg)
test_passed(46) = test_passed(46) .and. iostat /= 0_I4P .and. index(iomsg, 'incomplete') > 0
! the last rank missing: only the XDMF file tells
call delete('foresight_mesh_hole-000000007-proc000002.h5')
call files%open('foresight_mesh_hole-000000007-proc000000.h5', bad, g, iostat=iostat, iomsg=iomsg)
test_passed(47) = iostat == 0_I4P
call copy_file('src/tests/mesh/two-000000007.xdmf', 'foresight_mesh_hole-000000007.xdmf')
call files%open('foresight_mesh_hole-000000007-proc000000.h5', bad, g, iostat=iostat, iomsg=iomsg)
test_passed(47) = test_passed(47) .and. iostat /= 0_I4P .and. index(iomsg, 'incomplete') > 0
call delete('foresight_mesh_hole-000000007-proc000000.h5')
call delete('foresight_mesh_hole-000000007.xdmf')

! slices: a linear field exact on every point, across the levels and on the faces between the blocks
worst = 0.0_R8P
do k = 1_I4P, 3_I4P
   worst = max(worst, slice_error(mesh, 'f', k, 0.0_R8P), slice_error(mesh, 'f', k, 0.3_R8P), &
                      slice_error(mesh, 'f', k, 0.5_R8P), slice_error(mesh, 'f', k, 0.71_R8P), &
                      slice_error(mesh, 'f', k, 1.0_R8P))
enddo
test_passed(25) = worst <= 1.0e-12_R8P
! the grid: the finest spacing of the blocks cut, or a multiple of it within the points asked for
call slice_field(mesh, 'f', plane, 3_I4P, 0.3_R8P, iostat=iostat, iomsg=iomsg)
test_passed(26) = iostat == 0_I4P .and. all(plane%n == 16_I4P) .and. all(same(plane%spacing, 0.0625_R8P)) .and. &
                  count(plane%cut) == 7
call slice_field(mesh, 'f', plane, 3_I4P, 0.6_R8P, iostat=iostat, iomsg=iomsg)
test_passed(26) = test_passed(26) .and. iostat == 0_I4P .and. all(plane%n == 8_I4P) .and. count(plane%cut) == 4
call slice_field(mesh, 'f', plane, 3_I4P, 0.3_R8P, 6_I4P, iostat, iomsg)
test_passed(26) = test_passed(26) .and. iostat == 0_I4P .and. all(plane%n == 6_I4P) .and. &
                  slice_error(mesh, 'f', 3_I4P, 0.3_R8P, 6_I4P) <= 1.0e-12_R8P
! second order: the error of a Gaussian when the spacing halves
do k = 1_I4P, 2_I4P
   call two_levels(bad, NG, 8_I4P * k)
   errors(k) = slice_error(bad, 'g', 3_I4P, 0.3_R8P, norm=.true.)
enddo
test_passed(27) = errors(1) / errors(2) >= 3.6_R8P .and. errors(2) > 0.0_R8P
write(output_unit, '(A,F6.3)') 'slice of a Gaussian, error at h over error at h/2: ', errors(1) / errors(2)
! without ghosts: the cell's value up to the faces of the blocks, linear inside
call two_levels(bad, 0_I4P, NC)
worst = slice_error(bad, 'f', 3_I4P, 0.3_R8P)
test_passed(28) = worst > 1.0e-3_R8P .and. worst <= 0.5_R8P * 5.5_R8P * 0.125_R8P
! a stretched rectilinear block
call stretched(bad)
test_passed(29) = slice_error(bad, 'f', 1_I4P, 0.4_R8P) <= 1.0e-12_R8P .and. &
                  slice_error(bad, 'f', 2_I4P, 0.9_R8P) <= 1.0e-12_R8P
! a 2D run: its plane as it is, the only one
call bad%init(1_I4P, ['h'], null_axis=[.false., .false., .true.])
g = 1_I4P
call bad%set_block(1_I4P, 'a', [0.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 2.0_R8P, 1.0_R8P], [6_I4P, 6_I4P, 1_I4P], g, &
                   iostat=iostat, iomsg=iomsg)
do k = 1_I4P, 3_I4P
   do j = 1_I4P, 8_I4P
      do i = 1_I4P, 8_I4P
         q(i, j, k) = 100.0_R8P * k + 10.0_R8P * j + i
      enddo
   enddo
enddo
call bad%set_field(1_I4P, 'h', q(:, :, 1:3), iostat, iomsg)
call slice_field(bad, 'h', plane, iostat=iostat, iomsg=iomsg)
test_passed(30) = iostat == 0_I4P .and. all(plane%n == 6_I4P)
if (test_passed(30)) test_passed(30) = all(same(plane%values, q(2:7, 2:7, 2)))
call slice_field(bad, 'h', plane, 1_I4P, 0.5_R8P, iostat=iostat, iomsg=iomsg)
test_passed(30) = test_passed(30) .and. iostat /= 0_I4P .and. index(iomsg, 'does not vary along z') > 0
! points in no block; what is refused
call bad%init(2_I4P, ['h'])
call bad%set_block(1_I4P, 'a', [0.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], [8_I4P, 8_I4P, 8_I4P], &
                   iostat=iostat, iomsg=iomsg)
call bad%set_block(2_I4P, 'b', [8.0_R8P, 8.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], [8_I4P, 8_I4P, 8_I4P], &
                   iostat=iostat, iomsg=iomsg)
q = 2.0_R8P
call bad%set_field(1_I4P, 'h', q, iostat, iomsg)
call bad%set_field(2_I4P, 'h', q, iostat, iomsg)
call slice_field(bad, 'h', plane, 3_I4P, 4.0_R8P, iostat=iostat, iomsg=iomsg)
test_passed(31) = iostat == 0_I4P .and. count(ieee_is_nan(plane%values)) == 128
call slice_field(bad, 'h', plane, 3_I4P, 9.0_R8P, iostat=iostat, iomsg=iomsg)
test_passed(32) = iostat /= 0_I4P .and. index(iomsg, 'outside the mesh along z') > 0
call slice_field(bad, 'h', plane, iostat=iostat, iomsg=iomsg)
test_passed(32) = test_passed(32) .and. iostat /= 0_I4P .and. index(iomsg, 'a position') > 0
call slice_field(bad, 'w', plane, 3_I4P, 4.0_R8P, iostat=iostat, iomsg=iomsg)
test_passed(32) = test_passed(32) .and. iostat /= 0_I4P .and. index(iomsg, 'its fields are h') > 0

! derived fields: the pressure and the Mach number of a uniform stream (rho 1.4, u 1.96, p 1, gamma 1.4: a = 1)
call bad%init(1_I4P, ['r ', 'ru', 'rv', 'rE'])
call bad%set_constant('gamma', 1.4_R8P)
g = 0_I4P
call bad%set_block(1_I4P, 'a', [0.0_R8P, 0.0_R8P, 0.0_R8P], [0.5_R8P, 0.5_R8P, 0.5_R8P], [8_I4P, 8_I4P, 8_I4P], g, &
                   iostat=iostat, iomsg=iomsg)
q = 1.4_R8P
call bad%set_field(1_I4P, 'r', q, iostat, iomsg)
q = 1.4_R8P * 1.96_R8P
call bad%set_field(1_I4P, 'ru', q, iostat, iomsg)
q = 0.0_R8P
call bad%set_field(1_I4P, 'rv', q, iostat, iomsg)
q = 1.0_R8P / 0.4_R8P + 0.5_R8P * 1.4_R8P * 1.96_R8P**2
call bad%set_field(1_I4P, 'rE', q, iostat, iomsg)
window(1, :) = 1_I4P
window(2, :) = 8_I4P
call field%compile('(gamma-1)*(rE-0.5*(ru**2+rv**2)/r)', bad, iostat, iomsg)
if (iostat /= 0_I4P) write(output_unit, '(A)') iomsg
test_passed(33) = iostat == 0_I4P .and. size(field%needs()) == 4
call field%on_block(bad, 1_I4P, window, v, layers, iostat, iomsg)
test_passed(33) = test_passed(33) .and. iostat == 0_I4P .and. all(abs(v - 1.0_R8P) <= 1.0e-14_R8P)
! with the user's variables and functions
call symbols%assign('half', '0.5', iostat, iomsg)
call symbols%define('mach', [character(len=2) :: 'a', 'b', 'e'], 'sqrt((a**2)/b**2/(1.4*(gamma-1)*(e-half*a**2/b)/b))', &
                    iostat, iomsg)
if (iostat /= 0_I4P) write(output_unit, '(A)') iomsg
call field%compile('mach(ru, r, rE)', bad, iostat, iomsg, symbols)
if (iostat /= 0_I4P) write(output_unit, '(A)') iomsg
test_passed(34) = iostat == 0_I4P
call field%on_block(bad, 1_I4P, window, v, layers, iostat, iomsg)
test_passed(34) = test_passed(34) .and. all(abs(v - 1.96_R8P) <= 1.0e-14_R8P)
! an unknown field
call field%compile('rho*2', bad, iostat, iomsg)
test_passed(35) = iostat /= 0_I4P .and. index(iomsg, 'rho') > 0 .and. index(iomsg, 'its fields are r, ru, rv, rE') > 0
call field%compile('grad(r', bad, iostat, iomsg)
test_passed(35) = test_passed(35) .and. iostat /= 0_I4P .and. index(iomsg, 'unbalanced') > 0
call field%compile('grad(rho)', bad, iostat, iomsg)
test_passed(35) = test_passed(35) .and. iostat /= 0_I4P .and. index(iomsg, 'its fields are') > 0
! derivatives of a quadratic field, across the levels, with ghosts: central
test_passed(36) = operator_error(mesh, 'ddx(quad)', NG) <= 1.0e-10_R8P
test_passed(36) = test_passed(36) .and. .not. field%one_sided
test_passed(36) = test_passed(36) .and. operator_error(mesh, 'ddy(quad)', NG) <= 1.0e-10_R8P .and. &
                  operator_error(mesh, 'ddz(quad)', NG) <= 1.0e-10_R8P .and. &
                  operator_error(mesh, 'grad(quad)', NG) <= 1.0e-10_R8P .and. &
                  operator_error(mesh, 'laplacian(quad)', NG) <= 1.0e-10_R8P
! nested, two layers used; without ghosts: one-sided at the faces, exact for a quadratic field too
test_passed(37) = operator_error(mesh, 'ddx(2*ddy(quad))', NG) <= 1.0e-10_R8P
test_passed(37) = test_passed(37) .and. .not. field%one_sided
test_passed(38) = operator_error(mesh, 'grad(quad)', 0_I4P) <= 1.0e-10_R8P
test_passed(38) = test_passed(38) .and. field%one_sided
test_passed(38) = test_passed(38) .and. operator_error(mesh, 'laplacian(quad)', 0_I4P) <= 1.0e-10_R8P
! a slice of a derived field: the gradient of the linear field, sqrt(2**2 + 3**2 + 0.5**2)
call two_levels(mesh, NG, NC)
call slice_field(mesh, 'grad(f)/sqrt(13.25)', plane, 2_I4P, 0.27_R8P, iostat=iostat, iomsg=iomsg)
if (iostat /= 0_I4P) write(output_unit, '(A)') iomsg
test_passed(39) = iostat == 0_I4P
if (test_passed(39)) test_passed(39) = all(abs(plane%values - 1.0_R8P) <= 1.0e-12_R8P)
! a 2D run: nothing along its null axis; a field whose name is no name in an expression
call bad%init(1_I4P, ['rho-u'], null_axis=[.false., .false., .true.])
g = 1_I4P
call bad%set_block(1_I4P, 'a', [0.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], [6_I4P, 6_I4P, 1_I4P], g, &
                   iostat=iostat, iomsg=iomsg)
do k = 1_I4P, 3_I4P
   do j = 1_I4P, 8_I4P
      do i = 1_I4P, 8_I4P
         q(i, j, k) = 3.0_R8P * i + 4.0_R8P * j + 100.0_R8P * k
      enddo
   enddo
enddo
call bad%set_field(1_I4P, 'rho-u', q(:, :, 1:3), iostat, iomsg)
call slice_field(bad, 'grad(mesh_field_1)', plane, iostat=iostat, iomsg=iomsg)
test_passed(40) = iostat == 0_I4P
if (test_passed(40)) test_passed(40) = all(abs(plane%values - 5.0_R8P) <= 1.0e-12_R8P)
call slice_field(bad, 'rho-u', plane, iostat=iostat, iomsg=iomsg)
test_passed(40) = test_passed(40) .and. iostat == 0_I4P .and. same(plane%values(1, 1), 214.0_R8P)

! lines: a linear field exact across the levels, undefined outside
call two_levels(mesh, NG, NC)
call line_field(mesh, 'f', line, [0.0_R8P, 0.1_R8P, 0.2_R8P], [1.0_R8P, 0.9_R8P, 0.45_R8P], 101_I4P, iostat, iomsg)
test_passed(41) = iostat == 0_I4P .and. line%n == 101_I4P .and. count(line%cut) >= 3
if (test_passed(41)) test_passed(41) = all(abs(line%values - linear(line%p(1, :), line%p(2, :), line%p(3, :))) <= 1.0e-12_R8P)
test_passed(42) = same(line%s(1), 0.0_R8P) .and. abs(line%s(101) - sqrt(1.0_R8P + 0.64_R8P + 0.0625_R8P)) <= 1.0e-14_R8P
! along the faces between blocks, the points one per finest cell by default
call line_field(mesh, 'f', line, [0.0_R8P, 0.5_R8P, 0.5_R8P], [1.0_R8P, 0.5_R8P, 0.5_R8P], iostat=iostat, iomsg=iomsg)
test_passed(43) = iostat == 0_I4P .and. line%n == 17_I4P
if (test_passed(43)) test_passed(43) = all(abs(line%values - linear(line%p(1, :), line%p(2, :), line%p(3, :))) <= 1.0e-12_R8P)
! outside the domain: undefined, not 0
call line_field(mesh, 'f', line, [-0.5_R8P, 0.3_R8P, 0.3_R8P], [1.5_R8P, 0.3_R8P, 0.3_R8P], 41_I4P, iostat, iomsg)
test_passed(44) = iostat == 0_I4P
if (test_passed(44)) test_passed(44) = all(ieee_is_nan(line%values(1:10))) .and. all(ieee_is_nan(line%values(32:41))) .and. &
                                       .not. any(ieee_is_nan(line%values(11:31)))
call line_field(mesh, 'f', line, [2.0_R8P, 0.3_R8P, 0.3_R8P], [3.0_R8P, 0.3_R8P, 0.3_R8P], iostat=iostat, iomsg=iomsg)
test_passed(44) = test_passed(44) .and. iostat /= 0_I4P .and. index(iomsg, 'outside the mesh') > 0
! a 2D run: the coordinate along its null axis does not count; a derived field along a line
call line_field(bad, 'grad(mesh_field_1)', line, [0.5_R8P, 3.0_R8P, 77.0_R8P], [5.5_R8P, 3.0_R8P, -1.0_R8P], 11_I4P, &
                iostat, iomsg)
test_passed(45) = iostat == 0_I4P
if (test_passed(45)) test_passed(45) = all(abs(line%values - 5.0_R8P) <= 1.0e-12_R8P) .and. same(line%s(11), 5.0_R8P)

! a null axis with ghosts at one side only: the interior, not a ghost layer
call bad%init(1_I4P, ['h'], null_axis=[.false., .false., .true.])
g = 0_I4P
g(2, 3) = 2_I4P
call bad%set_block(1_I4P, 'a', [0.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], [8_I4P, 8_I4P, 1_I4P], g, &
                   iostat=iostat, iomsg=iomsg)
q = -999.0_R8P
q(:, :, 1) = 5.0_R8P
call bad%set_field(1_I4P, 'h', q(:, :, 1:3), iostat, iomsg)
call slice_field(bad, 'h', plane, iostat=iostat, iomsg=iomsg)
test_passed(48) = iostat == 0_I4P
if (test_passed(48)) test_passed(48) = all(same(plane%values, 5.0_R8P))
call slice_field(bad, '2*h', plane, iostat=iostat, iomsg=iomsg)
if (test_passed(48)) test_passed(48) = iostat == 0_I4P .and. all(same(plane%values, 10.0_R8P))
call line_field(bad, 'h', line, [0.5_R8P, 0.5_R8P, 0.0_R8P], [7.5_R8P, 7.5_R8P, 0.0_R8P], iostat=iostat, iomsg=iomsg)
if (test_passed(48)) test_passed(48) = iostat == 0_I4P .and. all(abs(line%values - 5.0_R8P) <= 1.0e-14_R8P)

! XH5F v1 multi-rank (with an empty rank, auto ghosts/null_axis, constants, level, units, field alias)
test_passed(49) = check_xh5f_v1_multirank()
! XH5F v1 single shared file (rank == -1)
test_passed(50) = check_xh5f_v1_shared()
! find_step: finds fixture natively (without ls -1) and fails cleanly on missing directory
call find_step('src/tests/mesh/two', STEP_LAST, found_file, found_step, iostat, iomsg)
test_passed(51) = iostat == 0_I4P .and. found_step == 7_I8P .and. &
                  trim(found_file) == 'src/tests/mesh/two-000000007-proc000000.h5'
call find_step('src/tests/mesh/does_not_exist_dir/run', STEP_LAST, found_file, found_step, iostat, iomsg)
test_passed(51) = test_passed(51) .and. iostat /= 0_I4P .and. index(iomsg, 'cannot open directory') > 0

! Step 3.4: curvilinear slicing & line (affine exactness + warped MMS 2nd-order convergence)
test_passed(52) = check_curvilinear_slice()
! Step 3.4: curvilinear metric-Jacobian derivatives (ddx, ddy, ddz, grad, laplacian MMS p >= 1.9)
test_passed(53) = check_curvilinear_ops()
! Step 3.4: windowed compact on_block_window parity with on_block and OverlappingAMR fine-over-coarse priority
test_passed(54) = check_windowed_amr()
! Step 4.2: 3D AMR line-of-sight integration (analytic Gaussian + rank-order bitwise invariance)
test_passed(55) = check_los_3d()
! Step 4.2: even and odd symmetry mirroring on slices and LOS planes
test_passed(56) = check_mirror_parity()
! Step 4.2: script `los AXIS` and `mirror AXIS [even|odd]` parsing & execution
test_passed(57) = check_los_errors()
! Step 7.3: HDFor SWMR live watcher & zero-partial-read probe
test_passed(58) = check_swmr_watcher()

do i = 1_I4P, size(test_passed, kind=I4P)
   if (.not. test_passed(i)) write(output_unit, '(A,I0,A)') 'check ', i, ' failed'
enddo
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(test_passed)
if (.not. all(test_passed)) error stop 'foresight_mesh_test failed'
contains
   elemental function same(a, b) result(yes)
   !< Whether two numbers are the same.
   real(R8P), intent(in) :: a, b !< Numbers.
   logical               :: yes  !< Same.

   yes = abs(a - b) <= 0.0_R8P
   endfunction same

   elemental function linear(x, y, z) result(f)
   !< A linear field.
   real(R8P), intent(in) :: x, y, z !< Point.
   real(R8P)             :: f       !< Value.

   f = 1.0_R8P + 2.0_R8P * x - 3.0_R8P * y + 0.5_R8P * z
   endfunction linear

   subroutine copy_file(from, to)
   !< Copy a file.
   character(len=*), intent(in)  :: from  !< File.
   character(len=*), intent(in)  :: to    !< Copy.
   character(len=:), allocatable :: text  !< Content.
   integer(I4P)                  :: unit  !< Unit.
   integer(I4P)                  :: bytes !< Size.

   open(newunit=unit, file=from, access='stream', form='unformatted', action='read', status='old')
   inquire(unit=unit, size=bytes)
   allocate(character(len=bytes) :: text)
   read(unit) text
   close(unit)
   open(newunit=unit, file=to, access='stream', form='unformatted', action='write', status='replace')
   write(unit) text
   close(unit)
   endsubroutine copy_file

   subroutine delete(file)
   !< Delete a file.
   character(len=*), intent(in) :: file !< File.
   integer(I4P)                 :: unit !< Unit.

   open(newunit=unit, file=file, status='old')
   close(unit, status='delete')
   endsubroutine delete

   subroutine two_levels(m, ghosts, nc)
   !< The two-level mesh: its field `f` linear, `h` the block number, `g` a Gaussian.
   type(mesh_object), intent(inout) :: m            !< Mesh.
   integer(I4P),      intent(in)    :: ghosts       !< Ghost layers on every side.
   integer(I4P),      intent(in)    :: nc           !< Cells of a block along an axis.
   integer(I4P)                     :: layers(2, 3) !< Ghosts.
   integer(I4P)                     :: ib, jb, kb, n !< Counters.
   real(R8P)                        :: d            !< Spacing.
   real(R8P)                        :: corner(3)    !< Corner.
   integer(I4P)                     :: c            !< Child.

   layers = ghosts
   call m%init(15_I4P, ['f', 'h', 'g'], time=0.5_R8P, iteration=7_I8P)
   n = 0_I4P
   do kb = 0_I4P, 1_I4P
      do jb = 0_I4P, 1_I4P
         do ib = 0_I4P, 1_I4P
            corner = 0.5_R8P * [ib, jb, kb]
            if (ib + jb + kb == 0_I4P) then
               d = 0.5_R8P / (2 * nc)
               do c = 0_I4P, 7_I4P
                  n = n + 1_I4P
                  call one_block(m, n, 0.25_R8P * [iand(c, 1_I4P), iand(c / 2_I4P, 1_I4P), c / 4_I4P], d, nc, layers, 1_I4P)
               enddo
            else
               n = n + 1_I4P
               d = 0.5_R8P / nc
               call one_block(m, n, corner, d, nc, layers, 0_I4P)
            endif
         enddo
      enddo
   enddo
   endsubroutine two_levels

   subroutine one_block(m, n, corner, d, nc, layers, level)
   !< Give the block `n` and its fields.
   type(mesh_object), intent(inout) :: m            !< Mesh.
   integer(I4P),      intent(in)    :: n            !< Block.
   real(R8P),         intent(in)    :: corner(3)    !< Corner.
   real(R8P),         intent(in)    :: d            !< Spacing.
   integer(I4P),      intent(in)    :: nc           !< Cells along an axis.
   integer(I4P),      intent(in)    :: layers(2, 3) !< Ghosts.
   integer(I4P),      intent(in)    :: level        !< Level.
   real(R8P), allocatable           :: v(:,:,:)     !< Values.
   character(len=8)                 :: name         !< Name.
   integer(I4P)                     :: s(3)         !< Cells stored.
   integer(I4P)                     :: i, j, k      !< Counters.
   integer(I4P)                     :: ios          !< Status.
   character(len=:), allocatable    :: msg          !< Message.

   write(name, '(A,I0)') 'block', n
   call m%set_block(n, name, corner, [d, d, d], [nc, nc, nc], layers, level, 0_I4P, ios, msg)
   if (ios /= 0_I4P) error stop 'one_block: set_block'
   s = m%blocks(n)%stored()
   allocate(v(s(1), s(2), s(3)))
   do k = 1_I4P, s(3)
      do j = 1_I4P, s(2)
         do i = 1_I4P, s(1)
            v(i, j, k) = linear(m%blocks(n)%center(1_I4P, i), m%blocks(n)%center(2_I4P, j), m%blocks(n)%center(3_I4P, k))
         enddo
      enddo
   enddo
   call m%set_field(n, 'f', v, ios, msg)
   if (ios /= 0_I4P) error stop 'one_block: set_field'
   v = n
   call m%set_field(n, 'h', v, ios, msg)
   if (ios /= 0_I4P) error stop 'one_block: set_field'
   do k = 1_I4P, s(3)
      do j = 1_I4P, s(2)
         do i = 1_I4P, s(1)
            v(i, j, k) = gaussian(m%blocks(n)%center(1_I4P, i), m%blocks(n)%center(2_I4P, j), m%blocks(n)%center(3_I4P, k))
         enddo
      enddo
   enddo
   call m%set_field(n, 'g', v, ios, msg)
   if (ios /= 0_I4P) error stop 'one_block: set_field'
   endsubroutine one_block

   elemental function gaussian(x, y, z) result(f)
   !< A Gaussian.
   real(R8P), intent(in) :: x, y, z !< Point.
   real(R8P)             :: f       !< Value.

   f = exp(-((x - 0.3_R8P)**2 + (y - 0.35_R8P)**2 + (z - 0.3_R8P)**2) / 0.0625_R8P)
   endfunction gaussian

   subroutine stretched(m)
   !< A rectilinear block of faces x = (i / 8)**2, its field `f` linear, 1 ghost layer.
   type(mesh_object), intent(inout) :: m          !< Mesh.
   real(R8P)                        :: x(0:10)    !< Faces.
   real(R8P)                        :: v(10, 10, 10) !< Values.
   integer(I4P)                     :: layers(2, 3) !< Ghosts.
   integer(I4P)                     :: i, j, k    !< Counters.
   integer(I4P)                     :: ios        !< Status.
   character(len=:), allocatable    :: msg        !< Message.

   do i = 0_I4P, 10_I4P
      x(i) = sign((real(i - 1_I4P, R8P) / 8.0_R8P)**2, real(i - 1_I4P, R8P))
   enddo
   layers = 1_I4P
   call m%init(1_I4P, ['f'])
   call m%set_rectilinear(1_I4P, 's', x, x, x, layers, iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) error stop 'stretched: set_rectilinear'
   do k = 1_I4P, 10_I4P
      do j = 1_I4P, 10_I4P
         do i = 1_I4P, 10_I4P
            v(i, j, k) = linear(m%blocks(1)%center(1_I4P, i), m%blocks(1)%center(2_I4P, j), m%blocks(1)%center(3_I4P, k))
         enddo
      enddo
   enddo
   call m%set_field(1_I4P, 'f', v, ios, msg)
   if (ios /= 0_I4P) error stop 'stretched: set_field'
   endsubroutine stretched

   function slice_error(m, field, normal, position, points, norm) result(error)
   !< The largest error of a slice of `f` (linear) or `g` (a Gaussian), 1 if a point has no value; the mean square root
   !< one with `norm`.
   type(mesh_object), intent(in)           :: m        !< Mesh.
   character(len=*),  intent(in)           :: field    !< Field.
   integer(I4P),      intent(in)           :: normal   !< Axis normal to the slice.
   real(R8P),         intent(in)           :: position !< Position.
   integer(I4P),      intent(in), optional :: points   !< Most points.
   logical,           intent(in), optional :: norm     !< Root mean square.
   real(R8P)                               :: error    !< Error.
   type(mesh_plane)                        :: s        !< Slice.
   real(R8P), allocatable                  :: a(:), b(:) !< Coordinates.
   real(R8P)                               :: p(3)     !< A point.
   real(R8P)                               :: e, total !< Errors.
   integer(I4P)                            :: ios      !< Status.
   character(len=:), allocatable           :: msg      !< Message.
   integer(I4P)                            :: i, j     !< Counters.

   error = 1.0_R8P
   call slice_field(m, field, s, normal, position, points, ios, msg)
   if (ios /= 0_I4P) then
      write(output_unit, '(A)') 'slice_error: '//msg
      return
   endif
   if (any(ieee_is_nan(s%values))) return
   a = s%x(1_I4P)
   b = s%x(2_I4P)
   error = 0.0_R8P
   total = 0.0_R8P
   p(normal) = position
   do j = 1_I4P, s%n(2)
      do i = 1_I4P, s%n(1)
         p(s%axes(1)) = a(i)
         p(s%axes(2)) = b(j)
         if (field == 'f') then
            e = abs(s%values(i, j) - linear(p(1), p(2), p(3)))
         else
            e = abs(s%values(i, j) - gaussian(p(1), p(2), p(3)))
         endif
         error = max(error, e)
         total = total + e**2
      enddo
   enddo
   if (present(norm)) error = sqrt(total / real(s%n(1) * s%n(2), R8P))
   endfunction slice_error
   function operator_error(m, text, ghosts) result(error)
   !< The largest error in the interiors of an operator on the quadratic field `quad` = x**2 - 2 y**2 + 3 x y + z**2 + y z
   !< of the two-level mesh, compiled in `field`; 1 if a value is missing.
   type(mesh_object), intent(inout) :: m            !< Mesh, built here.
   character(len=*),  intent(in)    :: text         !< Field.
   integer(I4P),      intent(in)    :: ghosts       !< Ghost layers.
   real(R8P)                        :: error        !< Error.
   real(R8P), allocatable           :: w(:,:,:)     !< Values.
   integer(I4P)                     :: deep(2, 3)   !< Ghost layers left.
   integer(I4P)                     :: cells(2, 3)  !< Cells wanted.
   real(R8P)                        :: x, y, z, e, dx, dy, dz !< Point, exact values.
   integer(I4P)                     :: ios          !< Status.
   character(len=:), allocatable    :: msg          !< Message.
   integer(I4P)                     :: b, i, j, k, l !< Counters.

   error = 1.0_R8P
   call two_levels(m, ghosts, NC)
   m%field_names(3) = 'quad'
   do b = 1_I4P, size(m%blocks, kind=I4P)
      do k = 1_I4P, size(m%blocks(b)%fields(3)%v, 3, kind=I4P)
         do j = 1_I4P, size(m%blocks(b)%fields(3)%v, 2, kind=I4P)
            do i = 1_I4P, size(m%blocks(b)%fields(3)%v, 1, kind=I4P)
               x = m%blocks(b)%center(1_I4P, i)
               y = m%blocks(b)%center(2_I4P, j)
               z = m%blocks(b)%center(3_I4P, k)
               m%blocks(b)%fields(3)%v(i, j, k) = x**2 - 2.0_R8P * y**2 + 3.0_R8P * x * y + z**2 + y * z
            enddo
         enddo
      enddo
   enddo
   call field%compile(text, m, ios, msg)
   if (ios /= 0_I4P) then
      write(output_unit, '(A)') 'operator_error: '//msg
      return
   endif
   error = 0.0_R8P
   l = ghosts
   do b = 1_I4P, size(m%blocks, kind=I4P)
      cells(1, :) = 1_I4P
      cells(2, :) = m%blocks(b)%stored()
      call field%on_block(m, b, cells, w, deep, ios, msg)
      if (ios /= 0_I4P) error stop 'operator_error: on_block'
      do k = l + 1_I4P, l + NC
         do j = l + 1_I4P, l + NC
            do i = l + 1_I4P, l + NC
               x = m%blocks(b)%center(1_I4P, i)
               y = m%blocks(b)%center(2_I4P, j)
               z = m%blocks(b)%center(3_I4P, k)
               dx = 2.0_R8P * x + 3.0_R8P * y
               dy = -4.0_R8P * y + 3.0_R8P * x + z
               dz = 2.0_R8P * z + y
               select case (text(1:4))
               case ('ddx(')
                  e = merge(6.0_R8P, dx, index(text, 'ddy') > 0)
               case ('ddy(')
                  e = dy
               case ('ddz(')
                  e = dz
               case ('grad')
                  e = sqrt(dx**2 + dy**2 + dz**2)
               case default
                  e = 0.0_R8P
               endselect
               if (ieee_is_nan(w(i, j, k))) then
                  error = 1.0_R8P
               else
                  error = max(error, abs(w(i, j, k) - e))
               endif
            enddo
         enddo
      enddo
   enddo
   endfunction operator_error

   function same_mesh(a, b) result(yes)
   !< Whether the blocks of `a` are those of `b`, found by their corners.
   type(mesh_object), intent(in) :: a, b  !< Meshes.
   logical                       :: yes   !< Same.
   integer(I4P)                  :: p, q  !< Counters.
   logical                       :: found !< The block is there.

   yes = size(a%blocks) == size(b%blocks)
   if (.not. yes) return
   do p = 1_I4P, size(a%blocks, kind=I4P)
      found = .false.
      do q = 1_I4P, size(b%blocks, kind=I4P)
         if (.not. all(same(a%blocks(p)%lo, b%blocks(q)%lo))) cycle
         found = all(same(a%blocks(p)%spacing, b%blocks(q)%spacing)) .and. all(same(a%blocks(p)%hi, b%blocks(q)%hi)) &
                 .and. all(a%blocks(p)%cells == b%blocks(q)%cells) .and. all(a%blocks(p)%ghosts == b%blocks(q)%ghosts)
      enddo
      yes = yes .and. found
   enddo
   endfunction same_mesh

   function fixture_values(m) result(yes)
   !< Whether the fields read are those make_fixtures.py wrote: `f` the linear field, `h` a hash of the block and the
   !< cell, ghosts included.
   type(mesh_object), intent(in) :: m       !< Mesh.
   logical                       :: yes     !< They are.
   integer(I4P)                  :: n       !< Number of a block, from its name.
   integer(I4P)                  :: b, i, j, k, f, h !< Counters.
   real(R8P)                     :: v       !< Value.

   yes = .true.
   f = m%field_index('f')
   h = m%field_index('h')
   do b = 1_I4P, size(m%blocks, kind=I4P)
      read(m%blocks(b)%name(7:15), *) n
      do k = 1_I4P, 8_I4P
         do j = 1_I4P, 8_I4P
            do i = 1_I4P, 8_I4P
               v = linear(m%blocks(b)%center(1_I4P, i), m%blocks(b)%center(2_I4P, j), m%blocks(b)%center(3_I4P, k))
               yes = yes .and. same(m%blocks(b)%fields(f)%v(i, j, k), v)
               v = real(modulo(n * 7919_I4P + i * 31_I4P + j * 17_I4P + k * 13_I4P, 1009_I4P), R8P) * 0.1_R8P
               yes = yes .and. same(m%blocks(b)%fields(h)%v(i, j, k), v)
            enddo
         enddo
      enddo
   enddo
   endfunction fixture_values

   function check_xh5f_v1_multirank() result(yes)
   !< Write a 3-rank XH5F v1 checkpoint (rank 0: 1 block with alias, rank 1: empty, rank 2: 1 block),
   !< open without giving ghosts or null_axis, and verify metadata, constants, levels, units, and values.
   logical                       :: yes
   type(hdf5_file)               :: h5
   type(hdf5_error)              :: err
   type(xh5f_object)             :: ckpt
   type(mesh_object)             :: m
   real(R8P)                     :: a(6, 6, 3)
   integer(I4P)                  :: ios
   character(len=:), allocatable :: msg
   logical                       :: want(2)
   integer(I4P)                  :: fidx, ic, jc, kc

   yes = .false.
   block
      character(len=*), parameter :: P0 = 'foresight_v1-000000012-proc000000.h5'
      character(len=*), parameter :: P1 = 'foresight_v1-000000012-proc000001.h5'
      character(len=*), parameter :: P2 = 'foresight_v1-000000012-proc000002.h5'
      integer(I4P) :: g_arr(2, 3, 1)
      real(R8P)    :: o_arr(3, 1), d_arr(3, 1)
      integer(I8P) :: c_arr(3, 1)

      g_arr = 1_I4P
      c_arr(:, 1) = [6_I8P, 6_I8P, 3_I8P]
      d_arr(:, 1) = [0.25_R8P, 0.25_R8P, 1.0_R8P]

      ! Rank 0: block b0 on [0, 1] x [0, 1] with field rho stored under alias dataset 'alt_rho'
      call h5%create(P0, err)
      if (err%failed()) return
      call h5%write('/xh5f/version', 1_I4P, err)
      call h5%write('/xh5f/time', 2.5_R8P, err)
      call h5%write('/xh5f/time_iteration', 12_I8P, err)
      call h5%write('/xh5f/rank', 0_I4P, err)
      call h5%write('/xh5f/ranks', 3_I4P, err)
      call h5%write('/xh5f/null_axes', [0_I4P, 0_I4P, 1_I4P], err)
      call h5%write('/xh5f/constants/name', [character(len=8) :: 'gamma', 'R'], err)
      call h5%write('/xh5f/constants/value', [1.4_R8P, 287.0_R8P], err)
      call h5%write('/xh5f/fields/name', [character(len=8) :: 'rho'], err)
      call h5%write('/xh5f/fields/center', [character(len=8) :: 'Cell'], err)
      call h5%write('/xh5f/fields/components', [1_I4P], err)
      call h5%write('/xh5f/fields/unit', [character(len=8) :: 'kg/m3'], err)
      call h5%write('/xh5f/fields/alias/block', [character(len=8) :: 'b0'], err)
      call h5%write('/xh5f/fields/alias/field', [character(len=8) :: 'rho'], err)
      call h5%write('/xh5f/fields/alias/dataset', [character(len=12) :: 'alt_rho'], err)
      o_arr(:, 1) = [-0.25_R8P, -0.25_R8P, -1.0_R8P]
      call h5%write('/xh5f/blocks/name', [character(len=8) :: 'b0'], err)
      call h5%write('/xh5f/blocks/kind', [BLOCK_UNIFORM], err)
      call h5%write('/xh5f/blocks/level', [2_I4P], err)
      call h5%write('/xh5f/blocks/cells', c_arr, err)
      call h5%write('/xh5f/blocks/ghosts', g_arr, err)
      call h5%write('/xh5f/blocks/origin', o_arr, err)
      call h5%write('/xh5f/blocks/spacing', d_arr, err)
      do kc = 1_I4P, 3_I4P
         do jc = 1_I4P, 6_I4P
            do ic = 1_I4P, 6_I4P
               a(ic, jc, kc) = real(ic + 10_I4P * jc + 100_I4P * kc, R8P)
            enddo
         enddo
      enddo
      call h5%write('/alt_rho', a, err)
      call h5%close(err)
      if (err%failed()) return

      ! Rank 1: empty (no blocks on this rank)
      call h5%create(P1, err)
      if (err%failed()) return
      call h5%write('/xh5f/version', 1_I4P, err)
      call h5%write('/xh5f/time', 2.5_R8P, err)
      call h5%write('/xh5f/time_iteration', 12_I8P, err)
      call h5%write('/xh5f/rank', 1_I4P, err)
      call h5%write('/xh5f/ranks', 3_I4P, err)
      call h5%write('/xh5f/null_axes', [0_I4P, 0_I4P, 1_I4P], err)
      call h5%close(err)
      if (err%failed()) return

      ! Rank 2: block b1 on [1, 2] x [0, 1]
      call h5%create(P2, err)
      if (err%failed()) return
      call h5%write('/xh5f/version', 1_I4P, err)
      call h5%write('/xh5f/time', 2.5_R8P, err)
      call h5%write('/xh5f/time_iteration', 12_I8P, err)
      call h5%write('/xh5f/rank', 2_I4P, err)
      call h5%write('/xh5f/ranks', 3_I4P, err)
      call h5%write('/xh5f/null_axes', [0_I4P, 0_I4P, 1_I4P], err)
      o_arr(:, 1) = [0.75_R8P, -0.25_R8P, -1.0_R8P]
      call h5%write('/xh5f/blocks/name', [character(len=8) :: 'b1'], err)
      call h5%write('/xh5f/blocks/kind', [BLOCK_UNIFORM], err)
      call h5%write('/xh5f/blocks/level', [3_I4P], err)
      call h5%write('/xh5f/blocks/cells', c_arr, err)
      call h5%write('/xh5f/blocks/ghosts', g_arr, err)
      call h5%write('/xh5f/blocks/origin', o_arr, err)
      call h5%write('/xh5f/blocks/spacing', d_arr, err)
      call h5%write('/b1-rho', 2.0_R8P * a, err)
      call h5%close(err)
      if (err%failed()) return

      ! Open without ghosts or null_axis: XH5F v1 header supplies everything
      call ckpt%open(P0, m, iostat=ios, iomsg=msg)
      if (ios == 0_I4P) then
         want = .true.
         fidx = m%field_index('rho')
         call ckpt%load(m, [fidx], want, ios, msg)
      endif
      if (ios == 0_I4P) then
         yes = size(ckpt%files) == 3 .and. size(m%blocks) == 2 .and. m%iteration == 12_I8P .and. &
               same(m%time, 2.5_R8P) .and. all(m%null_axis .eqv. [.false., .false., .true.]) .and. &
               m%blocks(1)%level == 2_I4P .and. m%blocks(2)%level == 3_I4P .and. &
               trim(m%field_units(1)) == 'kg/m3' .and. size(m%constant_names) == 2 .and. &
               same(m%constant_values(1), 1.4_R8P) .and. all(same(m%blocks(1)%fields(1)%v, a)) .and. &
               all(same(m%blocks(2)%fields(1)%v, 2.0_R8P * a))
      else
         write(output_unit, '(A)') 'check_xh5f_v1_multirank: '//msg
      endif
      call delete(P0)
      call delete(P1)
      call delete(P2)
   endblock
   endfunction check_xh5f_v1_multirank

   function check_xh5f_v1_shared() result(yes)
   !< Write a single shared XH5F v1 file (rank == -1) with 2 blocks and verify automatic open & load.
   logical                       :: yes
   type(hdf5_file)               :: h5
   type(hdf5_error)              :: err
   type(xh5f_object)             :: ckpt
   type(mesh_object)             :: m
   real(R8P)                     :: a(4, 4, 4)
   integer(I4P)                  :: ios
   character(len=:), allocatable :: msg
   logical                       :: want(2)
   integer(I4P)                  :: g_arr(2, 3, 2)
   real(R8P)                     :: o_arr(3, 2), d_arr(3, 2)
   integer(I8P)                  :: c_arr(3, 2)
   character(len=*), parameter   :: PS = 'foresight_v1_shared.h5'

   yes = .false.
   g_arr = 0_I4P
   c_arr = 4_I8P
   d_arr = 0.25_R8P
   o_arr(:, 1) = [0.0_R8P, 0.0_R8P, 0.0_R8P]
   o_arr(:, 2) = [1.0_R8P, 0.0_R8P, 0.0_R8P]
   a = 3.25_R8P

   call h5%create(PS, err)
   if (err%failed()) return
   call h5%write('/xh5f/version', 1_I4P, err)
   call h5%write('/xh5f/time', 1.0_R8P, err)
   call h5%write('/xh5f/time_iteration', 5_I8P, err)
   call h5%write('/xh5f/rank', -1_I4P, err)
   call h5%write('/xh5f/ranks', 4_I4P, err)
   call h5%write('/xh5f/null_axes', [0_I4P, 0_I4P, 0_I4P], err)
   call h5%write('/xh5f/fields/name', [character(len=4) :: 'p'], err)
   call h5%write('/xh5f/blocks/name', [character(len=4) :: 's0', 's1'], err)
   call h5%write('/xh5f/blocks/kind', [BLOCK_UNIFORM, BLOCK_UNIFORM], err)
   call h5%write('/xh5f/blocks/level', [0_I4P, 0_I4P], err)
   call h5%write('/xh5f/blocks/cells', c_arr, err)
   call h5%write('/xh5f/blocks/ghosts', g_arr, err)
   call h5%write('/xh5f/blocks/origin', o_arr, err)
   call h5%write('/xh5f/blocks/spacing', d_arr, err)
   call h5%write('/s0-p', a, err)
   call h5%write('/s1-p', 2.0_R8P * a, err)
   call h5%close(err)
   if (err%failed()) return

   call ckpt%open(PS, m, iostat=ios, iomsg=msg)
   if (ios == 0_I4P) then
      want = .true.
      call ckpt%load(m, [1_I4P], want, ios, msg)
   endif
   if (ios == 0_I4P) then
      yes = size(ckpt%files) == 1 .and. size(m%blocks) == 2 .and. m%iteration == 5_I8P .and. &
            same(m%time, 1.0_R8P) .and. all(same(m%blocks(1)%fields(1)%v, a)) .and. &
            all(same(m%blocks(2)%fields(1)%v, 2.0_R8P * a))
   else
      write(output_unit, '(A)') 'check_xh5f_v1_shared: '//msg
   endif
   call delete(PS)
   endfunction check_xh5f_v1_shared

   subroutine build_curvilinear(m, nc_blk, ng_blk, warped)
   !< Build a 3D curvilinear block (affine-sheared if .not. warped, smoothly warped otherwise) with fields f, g, phi.
   type(mesh_object), intent(out) :: m
   integer(I4P),      intent(in)  :: nc_blk, ng_blk
   logical,           intent(in)  :: warped
   real(R8P), parameter           :: PI = acos(-1.0_R8P)
   real(R8P), allocatable         :: xyz(:,:,:,:), fv(:,:,:), gv(:,:,:), pv(:,:,:)
   real(R8P)                      :: xi, eta, zeta, p(3), r2
   integer(I4P)                   :: nt, i, j, k, gh(2, 3), ios
   character(len=:), allocatable  :: msg

   nt = nc_blk + 2_I4P * ng_blk
   allocate(xyz(3, nt + 1, nt + 1, nt + 1), fv(nt, nt, nt), gv(nt, nt, nt), pv(nt, nt, nt))
   do k = 1_I4P, nt + 1_I4P
      zeta = real(k - 1_I4P - ng_blk, R8P) / real(nc_blk, R8P)
      do j = 1_I4P, nt + 1_I4P
         eta = real(j - 1_I4P - ng_blk, R8P) / real(nc_blk, R8P)
         do i = 1_I4P, nt + 1_I4P
            xi = real(i - 1_I4P - ng_blk, R8P) / real(nc_blk, R8P)
            if (warped) then
               xyz(1, i, j, k) = xi   + 0.08_R8P * sin(PI * eta) * cos(0.5_R8P * PI * zeta)
               xyz(2, i, j, k) = eta  + 0.07_R8P * sin(PI * xi)  * (1.0_R8P - 0.25_R8P * zeta)
               xyz(3, i, j, k) = zeta + 0.06_R8P * sin(PI * xi)  * sin(PI * eta)
            else
               xyz(1, i, j, k) = xi   + 0.20_R8P * eta + 0.10_R8P * zeta
               xyz(2, i, j, k) = eta  + 0.15_R8P * zeta
               xyz(3, i, j, k) = zeta + 0.10_R8P * xi
            endif
         enddo
      enddo
   enddo
   gh = ng_blk
   call m%init(1_I4P, ['f  ', 'g  ', 'phi'])
   call m%set_curvilinear(1_I4P, 'curv', [nc_blk, nc_blk, nc_blk], xyz, ghosts=gh, iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) error stop 'build_curvilinear: set_curvilinear failed'
   do k = 1_I4P, nt
      do j = 1_I4P, nt
         do i = 1_I4P, nt
            p = m%blocks(1)%cell_center(i, j, k)
            fv(i, j, k) = linear(p(1), p(2), p(3))
            r2 = (p(1) - 0.5_R8P)**2 + (p(2) - 0.5_R8P)**2 + (p(3) - 0.5_R8P)**2
            gv(i, j, k) = exp(-r2 / 0.12_R8P)
            pv(i, j, k) = sin(1.2_R8P * p(1) + 0.7_R8P * p(2)) * cos(0.9_R8P * p(3) + 0.4_R8P * p(1))
         enddo
      enddo
   enddo
   call m%set_field(1_I4P, 'f', fv, ios, msg)
   call m%set_field(1_I4P, 'g', gv, ios, msg)
   call m%set_field(1_I4P, 'phi', pv, ios, msg)
   endsubroutine build_curvilinear

   function check_curvilinear_slice() result(yes)
   !< Verify curvilinear slicing and line sampling: exact on affine linear field, 2nd-order MMS on warped Gaussian.
   logical                       :: yes
   type(mesh_object)             :: m
   type(mesh_plane)              :: pl
   type(mesh_line)               :: ln
   real(R8P)                     :: err_lin, err_line, e_s(2), e_l(2), ord_s, ord_l, p(3), exact_v, s2, n2
   real(R8P), allocatable        :: xs(:), ys(:)
   integer(I4P)                  :: r, i, j, cnt, ios
   character(len=:), allocatable :: msg

   yes = .false.
   call build_curvilinear(m, 8_I4P, 2_I4P, warped=.false.)
   call slice_field(m, 'f', pl, 3_I4P, 0.5_R8P, 25_I4P, ios, msg)
   if (ios /= 0_I4P) return
   xs = pl%x(1_I4P) ; ys = pl%x(2_I4P)
   err_lin = 0.0_R8P ; cnt = 0_I4P
   do j = 1_I4P, pl%n(2)
      do i = 1_I4P, pl%n(1)
         if (.not. ieee_is_nan(pl%values(i, j))) then
            cnt = cnt + 1_I4P
            err_lin = max(err_lin, abs(pl%values(i, j) - linear(xs(i), ys(j), 0.5_R8P)))
         endif
      enddo
   enddo
   call line_field(m, 'f', ln, [0.35_R8P, 0.35_R8P, 0.35_R8P], [0.85_R8P, 0.75_R8P, 0.75_R8P], 21_I4P, ios, msg)
   if (ios /= 0_I4P) return
   err_line = 0.0_R8P
   do i = 1_I4P, ln%n
      if (ieee_is_nan(ln%values(i))) return
      err_line = max(err_line, abs(ln%values(i) - linear(ln%p(1, i), ln%p(2, i), ln%p(3, i))))
   enddo

   ! Smoothly warped 3D curvilinear grid: 2nd-order convergence on Gaussian slice & line
   do r = 1_I4P, 2_I4P
      call build_curvilinear(m, 12_I4P * r, 2_I4P, warped=.true.)
      call slice_field(m, 'g', pl, 3_I4P, 0.5_R8P, 25_I4P, ios, msg)
      if (ios /= 0_I4P) return
      xs = pl%x(1_I4P) ; ys = pl%x(2_I4P)
      s2 = 0.0_R8P ; n2 = 0.0_R8P
      do j = 1_I4P, pl%n(2)
         do i = 1_I4P, pl%n(1)
            if (.not. ieee_is_nan(pl%values(i, j)) .and. &
                xs(i) >= 0.15_R8P .and. xs(i) <= 0.85_R8P .and. ys(j) >= 0.15_R8P .and. ys(j) <= 0.85_R8P) then
               p = [xs(i), ys(j), 0.5_R8P]
               exact_v = exp(-((p(1) - 0.5_R8P)**2 + (p(2) - 0.5_R8P)**2 + (p(3) - 0.5_R8P)**2) / 0.12_R8P)
               s2 = s2 + (pl%values(i, j) - exact_v)**2
               n2 = n2 + exact_v**2
            endif
         enddo
      enddo
      e_s(r) = sqrt(s2 / max(n2, 1.0e-30_R8P))

      call line_field(m, 'g', ln, [0.25_R8P, 0.25_R8P, 0.25_R8P], [0.80_R8P, 0.75_R8P, 0.75_R8P], 21_I4P, ios, msg)
      if (ios /= 0_I4P) return
      s2 = 0.0_R8P ; n2 = 0.0_R8P
      do i = 1_I4P, ln%n
         p = ln%p(:, i)
         exact_v = exp(-((p(1) - 0.5_R8P)**2 + (p(2) - 0.5_R8P)**2 + (p(3) - 0.5_R8P)**2) / 0.12_R8P)
         s2 = s2 + (ln%values(i) - exact_v)**2
         n2 = n2 + exact_v**2
      enddo
      e_l(r) = sqrt(s2 / max(n2, 1.0e-30_R8P))
   enddo
   ord_s = log(e_s(1) / e_s(2)) / log(2.0_R8P)
   ord_l = log(e_l(1) / e_l(2)) / log(2.0_R8P)
   write(output_unit, '(A,I0,2ES10.2,2F6.3)') 'curvilinear slice (cnt, lin, line, ord_s, ord_l): ', &
                                             cnt, err_lin, err_line, ord_s, ord_l
   yes = cnt >= 40_I4P .and. err_lin <= 1.0e-11_R8P .and. err_line <= 1.0e-11_R8P .and. &
         ord_s >= 1.9_R8P .and. ord_l >= 1.9_R8P
   endfunction check_curvilinear_slice

   function check_curvilinear_ops() result(yes)
   !< Verify 2nd-order MMS convergence (p >= 1.9) of ddx, ddy, ddz, grad, and laplacian on a warped 3D curvilinear grid.
   logical                       :: yes
   character(len=16), parameter  :: OPS(5) = [character(len=16) :: 'ddx(phi)', 'ddy(phi)', 'ddz(phi)', &
                                              'grad(phi)', 'laplacian(phi)']
   type(mesh_object)             :: m
   type(field_expression)        :: fe
   real(R8P), allocatable        :: w(:,:,:)
   integer(I4P)                  :: lay(2, 3), win(2, 3), r, op_i, i, j, k, nc_blk, ios
   real(R8P)                     :: errs(2, 5), ord(5), p(3), s2, n2, ex
   real(R8P)                     :: a, b, sa, ca, sb, cb, fx, fy, fz, fxx, fyy, fzz
   character(len=:), allocatable :: msg

   yes = .false.
   do r = 1_I4P, 2_I4P
      nc_blk = 10_I4P * r
      call build_curvilinear(m, nc_blk, 2_I4P, warped=.true.)
      win(1, :) = 3_I4P
      win(2, :) = 2_I4P + nc_blk
      do op_i = 1_I4P, 5_I4P
         call fe%compile(trim(OPS(op_i)), m, ios, msg)
         if (ios /= 0_I4P) return
         call fe%on_block(m, 1_I4P, win, w, lay, ios, msg)
         if (ios /= 0_I4P) return
         s2 = 0.0_R8P ; n2 = 0.0_R8P
         do k = 3_I4P, 2_I4P + nc_blk
            do j = 3_I4P, 2_I4P + nc_blk
               do i = 3_I4P, 2_I4P + nc_blk
                  p = m%blocks(1)%cell_center(i, j, k)
                  a = 1.2_R8P * p(1) + 0.7_R8P * p(2)
                  b = 0.9_R8P * p(3) + 0.4_R8P * p(1)
                  sa = sin(a) ; ca = cos(a) ; sb = sin(b) ; cb = cos(b)
                  fx = 1.2_R8P * ca * cb - 0.4_R8P * sa * sb
                  fy = 0.7_R8P * ca * cb
                  fz = -0.9_R8P * sa * sb
                  fxx = -(1.2_R8P**2 + 0.4_R8P**2) * sa * cb - 2.0_R8P * 1.2_R8P * 0.4_R8P * ca * sb
                  fyy = -(0.7_R8P**2) * sa * cb
                  fzz = -(0.9_R8P**2) * sa * cb
                  select case (op_i)
                  case (1_I4P) ; ex = fx
                  case (2_I4P) ; ex = fy
                  case (3_I4P) ; ex = fz
                  case (4_I4P) ; ex = sqrt(fx*fx + fy*fy + fz*fz)
                  case (5_I4P) ; ex = fxx + fyy + fzz
                  endselect
                  if (ieee_is_nan(w(i, j, k))) return
                  s2 = s2 + (w(i, j, k) - ex)**2
                  n2 = n2 + ex**2
               enddo
            enddo
         enddo
         errs(r, op_i) = sqrt(s2 / max(n2, 1.0e-30_R8P))
      enddo
   enddo
   ord = log(errs(1, :) / errs(2, :)) / log(2.0_R8P)
   write(output_unit, '(A,5F6.3)') 'curvilinear ops MMS order (ddx,ddy,ddz,grad,lap): ', ord
   yes = all(ord >= 1.9_R8P)
   endfunction check_curvilinear_ops

   function check_windowed_amr() result(yes)
   !< Verify compact on_block_window bitwise parity with on_block (small memory footprint) and fine-over-coarse AMR order.
   logical                       :: yes
   type(mesh_object)             :: m
   type(field_expression)        :: fe
   type(mesh_plane)              :: pl
   real(R8P), allocatable        :: vf(:,:,:), vw(:,:,:), a(:,:,:)
   integer(I4P)                  :: lay_f(2, 3), lay_w(2, 3), win(2, 3), v_lo(3), gh(2, 3), ios, i, j, k
   real(R8P)                     :: x, y, z, r2
   character(len=:), allocatable :: msg

   yes = .false.
   call m%init(1_I4P, ['r ', 'ru', 'rv', 'rw', 'rE'])
   call m%set_constant('gamma', 1.4_R8P)
   gh = 2_I4P
   call m%set_block(1_I4P, 'b0', [0.0_R8P, 0.0_R8P, 0.0_R8P], [0.05_R8P, 0.05_R8P, 0.05_R8P], &
                    [20_I4P, 20_I4P, 20_I4P], gh, iostat=ios, iomsg=msg)
   allocate(a(24, 24, 24))
   do k = 1_I4P, 24_I4P
      z = m%blocks(1)%center(3_I4P, k)
      do j = 1_I4P, 24_I4P
         y = m%blocks(1)%center(2_I4P, j)
         do i = 1_I4P, 24_I4P
            x = m%blocks(1)%center(1_I4P, i)
            r2 = (x - 0.5_R8P)**2 + (y - 0.5_R8P)**2 + (z - 0.5_R8P)**2
            a(i, j, k) = 1.0_R8P + 0.4_R8P * exp(-r2 / 0.08_R8P)
         enddo
      enddo
   enddo
   call m%set_field(1_I4P, 'r', a, ios, msg)
   call m%set_field(1_I4P, 'ru', 1.5_R8P * a, ios, msg)
   call m%set_field(1_I4P, 'rv', 0.2_R8P * a, ios, msg)
   call m%set_field(1_I4P, 'rw', -0.1_R8P * a, ios, msg)
   call m%set_field(1_I4P, 'rE', 3.5_R8P * a, ios, msg)

   call fe%compile('grad((gamma-1)*(rE-0.5*(ru**2+rv**2+rw**2)/r))', m, ios, msg)
   if (ios /= 0_I4P) return
   win(:, 1) = [1_I4P, 24_I4P]
   win(:, 2) = [1_I4P, 24_I4P]
   win(:, 3) = [11_I4P, 12_I4P]
   call fe%on_block(m, 1_I4P, win, vf, lay_f, ios, msg)
   if (ios /= 0_I4P) return
   call fe%on_block_window(m, 1_I4P, win, vw, v_lo, lay_w, ios, msg)
   if (ios /= 0_I4P) return
   if (.not. all(shape(vw) == [24, 24, 2])) return
   if (.not. all(v_lo == [1_I4P, 1_I4P, 11_I4P])) return
   if (maxval(abs(vw(2:23, 2:23, :) - vf(2:23, 2:23, 11:12))) > 1.0e-15_R8P) return

   ! OverlappingAMR priority: block 1 is fine (value 2), block 2 is coarse covering same domain (value 1) -> fine wins
   call m%init(2_I4P, ['f'])
   call m%set_block(1_I4P, 'fine',   [0.25_R8P, 0.25_R8P, 0.0_R8P], [0.0625_R8P, 0.0625_R8P, 0.125_R8P], &
                    [8_I4P, 8_I4P, 4_I4P], level=1_I4P, iostat=ios, iomsg=msg)
   call m%set_block(2_I4P, 'coarse', [0.0_R8P,  0.0_R8P,  0.0_R8P], [0.125_R8P,  0.125_R8P,  0.125_R8P], &
                    [8_I4P, 8_I4P, 4_I4P], level=0_I4P, iostat=ios, iomsg=msg)
   call m%set_field(1_I4P, 'f', spread(spread(spread(2.0_R8P, 1, 8), 2, 8), 3, 4), ios, msg)
   call m%set_field(2_I4P, 'f', spread(spread(spread(1.0_R8P, 1, 8), 2, 8), 3, 4), ios, msg)
   call slice_field(m, 'f', pl, 3_I4P, 0.25_R8P, 16_I4P, ios, msg)
   if (ios /= 0_I4P) return
   ! Center (0.5, 0.5) must be 2.0 (fine), corner (0.1, 0.1) must be 1.0 (coarse)
   yes = abs(pl%values(8, 8) - 2.0_R8P) <= 1.0e-12_R8P .and. abs(pl%values(2, 2) - 1.0_R8P) <= 1.0e-12_R8P
   endfunction check_windowed_amr

   function check_los_3d() result(yes)
   !< Verify 3D AMR line-of-sight integration on a 2-level Gaussian: exact analytic integral + bitwise block-order invariance.
   logical                       :: yes
   type(mesh_object)             :: m1, m2
   type(mesh_plane)              :: p1, p2, plap
   integer(I4P)                  :: nb, b, ios, i, j, k
   real(R8P), allocatable        :: xs(:), ys(:)
   real(R8P)                     :: s2, n2, ex_v, err_g, err_ord, z_int, x, y
   real(R8P), parameter          :: SQRT_PI = sqrt(acos(-1.0_R8P))
   character(len=:), allocatable :: msg

   yes = .false.
   call two_levels(m1, NG, 8_I4P)
   ! Build m2 with exact same 15 blocks in REVERSED order (simulating different MPI rank decomposition)
   nb = size(m1%blocks, kind=I4P)
   call m2%init(nb, ['f', 'h', 'g'])
   do b = 1_I4P, nb
      associate(sb => m1%blocks(nb - b + 1_I4P))
         call m2%set_block(b, trim(sb%name), sb%lo, sb%spacing, sb%cells, sb%ghosts, sb%level, iostat=ios, iomsg=msg)
         call m2%set_field(b, 'f', sb%fields(1)%v, ios, msg)
         call m2%set_field(b, 'h', sb%fields(2)%v, ios, msg)
         call m2%set_field(b, 'g', sb%fields(3)%v, ios, msg)
      endassociate
   enddo
   call los_field(m1, 'g', p1, axis=3_I4P, iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) return
   call los_field(m2, 'g', p2, axis=3_I4P, iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) return
   ! Bitwise invariance to block order
   err_ord = maxval(abs(p1%values - p2%values))
   ! Analytic integral of gaussian(x,y,z) = exp(-((x-0.3)^2+(y-0.35)^2+(z-0.3)^2)/0.25^2) over z in [0, 1]:
   z_int = 0.125_R8P * SQRT_PI * (erf(0.7_R8P / 0.25_R8P) + erf(0.3_R8P / 0.25_R8P))
   xs = p1%x(1_I4P) ; ys = p1%x(2_I4P)
   s2 = 0.0_R8P ; n2 = 0.0_R8P
   do j = 1_I4P, p1%n(2)
      y = ys(j)
      do i = 1_I4P, p1%n(1)
         x = xs(i)
         ex_v = exp(-((x - 0.3_R8P)**2 + (y - 0.35_R8P)**2) / 0.0625_R8P) * z_int
         s2 = s2 + (p1%values(i, j) - ex_v)**2
         n2 = n2 + ex_v**2
      enddo
   enddo
   err_g = sqrt(s2 / n2)
   ! Also verify laplacian(g) LOS runs cleanly and matches reversed order bitwise
   call los_field(m1, 'laplacian(g)', plap, axis=3_I4P, iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) return
   call los_field(m2, 'laplacian(g)', p2, axis=3_I4P, iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) return
   err_ord = max(err_ord, maxval(abs(plap%values - p2%values)))
   write(output_unit, '(A,2ES10.2)') '3D AMR LOS Gaussian (rel L2, rank-order diff): ', err_g, err_ord
   yes = err_g <= 1.0e-2_R8P .and. err_ord == 0.0_R8P .and. all(p1%n == 32_I4P)
   endfunction check_los_3d

   function check_mirror_parity() result(yes)
   !< Verify even and odd symmetry mirroring on mesh_plane (extent doubled, exact reflection / negation).
   logical                       :: yes
   type(mesh_object)             :: m
   type(mesh_plane)              :: pe, po
   integer(I4P)                  :: ios, n2
   character(len=:), allocatable :: msg

   yes = .false.
   call two_levels(m, NG, NC)
   call los_field(m, 'f', pe, axis=3_I4P, mirror_axis=2_I4P, mirror_odd=.false., iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) return
   call los_field(m, 'f', po, axis=3_I4P, mirror_axis=2_I4P, mirror_odd=.true., iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) return
   n2 = pe%n(2) / 2_I4P
   yes = pe%n(2) == 32_I4P .and. abs(pe%lo(2) + 1.0_R8P) <= 1.0e-14_R8P .and. &
         maxval(abs(pe%values(:, 1:n2) - pe%values(:, 2*n2:n2+1:-1))) == 0.0_R8P .and. &
         maxval(abs(po%values(:, 1:n2) + po%values(:, 2*n2:n2+1:-1))) == 0.0_R8P
   endfunction check_mirror_parity

   function check_los_errors() result(yes)
   !< Verify error handling on invalid LOS / mirror arguments.
   logical                       :: yes
   type(mesh_object)             :: m
   type(mesh_plane)              :: pl
   integer(I4P)                  :: ios
   character(len=:), allocatable :: msg

   call two_levels(m, NG, NC)
   call los_field(m, 'f', pl, iostat=ios, iomsg=msg)
   yes = ios /= 0_I4P .and. index(msg, 'integration axis') > 0
   call los_field(m, 'f', pl, axis=3_I4P, mirror_axis=3_I4P, iostat=ios, iomsg=msg)
   yes = yes .and. ios /= 0_I4P .and. index(msg, 'not an axis of the plane') > 0
   endfunction check_los_errors

   function check_swmr_watcher() result(yes)
   !< Verify HDFor SWMR live watching (`xh5f_swmr_watcher%open`/`poll` via `h5%refresh`) and zero-partial-read probing.
   logical                       :: yes
   character(len=*), parameter   :: FNAME = 'foresight_mesh_swmr_test.h5'
   character(len=*), parameter   :: TRUNC = 'foresight_mesh_swmr_trunc.h5'
   type(hdf5_file)               :: writer
   type(hdf5_error)              :: err
   type(hdf5_dataset)            :: ds
   type(xh5f_swmr_watcher)       :: watch
   logical                       :: chg, readable
   integer(I8P)                  :: it, fp1(2), fp2(2)
   real(R8P)                     :: tv
   integer(I4P)                  :: ios, step, u
   character(len=:), allocatable :: msg

   yes = .false.
   call writer%create(FNAME, err, swmr=.true.)
   if (err%failed()) return
   call writer%declare('/series', 0_I4P, [4_I8P, 0_I8P], err, max_dims=[4_I8P, HDF5_UNLIMITED])
   call writer%flush(err)
   if (err%failed()) then
      call writer%close(err) ; return
   endif
   ds = writer%dataset('/series', err)

   ! Open concurrent SWMR reader (if compiler permits 2 units on same file; nvfortran skips concurrent in-process open)
   call watch%open(FNAME, ios, msg)
   if (ios == 0_I4P) then
      if (.not. watch%swmr_v3) then
         call watch%close() ; call writer%close(err) ; return
      endif
      call watch%poll(chg, it, tv, ios, msg)
      if (ios /= 0_I4P .or. chg) then
         call watch%close() ; call writer%close(err) ; return
      endif
      do step = 1_I4P, 3_I4P
         call writer%append(ds, [step, step * 2_I4P, step * 3_I4P, step * 4_I4P], err)
         call writer%flush(err)
         if (err%failed()) then
            call watch%close() ; call writer%close(err) ; return
         endif
         call watch%poll(chg, it, tv, ios, msg)
         if (ios /= 0_I4P .or. (.not. chg)) then
            call watch%close() ; call writer%close(err) ; return
         endif
      enddo
      call watch%close()
   else
      do step = 1_I4P, 3_I4P
         call writer%append(ds, [step, step * 2_I4P, step * 3_I4P, step * 4_I4P], err)
         call writer%flush(err)
      enddo
   endif
   call writer%close(err)
   if (err%failed()) return

   ! Closed SWMR file must probe cleanly as readable
   call xh5f_swmr_probe(FNAME, fp1, readable)
   if (.not. readable) return
   call watch%open(FNAME, ios, msg)
   if (ios /= 0_I4P .or. (.not. watch%swmr_v3)) then
      call watch%close() ; return
   endif
   call watch%close()

   ! Truncated half-written HDF5 file must report readable=.false. (zero partial reads)
   open(newunit=u, file=TRUNC, access='stream', form='unformatted', action='write', status='replace')
   write(u) achar(137)//'HDF'//achar(13)//achar(10)//achar(26)//achar(10)//'partial'
   close(u)
   call xh5f_swmr_probe(TRUNC, fp2, readable)
   open(newunit=u, file=FNAME, status='old', iostat=ios)
   if (ios == 0_I4P) close(u, status='delete')
   open(newunit=u, file=TRUNC, status='old', iostat=ios)
   if (ios == 0_I4P) close(u, status='delete')
   yes = (.not. readable)
   endfunction check_swmr_watcher
endprogram foresight_mesh_test
