!< foresight_mesh test: block-structured data in memory, what is refused.
program foresight_mesh_test
!< foresight_mesh test: block-structured data in memory, what is refused.
!<
!< The mesh of the tests: the box [0, 1] x [0, 1] x [0, 1] as 2 x 2 x 2 blocks of 4 x 4 x 4 cells, the one at the origin
!< refined into 8 (15 blocks, two levels), 2 ghost layers on every side.
use, intrinsic :: ieee_arithmetic, only : ieee_is_nan
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight_mesh, only : mesh_object
use penf, only : I4P, I8P, R8P

implicit none
integer(I4P), parameter       :: NG = 2_I4P     !< Ghost layers.
integer(I4P), parameter       :: NC = 4_I4P     !< Cells of a block along an axis.
type(mesh_object)             :: mesh           !< Mesh.
type(mesh_object)             :: bad            !< A mesh with a fault.
integer(I4P)                  :: iostat         !< Status.
character(len=:), allocatable :: iomsg          !< Message.
logical                       :: test_passed(16) !< Per-check outcome.
real(R8P)                     :: q(8, 8, 8)     !< A field.
real(R8P)                     :: lo(3), hi(3)   !< Corners.
integer(I4P)                  :: g(2, 3)        !< Ghosts.
logical                       :: exact          !< Every value as given.
integer(I4P)                  :: b, i, j, k, n  !< Counters.

! a 2-level mesh filled from arrays: centres and values, the ghosts apart
call two_levels(mesh, NG)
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

   subroutine two_levels(m, ghosts)
   !< The two-level mesh, its field `f` linear and its field `h` the block number.
   type(mesh_object), intent(inout) :: m            !< Mesh.
   integer(I4P),      intent(in)    :: ghosts       !< Ghost layers on every side.
   integer(I4P)                     :: layers(2, 3) !< Ghosts.
   integer(I4P)                     :: ib, jb, kb, n !< Counters.
   real(R8P)                        :: d            !< Spacing.
   real(R8P)                        :: corner(3)    !< Corner.
   integer(I4P)                     :: c            !< Child.

   layers = ghosts
   call m%init(15_I4P, ['f', 'h'], time=0.5_R8P, iteration=7_I8P)
   n = 0_I4P
   do kb = 0_I4P, 1_I4P
      do jb = 0_I4P, 1_I4P
         do ib = 0_I4P, 1_I4P
            corner = 0.5_R8P * [ib, jb, kb]
            if (ib + jb + kb == 0_I4P) then
               d = 0.5_R8P / (2 * NC)
               do c = 0_I4P, 7_I4P
                  n = n + 1_I4P
                  call one_block(m, n, 0.25_R8P * [iand(c, 1_I4P), iand(c / 2_I4P, 1_I4P), c / 4_I4P], d, layers, 1_I4P)
               enddo
            else
               n = n + 1_I4P
               d = 0.5_R8P / NC
               call one_block(m, n, corner, d, layers, 0_I4P)
            endif
         enddo
      enddo
   enddo
   endsubroutine two_levels

   subroutine one_block(m, n, corner, d, layers, level)
   !< Give the block `n` and its fields.
   type(mesh_object), intent(inout) :: m            !< Mesh.
   integer(I4P),      intent(in)    :: n            !< Block.
   real(R8P),         intent(in)    :: corner(3)    !< Corner.
   real(R8P),         intent(in)    :: d            !< Spacing.
   integer(I4P),      intent(in)    :: layers(2, 3) !< Ghosts.
   integer(I4P),      intent(in)    :: level        !< Level.
   real(R8P), allocatable           :: v(:,:,:)     !< Values.
   character(len=8)                 :: name         !< Name.
   integer(I4P)                     :: s(3)         !< Cells stored.
   integer(I4P)                     :: i, j, k      !< Counters.
   integer(I4P)                     :: ios          !< Status.
   character(len=:), allocatable    :: msg          !< Message.

   write(name, '(A,I0)') 'block', n
   call m%set_block(n, name, corner, [d, d, d], [NC, NC, NC], layers, level, 0_I4P, ios, msg)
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
   endsubroutine one_block
endprogram foresight_mesh_test
