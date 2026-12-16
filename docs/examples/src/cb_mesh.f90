program cb_mesh
! A field of an AMR mesh, as a solver holds it: blocks of 8 x 8 cells, refined three times around a cylinder.
!run cb_mesh cb_mesh
use foresight, only : figure_object, line_field, mesh_line, mesh_object, I4P, R8P
implicit none
integer(I4P), parameter       :: NC = 8_I4P, LEVELS = 3_I4P  ! cells of a block, refinement levels
real(R8P), parameter          :: PI = acos(-1.0_R8P), A = 0.25_R8P ! radius of the cylinder
type(mesh_object)             :: mesh
type(mesh_line)               :: line
type(figure_object)           :: fig
integer(I4P)                  :: nb, k, iostat
character(len=:), allocatable :: iomsg
real(R8P)                     :: body(2, 91)

!region mesh
! the blocks are counted, then given: here a quadtree, in a solver its own list
nb = 0_I4P
call tree([-1.0_R8P, -1.0_R8P], 2.0_R8P, 0_I4P, give=.false.)
call mesh%init(nb, ['u', 'v'], null_axis=[.false., .false., .true.])
nb = 0_I4P
call tree([-1.0_R8P, -1.0_R8P], 2.0_R8P, 0_I4P, give=.true.)
call mesh%check(iostat, iomsg)
if (iostat /= 0) error stop 'cb_mesh: the mesh is not sound'
!endregion mesh

!region figure
do k = 1, 91
   body(:, k) = A * [cos((k - 1) * PI / 45), sin((k - 1) * PI / 45)]
enddo
call fig%init(width=620_I4P, height=520_I4P)
call fig%set_title('flow past a cylinder, four levels of blocks')
call fig%set_palette('viridis')
call fig%set_cblabel('pressure coefficient')
call fig%set_cbrange(-3._R8P, 1._R8P)                     ! the cells inside the body would stretch it
call fig%set_cbtics(step=1._R8P)
call fig%set_xrange(-1.0_R8P, 1.0_R8P)
call fig%set_yrange(-1.0_R8P, 1.0_R8P)
call fig%mesh_slice(mesh, '1 - (u**2 + v**2)', levels=[-2._R8P, -1._R8P, -0.5_R8P, 0._R8P, 0.5_R8P], body=body, &
                    iostat=iostat, iomsg=iomsg)
call fig%save('cb_mesh.svg')
!endregion figure

!region line
call line_field(mesh, '1 - (u**2 + v**2)', line, [0._R8P, A, 0._R8P], [0._R8P, 1._R8P, 0._R8P], iostat=iostat, iomsg=iomsg)
call fig%init(width=560_I4P, height=320_I4P)
call fig%set_title('above the cylinder')
call fig%set_xlabel('y')
call fig%set_ylabel('pressure coefficient')
call fig%set_key(position='bottom right')
call fig%plot(line%p(2, :), line%values, title='across the levels', with='points', pt=6_I4P)
call fig%plot(line%p(2, :), 1 - (1 + (A / line%p(2, :))**2)**2, title='exact', with='lines')
call fig%save('cb_mesh_line.svg')
!endregion line
contains
   recursive subroutine tree(lo, size, level, give)
   ! Split a square near the cylinder, else count it as a block, or give it.
   real(R8P), intent(in)    :: lo(2), size
   integer(I4P), intent(in) :: level
   logical, intent(in)      :: give
   real(R8P)                :: r
   integer(I4P)             :: c

   r = norm2(lo + 0.5_R8P * size)
   if (level < 2 .or. (level < 2 + LEVELS .and. r < A + 1.2_R8P * size)) then
      do c = 0, 3
         call tree(lo + 0.5_R8P * size * [mod(c, 2), c / 2], 0.5_R8P * size, level + 1_I4P, give)
      enddo
   else
      nb = nb + 1_I4P
      if (give) call give_block(lo, size / NC, level - 2_I4P)
   endif
   endsubroutine tree

!region block
   subroutine give_block(lo, d, level)
   ! Give the block nb and its fields, one ghost layer around its cells.
   real(R8P), intent(in)    :: lo(2), d
   integer(I4P), intent(in) :: level
   real(R8P)                :: u(0:NC+1, 0:NC+1, 1), v(0:NC+1, 0:NC+1, 1), x, y, r2
   integer(I4P)             :: i, j
   character(len=12)        :: name

   do j = 0, NC + 1
      do i = 0, NC + 1
         x = lo(1) + (i - 0.5_R8P) * d
         y = lo(2) + (j - 0.5_R8P) * d
         r2 = max(x**2 + y**2, (0.6_R8P * A)**2)
         u(i, j, 1) = 1 - A**2 * (x**2 - y**2) / r2**2
         v(i, j, 1) = -2 * A**2 * x * y / r2**2
      enddo
   enddo
   write(name, '(A,I0)') 'block', nb
   call mesh%set_block(nb, name, lo=[lo, 0._R8P], spacing=[d, d, 1._R8P], cells=[NC, NC, 1_I4P], &
                       ghosts=reshape([1_I4P, 1_I4P, 1_I4P, 1_I4P, 0_I4P, 0_I4P], [2, 3]), level=level, &
                       iostat=iostat, iomsg=iomsg)
   call mesh%set_field(nb, 'u', u, iostat, iomsg)
   call mesh%set_field(nb, 'v', v, iostat, iomsg)
   endsubroutine give_block
!endregion block
end program cb_mesh
