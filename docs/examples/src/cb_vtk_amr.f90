program cb_vtk_amr
! Write a 2-level 3D OverlappingAMR mesh to VTKHDF, read it back, and slice it.
!run cb_vtk_amr cb_vtk_amr
use foresight, only : figure_object, mesh_object, read_vtk, write_vtk, I4P, R8P
implicit none
type(mesh_object)             :: mesh, loaded
type(figure_object)           :: fig
integer(I4P)                  :: iostat, i, j, k
character(len=:), allocatable :: iomsg
real(R8P)                     :: v0(16, 16, 4), v1(16, 16, 4), x, y, z

!region vtkhdf
call mesh%init(2_I4P, ['rho'])
call mesh%set_block(1_I4P, 'coarse', [0.0_R8P, 0.0_R8P, 0.0_R8P], [0.125_R8P, 0.125_R8P, 0.25_R8P], &
                    [16_I4P, 16_I4P, 4_I4P], level=0_I4P, iostat=iostat, iomsg=iomsg)
call mesh%set_block(2_I4P, 'fine',   [0.5_R8P, 0.5_R8P, 0.25_R8P], [0.0625_R8P, 0.0625_R8P, 0.125_R8P], &
                    [16_I4P, 16_I4P, 4_I4P], level=1_I4P, iostat=iostat, iomsg=iomsg)
do k = 1, 4
   do j = 1, 16
      do i = 1, 16
         x = mesh%blocks(1)%center(1_I4P, i) ; y = mesh%blocks(1)%center(2_I4P, j) ; z = mesh%blocks(1)%center(3_I4P, k)
         v0(i, j, k) = 1.0_R8P + exp(-((x - 1.0_R8P)**2 + (y - 1.0_R8P)**2) / 0.12_R8P) * (0.8_R8P + 0.4_R8P * z)
         x = mesh%blocks(2)%center(1_I4P, i) ; y = mesh%blocks(2)%center(2_I4P, j) ; z = mesh%blocks(2)%center(3_I4P, k)
         v1(i, j, k) = 1.0_R8P + exp(-((x - 1.0_R8P)**2 + (y - 1.0_R8P)**2) / 0.12_R8P) * (0.8_R8P + 0.4_R8P * z)
      enddo
   enddo
enddo
call mesh%set_field(1_I4P, 'rho', v0, iostat, iomsg)
call mesh%set_field(2_I4P, 'rho', v1, iostat, iomsg)

call write_vtk('amr.vtkhdf', mesh, iostat, iomsg)
if (iostat /= 0_I4P) error stop 'cb_vtk_amr: write_vtk failed'
call read_vtk('amr.vtkhdf', loaded, iostat, iomsg)
if (iostat /= 0_I4P) error stop 'cb_vtk_amr: read_vtk failed'

call fig%init(width=600_I4P, height=500_I4P)
call fig%set_title('VTKHDF OverlappingAMR slice (z = 0.5)')
call fig%set_palette('viridis')
call fig%set_cblabel('density')
call fig%mesh_slice(loaded, 'rho', normal=3_I4P, position=0.5_R8P, &
                    levels=[1.1_R8P, 1.3_R8P, 1.5_R8P, 1.7_R8P, 1.9_R8P], iostat=iostat, iomsg=iomsg)
if (iostat /= 0_I4P) error stop 'cb_vtk_amr: mesh_slice failed'
call fig%save('cb_vtk_amr.svg')
!endregion vtkhdf
endprogram cb_vtk_amr
