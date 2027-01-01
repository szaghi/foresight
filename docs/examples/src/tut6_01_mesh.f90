!< Tutorial 6.1: write and read a 3D VTI flow mesh, slice z = 0, and extract a 1D probe.
!run tut6_01_mesh tut6_01_mesh
program tut6_01_mesh
use foresight, only : I4P, R8P, figure_object, line_field, mesh_line, mesh_object, &
                      mesh_plane, read_vtk, slice_field, write_vtk
implicit none

integer(I4P), parameter :: NX = 128_I4P, NY = 84_I4P, NZ = 24_I4P
real(R8P), allocatable  :: rho(:,:,:), u(:,:,:), v(:,:,:), w(:,:,:), p(:,:,:)
real(R8P)               :: dx, dy, dz, x, y, z, r_cyl, rc, shock, vtx
integer(I4P)            :: i, j, k, ios
character(len=:), allocatable :: msg
type(mesh_object)       :: mesh_out, mesh
type(mesh_plane)        :: pl
type(mesh_line)         :: probe
type(figure_object)     :: fig

! 1. Synthesize a 3D supersonic bow-shock + wake vortex flow and write tut6_flow.vti
dx = 4.0_R8P / real(NX, R8P)
dy = 2.6_R8P / real(NY, R8P)
dz = 1.6_R8P / real(NZ, R8P)
allocate(rho(NX, NY, NZ), u(NX, NY, NZ), v(NX, NY, NZ), w(NX, NY, NZ), p(NX, NY, NZ))
do k = 1_I4P, NZ
   z = -0.8_R8P + (real(k, R8P) - 0.5_R8P) * dz
   do j = 1_I4P, NY
      y = -1.3_R8P + (real(j, R8P) - 0.5_R8P) * dy
      do i = 1_I4P, NX
         x = -1.2_R8P + (real(i, R8P) - 0.5_R8P) * dx
         r_cyl = sqrt(y * y + z * z)
         shock = 0.5_R8P * (1.0_R8P + tanh((x + 0.55_R8P - 0.42_R8P * r_cyl * r_cyl) / 0.14_R8P))
         rc = (x - 1.1_R8P)**2 + (y - 0.35_R8P)**2 + 0.10_R8P
         vtx = exp(-((x - 1.1_R8P)**2 + (y - 0.35_R8P)**2 + z * z) / 0.18_R8P) - &
               exp(-((x - 1.6_R8P)**2 + (y + 0.35_R8P)**2 + z * z) / 0.18_R8P)
         rho(i, j, k) = 1.0_R8P + 1.8_R8P * shock * exp(-0.35_R8P * r_cyl * r_cyl) + 0.25_R8P * vtx
         u(i, j, k)   = 2.2_R8P - 1.1_R8P * shock * exp(-0.5_R8P * r_cyl * r_cyl) - &
                        0.45_R8P * (y - 0.35_R8P) / rc * exp(-0.4_R8P * z * z)
         v(i, j, k)   = 0.35_R8P * y * shock * exp(-0.6_R8P * r_cyl * r_cyl) + &
                        0.45_R8P * (x - 1.1_R8P) / rc * exp(-0.4_R8P * z * z)
         w(i, j, k)   = 0.20_R8P * z * shock * exp(-0.6_R8P * r_cyl * r_cyl)
         p(i, j, k)   = 1.0_R8P + 2.4_R8P * shock * exp(-0.45_R8P * r_cyl * r_cyl)
      enddo
   enddo
enddo

call mesh_out%init(1_I4P, ['r', 'u', 'v', 'w', 'p'])
call mesh_out%set_block(1_I4P, 'flow', [-1.2_R8P, -1.3_R8P, -0.8_R8P], [dx, dy, dz], [NX, NY, NZ], &
                        iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call mesh_out%set_field(1_I4P, 'r', rho, ios, msg) ; if (ios /= 0_I4P) error stop msg
call mesh_out%set_field(1_I4P, 'u', u,   ios, msg) ; if (ios /= 0_I4P) error stop msg
call mesh_out%set_field(1_I4P, 'v', v,   ios, msg) ; if (ios /= 0_I4P) error stop msg
call mesh_out%set_field(1_I4P, 'w', w,   ios, msg) ; if (ios /= 0_I4P) error stop msg
call mesh_out%set_field(1_I4P, 'p', p,   ios, msg) ; if (ios /= 0_I4P) error stop msg
call write_vtk('tut6_flow.vti', mesh_out, ios, msg)
if (ios /= 0_I4P) error stop msg

! 2. Read the VTI dataset back, slice z = 0, and extract a 1D centerline probe
call read_vtk('tut6_flow.vti', mesh, ios, msg)
if (ios /= 0_I4P) error stop msg
call slice_field(mesh, 'r', pl, normal=3_I4P, position=0.0_R8P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call line_field(mesh, 'r', probe, from=[-1.15_R8P, 0.0_R8P, 0.0_R8P], to=[2.75_R8P, 0.0_R8P, 0.0_R8P], &
                iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg

! 3. Plot the 2D slice and 1D centerline density profile side by side
call fig%init(width=980_I4P, height=400_I4P)
call fig%set_multiplot(1_I4P, 2_I4P, title='VTI Dataset: z = 0 Density Slice & Centerline Probe')
call fig%set_title('Density slice r(x, y, 0)')
call fig%set_xlabel('x') ; call fig%set_ylabel('y')
call fig%set_palette('magma') ; call fig%set_size(ratio=-1.0_R8P)
call fig%image(pl%values, pl%x(1_I4P), pl%x(2_I4P))

call fig%next_panel()
call fig%set_title('Centerline probe r(x, 0, 0)')
call fig%set_xlabel('x') ; call fig%set_ylabel('rho / rho_inf')
call fig%set_grid(.true.)
call fig%plot(probe%p(1, :), probe%values, title='rho(x,0,0)', lw=2.0_R8P)

call fig%save('tut6_01_slice.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
endprogram tut6_01_mesh
