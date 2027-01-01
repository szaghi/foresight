!< Tutorial 6.4: 2D Color-LIC texture combined with RK4 streamlines on a VTI slice.
!run tut6_04_lic_streamlines tut6_04_lic_streamlines
program tut6_04_lic_streamlines
use foresight, only : I4P, R8P, color_lic, figure_object, lic_2d, mesh_object, mesh_plane, &
                      read_vtk, seed_inflow_rake, slice_field, streamline_set, trace_streamlines
implicit none

type(mesh_object)             :: mesh
type(mesh_plane)              :: u_pl, v_pl, spd_pl
type(streamline_set)          :: slines
real(R8P), allocatable        :: lic(:,:), rgb(:,:,:), seeds(:,:)
real(R8P)                     :: ext(4)
type(figure_object)           :: fig
integer(I4P)                  :: ios
character(len=:), allocatable :: msg

call read_vtk('tut6_flow.vti', mesh, ios, msg)
if (ios /= 0_I4P) error stop msg

call slice_field(mesh, 'u',          u_pl,   normal=3_I4P, position=0.0_R8P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call slice_field(mesh, 'v',          v_pl,   normal=3_I4P, position=0.0_R8P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call slice_field(mesh, 'sqrt(u**2+v**2)', spd_pl, normal=3_I4P, position=0.0_R8P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg

! 1. Compute 2D Fast-LIC + Color-LIC modulated by velocity magnitude
call lic_2d(u_pl%values, v_pl%values, lic, length=12_I4P, step=0.5_R8P, contrast=1.2_R8P, &
            dx=u_pl%spacing(1), dy=u_pl%spacing(2))
call color_lic(lic, spd_pl%values, rgb, palette='plasma', clim=[0.5_R8P, 2.5_R8P], blend=0.72_R8P)

! 2. Trace RK4 streamlines from an inflow rake across the slice extent
ext = [u_pl%lo(1), u_pl%lo(1) + real(u_pl%n(1), R8P) * u_pl%spacing(1), &
       u_pl%lo(2), u_pl%lo(2) + real(u_pl%n(2), R8P) * u_pl%spacing(2)]
call seed_inflow_rake(ext(1) + 0.08_R8P, ext(3) + 0.15_R8P, ext(4) - 0.15_R8P, 15_I4P, seeds, cluster=1.0_R8P)
call trace_streamlines(u_pl%values, v_pl%values, ext, seeds, slines, direction='forward')

! 3. Composite Color-LIC backdrop with crisp white streamlines
call fig%init(width=860_I4P, height=520_I4P)
call fig%set_title('Color-LIC + RK4 Streamlines (z = 0)')
call fig%set_xlabel('x') ; call fig%set_ylabel('y')
call fig%set_size(ratio=-1.0_R8P)
call fig%rgbimage(255.0_R8P * rgb(1, :, :), 255.0_R8P * rgb(2, :, :), 255.0_R8P * rgb(3, :, :), &
                  u_pl%x(1_I4P), u_pl%x(2_I4P))
call fig%plot(slines%x, slines%y, with='lines', lc='#f8fafc', lw=1.2_R8P)

call fig%save('tut6_04_lic_plate.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
endprogram tut6_04_lic_streamlines
