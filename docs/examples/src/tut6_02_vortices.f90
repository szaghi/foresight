!< Tutorial 6.2: macros, Q-criterion vortex identification, and 3D line-of-sight integration.
!run tut6_02_vortices tut6_02_vortices
program tut6_02_vortices
use foresight, only : I4P, R8P, figure_object, los_field, mesh_object, mesh_plane, read_vtk, slice_field
implicit none

type(mesh_object)             :: mesh
type(mesh_plane)              :: q_pl, los_pl
type(figure_object)           :: fig
integer(I4P)                  :: ios
character(len=:), allocatable :: msg

call read_vtk('tut6_flow.vti', mesh, ios, msg)
if (ios /= 0_I4P) error stop msg

! Register physical constants and reusable derived-field macros
call mesh%set_constant('gamma', 1.4_R8P)
call mesh%set_macro('speed', 'sqrt(u**2 + v**2 + w**2)')
call mesh%set_macro('Mach', 'speed / sqrt(gamma * p / r)')

! Extract 2D Q-criterion slice and 3D line-of-sight integrated |grad(rho)|
call slice_field(mesh, 'q_criterion(u,v,w)', q_pl, normal=3_I4P, position=0.0_R8P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call los_field(mesh, 'grad(r)', los_pl, axis=3_I4P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg

call fig%init(width=980_I4P, height=420_I4P)
call fig%set_multiplot(1_I4P, 2_I4P, title='Derived Fields: Q-Criterion Slice & 3D LOS |grad(rho)|')

call fig%set_title('Q-criterion(u, v, w) at z = 0')
call fig%set_xlabel('x') ; call fig%set_ylabel('y')
call fig%set_palette('vik') ; call fig%set_cbrange(-1.5_R8P, 1.5_R8P) ; call fig%set_size(ratio=-1.0_R8P)
call fig%image(q_pl%values, q_pl%x(1_I4P), q_pl%x(2_I4P))

call fig%next_panel()
call fig%set_title('3D LOS integral of |grad(rho)| along z')
call fig%set_xlabel('x') ; call fig%set_ylabel('y')
call fig%set_palette('inferno') ; call fig%set_size(ratio=-1.0_R8P)
call fig%image(los_pl%values, los_pl%x(1_I4P), los_pl%x(2_I4P))

call fig%save('tut6_02_vortices.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
endprogram tut6_02_vortices
