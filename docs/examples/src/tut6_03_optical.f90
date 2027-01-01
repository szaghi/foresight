!< Tutorial 6.3: directional schlieren, log1p shadowgraph, and finite-fringe interferogram.
!run tut6_03_optical tut6_03_optical
program tut6_03_optical
use foresight, only : I4P, R8P, figure_object, interferogram_finite, mesh_object, mesh_plane, &
                      read_vtk, schlieren_directional, shadowgraph_filter, slice_field
implicit none

type(mesh_object)             :: mesh
type(mesh_plane)              :: r_pl, gx_pl, gy_pl, lap_pl
real(R8P), allocatable        :: sc_v(:,:), sc_h(:,:), sh_img(:,:), intf(:,:)
type(figure_object)           :: fig
integer(I4P)                  :: ios
character(len=:), allocatable :: msg

call read_vtk('tut6_flow.vti', mesh, ios, msg)
if (ios /= 0_I4P) error stop msg

call slice_field(mesh, 'r',            r_pl,   normal=3_I4P, position=0.0_R8P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call slice_field(mesh, 'ddx(r)',       gx_pl,  normal=3_I4P, position=0.0_R8P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call slice_field(mesh, 'ddy(r)',       gy_pl,  normal=3_I4P, position=0.0_R8P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call slice_field(mesh, 'laplacian(r)', lap_pl, normal=3_I4P, position=0.0_R8P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg

! 1. Vertical (0 deg) and horizontal (90 deg) knife-edge schlieren
call schlieren_directional(gx_pl%values, gy_pl%values, sc_v, knife_angle=0.0_R8P, cutoff=0.5_R8P, gain=2.2_R8P)
call schlieren_directional(gx_pl%values, gy_pl%values, sc_h, knife_angle=90.0_R8P, cutoff=0.5_R8P, gain=2.2_R8P)
! 2. Signed log1p shadowgraph of density Laplacian
call shadowgraph_filter(lap_pl%values, sh_img, tone='log1p', gain=6.0_R8P, blur_sigma=0.6_R8P)
! 3. Finite-fringe Mach-Zehnder interferogram with carrier fringes
call interferogram_finite(r_pl%values, r_pl%x(1_I4P), r_pl%x(2_I4P), fringe=0.45_R8P, rho_ref=1.0_R8P, &
                          carrier_spacing=0.35_R8P, out=intf, carrier_angle=15.0_R8P)

call fig%init(width=980_I4P, height=640_I4P)
call fig%set_multiplot(2_I4P, 2_I4P, title='Optical Diagnostics on tut6_flow.vti (z = 0)')

call fig%set_title('Schlieren: vertical knife (0 deg, ddx)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P) ; call fig%image(sc_v, r_pl%x(1_I4P), r_pl%x(2_I4P))

call fig%next_panel()
call fig%set_title('Schlieren: horizontal knife (90 deg, ddy)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P) ; call fig%image(sc_h, r_pl%x(1_I4P), r_pl%x(2_I4P))

call fig%next_panel()
call fig%set_title('Shadowgraph (tone = log1p, blur = 0.6)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P) ; call fig%image(sh_img, r_pl%x(1_I4P), r_pl%x(2_I4P))

call fig%next_panel()
call fig%set_title('Finite-fringe interferogram (carrier = 0.35)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P) ; call fig%image(intf, r_pl%x(1_I4P), r_pl%x(2_I4P))

call fig%save('tut6_03_optical.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
endprogram tut6_03_optical
