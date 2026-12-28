!< Cookbook example: 3D unstructured mixed-element (hex/wedge/tet) Taylor-Green vortex rendered headlessly
!< with Marching Tetrahedra Q-criterion isosurface, 3D streamtubes, and an axial slice plane.
!run cb_unstructured_3d cb_unstructured_3d
program cb_unstructured_3d
use foresight, only : I4P, R8P, VTK_HEXAHEDRON, VTK_TETRA, VTK_WEDGE, isosurface_object, mesh_plane, scene3d_object, &
                      slice_unstructured, streamline3d_set, streamlines_to_tubes, trace_unstructured_streamlines_3d, &
                      unstructured_mesh_object

implicit none
integer(I4P), parameter :: N = 24_I4P
real(R8P),    parameter :: PI = acos(-1.0_R8P)
type(unstructured_mesh_object) :: um
type(isosurface_object)        :: iso, tubes
type(mesh_plane)               :: sl_bot
type(streamline3d_set)         :: sl3d
type(scene3d_object)           :: sc
real(R8P),    allocatable      :: xyz(:,:), u(:), v(:), w(:)
integer(I4P), allocatable      :: conn(:), cstart(:), ctypes(:)
real(R8P)                      :: seeds(3, 12), x, y, z, ang
integer(I4P)                   :: np, nc, i, j, k, idx, vv(8), ios
character(len=:), allocatable  :: msg

! Build a 3D unstructured mesh on [0, 2*pi]^3 mixing hexahedra, triangular wedges, and conforming tetrahedra
np = (N + 1_I4P)**3
allocate(xyz(3, np), u(np), v(np), w(np))
idx = 0_I4P
do k = 0_I4P, N
   do j = 0_I4P, N
      do i = 0_I4P, N
         idx = idx + 1_I4P
         x = 2.0_R8P * PI * real(i, R8P) / real(N, R8P)
         y = 2.0_R8P * PI * real(j, R8P) / real(N, R8P)
         z = 2.0_R8P * PI * real(k, R8P) / real(N, R8P)
         xyz(:, idx) = [x, y, z]
         u(idx) =  sin(x) * cos(y) * cos(z)
         v(idx) = -cos(x) * sin(y) * cos(z)
         w(idx) =  0.25_R8P * sin(2.0_R8P * z) * (cos(2.0_R8P * x) - cos(2.0_R8P * y))
      enddo
   enddo
enddo

nc = (8_I4P + 2_I4P * 8_I4P + 6_I4P * (N - 16_I4P)) * N * N
allocate(ctypes(nc), cstart(nc + 1_I4P), conn(nc * 8_I4P))
nc = 0_I4P ; idx = 1_I4P
do k = 0_I4P, N - 1_I4P
   do j = 0_I4P, N - 1_I4P
      do i = 0_I4P, N - 1_I4P
         vv(1) = vid(i,     j,     k)
         vv(2) = vid(i + 1, j,     k)
         vv(3) = vid(i + 1, j + 1, k)
         vv(4) = vid(i,     j + 1, k)
         vv(5) = vid(i,     j,     k + 1)
         vv(6) = vid(i + 1, j,     k + 1)
         vv(7) = vid(i + 1, j + 1, k + 1)
         vv(8) = vid(i,     j + 1, k + 1)
         if (i < 8_I4P) then
            nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_HEXAHEDRON
            conn(idx:idx + 7_I4P) = vv ; idx = idx + 8_I4P
         elseif (i < 16_I4P) then
            nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_WEDGE
            conn(idx:idx + 5_I4P) = [vv(1), vv(2), vv(3), vv(5), vv(6), vv(7)] ; idx = idx + 6_I4P
            nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_WEDGE
            conn(idx:idx + 5_I4P) = [vv(1), vv(3), vv(4), vv(5), vv(7), vv(8)] ; idx = idx + 6_I4P
         else
            nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
            conn(idx:idx + 3_I4P) = [vv(1), vv(2), vv(3), vv(7)] ; idx = idx + 4_I4P
            nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
            conn(idx:idx + 3_I4P) = [vv(1), vv(2), vv(7), vv(6)] ; idx = idx + 4_I4P
            nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
            conn(idx:idx + 3_I4P) = [vv(1), vv(3), vv(4), vv(7)] ; idx = idx + 4_I4P
            nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
            conn(idx:idx + 3_I4P) = [vv(1), vv(4), vv(8), vv(7)] ; idx = idx + 4_I4P
            nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
            conn(idx:idx + 3_I4P) = [vv(1), vv(5), vv(6), vv(7)] ; idx = idx + 4_I4P
            nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
            conn(idx:idx + 3_I4P) = [vv(1), vv(5), vv(7), vv(8)] ; idx = idx + 4_I4P
         endif
      enddo
   enddo
enddo
cstart(nc + 1_I4P) = idx

call um%init(xyz, conn(1:idx - 1_I4P), cstart, ctypes, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call um%set_point_field('u', u, iostat=ios, iomsg=msg)
call um%set_point_field('v', v, iostat=ios, iomsg=msg)
call um%set_point_field('w', w, iostat=ios, iomsg=msg)

!region extract
call iso%extract_unstructured(um, 'q_criterion(u, v, w)', 0.35_R8P, ios, msg, color_expr='sqrt(u**2+v**2+w**2)')
if (ios /= 0_I4P) error stop msg
call slice_unstructured(um, 'vorticity(u, v, w)', sl_bot, normal=3_I4P, position=0.05_R8P, points=160_I4P, &
                        iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg

do i = 1_I4P, 12_I4P
   ang = 2.0_R8P * PI * real(i - 1_I4P, R8P) / 12.0_R8P
   seeds(:, i) = [PI + 1.4_R8P * cos(ang), PI + 1.4_R8P * sin(ang), PI + 0.5_R8P * sin(2.0_R8P * ang)]
enddo
call trace_unstructured_streamlines_3d(um, 'u', 'v', 'w', seeds, sl3d, ios, msg, direction='both', &
                                       step=0.08_R8P, max_length=6.0_R8P)
call streamlines_to_tubes(sl3d, 0.045_R8P, tubes, n_sides=10_I4P)

call sc%init(width=1000_I4P, height=680_I4P, background='#f8f9fb', ssao=.true., ssaa=.true.)
call sc%set_camera([10.5_R8P, -6.2_R8P, 8.2_R8P], [PI, PI, PI], up=[0.0_R8P, 0.0_R8P, 1.0_R8P], fov_deg=34.0_R8P)
call sc%add_plane(sl_bot, palette='inferno')
call sc%add_isosurface(iso, palette='viridis', specular=0.35_R8P)
call sc%add_isosurface(tubes, color='#e6550d', specular=0.4_R8P)
call sc%save('cb_unstructured_3d.png', ios, msg)
!endregion extract
if (ios /= 0_I4P) error stop msg

contains
   pure function vid(ix, iy, iz) result(id)
   integer(I4P), intent(in) :: ix, iy, iz
   integer(I4P)             :: id
   id = 1_I4P + ix + (N + 1_I4P) * (iy + (N + 1_I4P) * iz)
   endfunction vid
endprogram cb_unstructured_3d
