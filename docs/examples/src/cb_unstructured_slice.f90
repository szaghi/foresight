program cb_unstructured_slice
! Mixed-cell 3D unstructured mesh (hex + wedge + tet) Taylor-Green Q-criterion slice and centerline probe.
!run cb_unstructured_slice cb_unstructured_slice
use foresight, only : figure_object, I4P, line_unstructured, mesh_line, mesh_plane, R8P, slice_unstructured, &
                      unstructured_mesh_object, VTK_HEXAHEDRON, VTK_TETRA, VTK_WEDGE
implicit none
type(unstructured_mesh_object) :: um
type(mesh_plane)               :: pl
type(mesh_line)                :: ln
type(figure_object)            :: fig
integer(I4P), parameter        :: NX = 24_I4P, NY = 24_I4P, NZ = 24_I4P
real(R8P), parameter           :: PI = acos(-1.0_R8P)
real(R8P), allocatable         :: xyz(:,:), u(:), v(:), w(:), xax(:), yax(:)
integer(I4P), allocatable      :: conn(:), cstart(:), ctypes(:)
integer(I4P)                   :: i, j, k, np, nc, idx, vv(8), ios
character(len=:), allocatable  :: msg

!region unst_slice
np = (NX + 1_I4P) * (NY + 1_I4P) * (NZ + 1_I4P)
allocate(xyz(3, np), u(np), v(np), w(np))
idx = 0_I4P
do k = 0_I4P, NZ
   do j = 0_I4P, NY
      do i = 0_I4P, NX
         idx = idx + 1_I4P
         xyz(1, idx) = 2.0_R8P * PI * real(i, R8P) / real(NX, R8P)
         xyz(2, idx) = 2.0_R8P * PI * real(j, R8P) / real(NY, R8P)
         xyz(3, idx) = 2.0_R8P * PI * real(k, R8P) / real(NZ, R8P)
         u(idx) =  sin(xyz(1, idx)) * cos(xyz(2, idx)) * cos(xyz(3, idx))
         v(idx) = -cos(xyz(1, idx)) * sin(xyz(2, idx)) * cos(xyz(3, idx))
         w(idx) =  0.0_R8P
      enddo
   enddo
enddo

! Partition x-slabs into mixed hexahedra (left), wedges (middle), and tetrahedra (right)
nc = (NX / 3_I4P + 2_I4P * (NX / 3_I4P) + 5_I4P * (NX - 2_I4P * (NX / 3_I4P))) * NY * NZ
allocate(ctypes(nc), cstart(nc + 1_I4P), conn(nc * 8_I4P))
nc = 0_I4P ; idx = 1_I4P
do k = 0_I4P, NZ - 1_I4P
   do j = 0_I4P, NY - 1_I4P
      do i = 0_I4P, NX - 1_I4P
         vv(1) = 1_I4P +  i      + (NX + 1_I4P) * ( j      + (NY + 1_I4P) *  k     )
         vv(2) = 1_I4P + (i + 1) + (NX + 1_I4P) * ( j      + (NY + 1_I4P) *  k     )
         vv(3) = 1_I4P + (i + 1) + (NX + 1_I4P) * ((j + 1) + (NY + 1_I4P) *  k     )
         vv(4) = 1_I4P +  i      + (NX + 1_I4P) * ((j + 1) + (NY + 1_I4P) *  k     )
         vv(5) = 1_I4P +  i      + (NX + 1_I4P) * ( j      + (NY + 1_I4P) * (k + 1))
         vv(6) = 1_I4P + (i + 1) + (NX + 1_I4P) * ( j      + (NY + 1_I4P) * (k + 1))
         vv(7) = 1_I4P + (i + 1) + (NX + 1_I4P) * ((j + 1) + (NY + 1_I4P) * (k + 1))
         vv(8) = 1_I4P +  i      + (NX + 1_I4P) * ((j + 1) + (NY + 1_I4P) * (k + 1))
         if (i < NX / 3_I4P) then
            nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_HEXAHEDRON
            conn(idx:idx + 7_I4P) = vv ; idx = idx + 8_I4P
         elseif (i < 2_I4P * (NX / 3_I4P)) then
            nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_WEDGE
            conn(idx:idx + 5_I4P) = [vv(1), vv(2), vv(3), vv(5), vv(6), vv(7)] ; idx = idx + 6_I4P
            nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_WEDGE
            conn(idx:idx + 5_I4P) = [vv(1), vv(3), vv(4), vv(5), vv(7), vv(8)] ; idx = idx + 6_I4P
         else
            if (mod(i + j + k, 2_I4P) == 0_I4P) then
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [vv(1), vv(2), vv(3), vv(6)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [vv(1), vv(3), vv(4), vv(8)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [vv(1), vv(6), vv(8), vv(5)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [vv(3), vv(6), vv(8), vv(7)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [vv(1), vv(3), vv(6), vv(8)] ; idx = idx + 4_I4P
            else
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [vv(2), vv(3), vv(4), vv(7)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [vv(1), vv(2), vv(4), vv(5)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [vv(2), vv(5), vv(7), vv(6)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [vv(4), vv(5), vv(7), vv(8)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [vv(2), vv(4), vv(5), vv(7)] ; idx = idx + 4_I4P
            endif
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

call slice_unstructured(um, 'q_criterion(u, v, w)', pl, normal=3_I4P, position=0.1_R8P, &
                        points=192_I4P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call line_unstructured(um, 'q_criterion(u, v, w)', ln, &
                       [0.0_R8P, 0.5_R8P * PI, 0.1_R8P], [2.0_R8P * PI, 0.5_R8P * PI, 0.1_R8P], &
                       points=192_I4P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg

allocate(xax(pl%n(1)), yax(pl%n(2)))
xax = pl%x(1_I4P) ; yax = pl%x(2_I4P)

call fig%init(width=820_I4P, height=400_I4P)
call fig%set_multiplot(1_I4P, 2_I4P, title='Mixed-cell unstructured Taylor-Green vortex (hex | wedge | tet)')
call fig%set_title('Q-criterion slice at z = 0.1')
call fig%set_xlabel('x') ; call fig%set_ylabel('y')
call fig%set_palette('viridis') ; call fig%set_cblabel('Q')
call fig%image(pl%values, xax, yax)
call fig%next_panel()
call fig%set_title('Line probe at y = pi/2, z = 0.1')
call fig%set_xlabel('x') ; call fig%set_ylabel('Q')
call fig%set_grid(.true.)
call fig%plot(ln%p(1, :), ln%values, with='lines', title='WLS nodal Q', lw=2.0_R8P)
call fig%save('cb_unstructured_slice.svg')
!endregion unst_slice
endprogram cb_unstructured_slice
