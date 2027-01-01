!< foresight_render3d_html_test, verifies self-contained zero-CDN WebGL interactive 3D HTML export.
program foresight_render3d_html_test
!< Unit test for `foresight_render3d_html` (`scene3d_object%save('*.html')`).
use foresight, only : isosurface_object, mesh_object, mesh_plane, scene3d_object, slice_field, &
                      surface_object, transfer_function_object, volume_object
use penf, only : I4P, R8P

implicit none
integer(I4P)                  :: ios, nbytes1, nbytes2, u, i, j, k, nx, ny, nz
character(len=:), allocatable :: msg, h1, h2
type(scene3d_object)          :: sc
type(mesh_object)             :: mesh
type(isosurface_object)       :: iso
type(mesh_plane)              :: sl
type(volume_object)           :: vol
type(transfer_function_object) :: tf
type(surface_object)          :: box
real(R8P), allocatable        :: q(:,:,:), p(:,:,:), tv(:,:,:)
real(R8P)                     :: x, y, z, r2, dx, dy, dz
character(len=*), parameter   :: F1 = '/tmp/foresight_html3d_test_1.html'
character(len=*), parameter   :: F2 = '/tmp/foresight_html3d_test_2.html'

! Build synthetic 3D vortex field + solid box + slice + volume AABB
nx = 18_I4P ; ny = 18_I4P ; nz = 18_I4P
dx = 2.0_R8P / real(nx, R8P) ; dy = 2.0_R8P / real(ny, R8P) ; dz = 2.0_R8P / real(nz, R8P)
allocate(q(nx, ny, nz), p(nx, ny, nz))
do k = 1_I4P, nz
   z = -1.0_R8P + (real(k, R8P) - 0.5_R8P) * dz
   do j = 1_I4P, ny
      y = -1.0_R8P + (real(j, R8P) - 0.5_R8P) * dy
      do i = 1_I4P, nx
         x = -1.0_R8P + (real(i, R8P) - 0.5_R8P) * dx
         r2 = x * x + y * y + 0.4_R8P * z * z
         q(i, j, k) = exp(-3.5_R8P * r2)
         p(i, j, k) = 0.5_R8P * (x + 1.0_R8P)
      enddo
   enddo
enddo

call mesh%init(1_I4P, ['q', 'p'])
call mesh%set_block(1_I4P, 'b1', [-1.0_R8P, -1.0_R8P, -1.0_R8P], [dx, dy, dz], [nx, ny, nz], iostat=ios, iomsg=msg)
if (ios /= 0_I4P) call fail('mesh set_block: '//msg)
call mesh%set_field(1_I4P, 'q', q, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) call fail('set q: '//msg)
call mesh%set_field(1_I4P, 'p', p, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) call fail('set p: '//msg)

call iso%extract_mesh(mesh, 'q', level=0.35_R8P, iostat=ios, iomsg=msg, color_expr='p', color_name='p')
if (ios /= 0_I4P) call fail('iso extract: '//msg)
call slice_field(mesh, 'p', sl, normal=3_I4P, position=0.0_R8P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) call fail('slice: '//msg)
call vol%pool_mesh(mesh, 'q', [-1.0_R8P, -1.0_R8P, -1.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], &
                   [0.2_R8P, 0.2_R8P, 0.2_R8P], ios, msg)
if (ios /= 0_I4P) call fail('volume: '//msg)
call tf%init(palette='inferno')

allocate(tv(3, 3, 2))
tv(:, :, 1) = reshape([-0.9_R8P, -0.9_R8P, -0.9_R8P, -0.5_R8P, -0.9_R8P, -0.9_R8P, -0.5_R8P, -0.5_R8P, -0.9_R8P], [3, 3])
tv(:, :, 2) = reshape([-0.9_R8P, -0.9_R8P, -0.9_R8P, -0.5_R8P, -0.5_R8P, -0.9_R8P, -0.9_R8P, -0.5_R8P, -0.9_R8P], [3, 3])
call box%set_triangles(tv, ios, msg) ; if (ios /= 0_I4P) call fail('box: '//msg)

call sc%init(width=800_I4P, height=600_I4P, background='#101824')
call sc%set_camera([2.8_R8P, -2.6_R8P, 1.9_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=32.0_R8P)
call sc%set_title('Interactive CFD 3D')
call sc%set_timestamp(time=1.25_R8P, unit='s')
call sc%set_clip_plane(origin=[0.0_R8P, 0.0_R8P, 0.0_R8P], normal=[1.0_R8P, 0.0_R8P, 0.0_R8P])
call sc%add_surface(box, color='#9aa4b2', edges=.true.)
call sc%add_isosurface(iso, palette='viridis', clim=[0.0_R8P, 1.0_R8P], opacity=0.85_R8P)
call sc%add_plane(sl, palette='vik', clim=[0.0_R8P, 1.0_R8P])
call sc%add_colorbar(palette='viridis', clim=[0.0_R8P, 1.0_R8P], label='p / p0')
call sc%add_volume(vol, tf, use_fp32=.true.)

! Write twice and verify byte-identical deterministic output
call sc%save(F1, ios, msg) ; if (ios /= 0_I4P) call fail('save F1: '//msg)
call sc%save(F2, ios, msg) ; if (ios /= 0_I4P) call fail('save F2: '//msg)

call read_all(F1, h1, nbytes1)
call read_all(F2, h2, nbytes2)
if (nbytes1 < 4000_I4P) call fail('HTML unexpectedly small')
if (nbytes1 /= nbytes2 .or. h1 /= h2) call fail('HTML output not byte-identical across repeated runs')

! Zero external URLs / CDN check
if (index(h1, 'http://') > 0 .or. index(h1, 'https://') > 0) then
   call fail('HTML contains external http(s) URL (must be zero-CDN)')
endif

! Verify required structural elements, payload fields, HUD, and controls
if (index(h1, '<!DOCTYPE html>') == 0) call fail('missing DOCTYPE')
if (index(h1, '<script id="fs3d-data" type="application/json">') == 0) call fail('missing embedded JSON data')
if (index(h1, 'webgl2') == 0 .or. index(h1, 'uClipOn') == 0) call fail('missing WebGL clip shader')
if (index(h1, 'Interactive CFD 3D') == 0) call fail('missing title banner')
if (index(h1, '1.25') == 0) call fail('missing timestamp pill')
if (index(h1, 'p / p0') == 0) call fail('missing colorbar legend')
if (index(h1, 'Volume AABB preview') == 0) call fail('missing volume AABB badge')
if (index(h1, 'Copy camera') == 0) call fail('missing Copy camera control')
if (index(h1, '"meshes":[') == 0) call fail('missing meshes array')

! Clean up temporary files
open(newunit=u, file=F1, status='old', iostat=ios) ; if (ios == 0_I4P) close(u, status='delete')
open(newunit=u, file=F2, status='old', iostat=ios) ; if (ios == 0_I4P) close(u, status='delete')

write(*, '(A,I0,A,I0,A)') 'PASS foresight_render3d_html_test (bytes=', nbytes1, ', meshes=', sc%n_meshes, ')'

contains
   subroutine read_all(path, content, sz)
   character(len=*),              intent(in)  :: path
   character(len=:), allocatable, intent(out) :: content
   integer(I4P),                  intent(out) :: sz
   integer(I4P)                               :: lu, st

   open(newunit=lu, file=path, access='stream', form='unformatted', action='read', status='old', iostat=st)
   if (st /= 0_I4P) call fail('cannot open '//path)
   inquire(unit=lu, size=sz)
   allocate(character(len=max(sz, 0_I4P)) :: content)
   if (sz > 0_I4P) read(lu, iostat=st) content
   close(lu)
   if (st /= 0_I4P) call fail('cannot read '//path)
   endsubroutine read_all

   subroutine fail(reason)
   character(len=*), intent(in) :: reason
   write(*, '(A)') 'FAIL foresight_render3d_html_test: '//trim(reason)
   error stop 1
   endsubroutine fail
endprogram foresight_render3d_html_test
