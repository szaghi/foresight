!< Cookbook example: zero-dependency pure-Fortran animated GIF89a & lossless APNG vortex orbit.
!run cb_anim_gif_apng cb_anim_gif_apng
program cb_anim_gif_apng
use foresight, only : I4P, R8P, apng_write_animation, gif_write_animation, isosurface_object, &
                      mesh_object, orbit_spec_object, scene3d_object
implicit none

integer(I4P), parameter       :: NX = 30_I4P, NY = 24_I4P, NZ = 24_I4P, NF = 18_I4P
integer(I4P), parameter       :: W = 480_I4P, H = 320_I4P
integer(I4P)                  :: i, j, k, f, ios
real(R8P)                     :: x, y, z, dx, dy, dz, yc, zc, r2, pi, pos(3)
real(R8P), allocatable        :: q(:,:,:), u(:,:,:)
integer(I4P), allocatable     :: rgba(:,:,:), frames(:,:,:,:)
character(len=:), allocatable :: msg
type(mesh_object)             :: mesh
type(isosurface_object)       :: iso
type(scene3d_object)          :: sc
type(orbit_spec_object)       :: orb

pi = acos(-1.0_R8P)
dx = 3.0_R8P / real(NX, R8P) ; dy = 2.0_R8P / real(NY, R8P) ; dz = 2.0_R8P / real(NZ, R8P)
allocate(q(NX, NY, NZ), u(NX, NY, NZ))
do k = 1_I4P, NZ
   z = -1.0_R8P + (real(k, R8P) - 0.5_R8P) * dz
   do j = 1_I4P, NY
      y = -1.0_R8P + (real(j, R8P) - 0.5_R8P) * dy
      do i = 1_I4P, NX
         x = -1.5_R8P + (real(i, R8P) - 0.5_R8P) * dx
         yc = 0.28_R8P * sin(2.0_R8P * x)
         zc = 0.28_R8P * cos(2.0_R8P * x)
         r2 = ((y - yc)**2 + (z - zc)**2) / 0.055_R8P
         q(i, j, k) = exp(-r2) + 0.9_R8P * exp(-((y + yc)**2 + (z + zc)**2) / 0.055_R8P)
         u(i, j, k) = 0.5_R8P + 0.5_R8P * sin(1.4_R8P * x) * cos(1.2_R8P * y)
      enddo
   enddo
enddo

call mesh%init(1_I4P, ['Q', 'u'])
call mesh%set_block(1_I4P, 'vtx', [-1.5_R8P, -1.0_R8P, -1.0_R8P], [dx, dy, dz], [NX, NY, NZ], iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'Q', q, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'u', u, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg
call iso%extract_mesh(mesh, 'Q', level=0.45_R8P, iostat=ios, iomsg=msg, color_expr='u', color_name='u')
if (ios /= 0_I4P) error stop msg

!region anim_gif_apng
call sc%init(width=W, height=H, background='#0f172a', ssao=.true.)
call sc%add_isosurface(iso, palette='plasma', clim=[0.0_R8P, 1.0_R8P], specular=0.35_R8P)
call sc%set_title('Pure-Fortran GIF89a & APNG Orbit', font_size=14.0_R8P)
call sc%add_colorbar(palette='plasma', clim=[0.0_R8P, 1.0_R8P], label='u / U_inf', position='right')
call orb%init(focal=[0.0_R8P, 0.0_R8P, 0.0_R8P], radius=5.0_R8P, elevation_deg=22.0_R8P, n_frames=NF)

allocate(frames(4, W, H, NF))
do f = 1_I4P, NF
   call orb%camera_at(f, pos)
   call sc%set_camera(pos, orb%focal, up=orb%up, fov_deg=orb%fov_deg)
   call sc%set_timestamp(text='az = '//trim(adjustl(itoa_deg(orb%azimuth_at(f))))//' deg', corner='bottom-left')
   call sc%render(rgba, ios, msg)
   if (ios /= 0_I4P) error stop msg
   frames(:, :, :, f) = rgba
enddo

! Zero external executables (no ffmpeg required)
call gif_write_animation('cb_anim_gif_apng.gif', frames, fps=12_I4P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call apng_write_animation('cb_anim_gif_apng.apng', frames, fps=12_I4P, iostat=ios, iomsg=msg)
!endregion anim_gif_apng
if (ios /= 0_I4P) error stop msg
print '(A,I0)', 'cb_anim_gif_apng: frames=', NF

contains
   pure function itoa_deg(deg) result(s)
   real(R8P), intent(in) :: deg
   character(len=16)     :: s
   write(s, '(I0)') nint(deg, I4P)
   endfunction itoa_deg
endprogram cb_anim_gif_apng
