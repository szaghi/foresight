program cb_adam_3d_composite
! Inspired by ADAM's 3D shock-sphere composite: opaque sphere + translucent 3D shock shells + two orthogonal
! back-wall slices (floor magma schlieren & rear wall temperature with AMR grid overlay) + dual colorbar pills.
!run cb_adam_3d_composite cb_adam_3d_composite
use foresight, only : figure_object, mesh_plane, plate_begin, plate_colorbar_pill, scene3d_object, surface_object, &
                      transfer_function_object, volume_object, I4P, R8P
implicit none
integer(I4P), parameter :: NX = 128_I4P, NY = 96_I4P, NS = 200_I4P
real(R8P),    parameter :: PI = acos(-1.0_R8P), R_SPH = 0.38_R8P
real(R8P)               :: x, y, r, r_bow, r_mach, r_wake, gmax, s_val, t_val, dx_s, dy_s, d_grid
real(R8P)               :: slice_xr(NX, NY), rb(NX)
real(R8P), allocatable  :: tv(:,:,:)
type(mesh_plane)        :: floor_pl, wall_pl
type(volume_object)     :: vol
type(surface_object)    :: sphere
type(transfer_function_object) :: tf
type(scene3d_object)    :: sc
type(figure_object)     :: fig
integer(I4P)            :: i, j, ios
character(len=:), allocatable :: msg

! 1. Build 3D translucent shock shells (compact axisymmetric bow shock + wake shells around sphere)
do i = 1_I4P, NX
   x = -1.2_R8P + (real(i, R8P) - 0.5_R8P) * 3.4_R8P / real(NX, R8P)
   if (abs(x) <= R_SPH) then
      rb(i) = sqrt(max(R_SPH * R_SPH - x * x, 0.0_R8P))
   else
      rb(i) = 0.0_R8P
   endif
   do j = 1_I4P, NY
      r = (real(j, R8P) - 0.5_R8P) * 1.65_R8P / real(NY, R8P)
      r_bow = sqrt(max(1.35_R8P * (x + 0.62_R8P), 0.0_R8P))
      r_mach = sqrt(max(0.75_R8P * (x + 0.12_R8P), 0.0_R8P))
      r_wake = 0.34_R8P + 0.14_R8P * max(x - 0.35_R8P, 0.0_R8P)
      if (x >= -0.66_R8P .and. x <= 1.55_R8P .and. r < 1.55_R8P) then
         s_val = 1.0_R8P * exp(-((r - r_bow) / 0.055_R8P)**2) * exp(-0.22_R8P * max(x + 0.6_R8P, 0.0_R8P)) + &
                 0.45_R8P * exp(-((r - r_mach) / 0.065_R8P)**2) * merge(1.0_R8P, 0.0_R8P, x > -0.05_R8P) + &
                 0.52_R8P * exp(-((r - r_wake) / 0.075_R8P)**2) * exp(-0.85_R8P * (x - 0.95_R8P)**2)
      else
         s_val = 0.0_R8P
      endif
      slice_xr(i, j) = s_val
   enddo
enddo

! 2. Build floor orthogonal slice (z = -1.65): magma schlieren magnitude
floor_pl%normal = 3_I4P ; floor_pl%axes = [1_I4P, 2_I4P] ; floor_pl%position = -1.65_R8P
floor_pl%n = [NS, NS] ; floor_pl%lo = [-1.5_R8P, -1.65_R8P] ; floor_pl%spacing = 3.8_R8P / real(NS, R8P)
allocate(floor_pl%values(NS, NS))
dx_s = 3.8_R8P / real(NS, R8P) ; dy_s = 3.3_R8P / real(NS, R8P)
do j = 1_I4P, NS
   y = -1.65_R8P + (real(j, R8P) - 0.5_R8P) * dy_s
   do i = 1_I4P, NS
      x = -1.5_R8P + (real(i, R8P) - 0.5_R8P) * dx_s
      r = abs(y)
      r_bow = sqrt(max(1.35_R8P * (x + 0.62_R8P), 0.0_R8P))
      r_mach = sqrt(max(0.75_R8P * (x + 0.12_R8P), 0.0_R8P))
      s_val = 0.0_R8P
      if (x >= -0.68_R8P .and. x <= 1.65_R8P) then
         s_val = 0.98_R8P * exp(-((r - r_bow) / 0.048_R8P)**2) + &
                 0.50_R8P * exp(-((r - r_mach) / 0.068_R8P)**2) * merge(1.0_R8P, 0.0_R8P, x > -0.02_R8P) + &
                 0.58_R8P * exp(-((r - 0.30_R8P * (1.0_R8P + 0.14_R8P * sin(5.5_R8P * x))) / 0.075_R8P)**2) * &
                 merge(1.0_R8P, 0.0_R8P, x > 0.30_R8P .and. x < 1.58_R8P) + &
                 0.35_R8P * exp(-((x - 0.78_R8P)**2 + (r - 0.52_R8P)**2) / 0.18_R8P) * &
                 merge(1.0_R8P, 0.0_R8P, r < r_bow)
      endif
      if (abs(x - 1.62_R8P) < 0.10_R8P) s_val = max(s_val, 0.96_R8P * exp(-((x - 1.62_R8P) / 0.036_R8P)**2))
      if (x * x + y * y < R_SPH * R_SPH) s_val = 0.0_R8P
      floor_pl%values(i, j) = min(max(s_val, 0.0_R8P), 1.0_R8P)
   enddo
enddo

! 3. Build rear wall orthogonal slice (y = +1.65): temperature + subtle AMR block grid overlay
wall_pl%normal = 2_I4P ; wall_pl%axes = [1_I4P, 3_I4P] ; wall_pl%position = 1.65_R8P
wall_pl%n = [NS, NS] ; wall_pl%lo = [-1.5_R8P, -1.65_R8P] ; wall_pl%spacing = 3.8_R8P / real(NS, R8P)
allocate(wall_pl%values(NS, NS))
do j = 1_I4P, NS
   y = -1.65_R8P + (real(j, R8P) - 0.5_R8P) * 3.3_R8P / real(NS, R8P)
   do i = 1_I4P, NS
      x = -1.5_R8P + (real(i, R8P) - 0.5_R8P) * dx_s
      r = abs(y)
      r_bow = sqrt(max(1.35_R8P * (x + 0.62_R8P), 0.0_R8P))
      t_val = 0.65_R8P
      if (x > 1.62_R8P) then
         t_val = 0.16_R8P
      elseif (x >= -0.65_R8P .and. r < r_bow) then
         t_val = 0.72_R8P + 0.22_R8P * exp(-((x + 0.12_R8P)**2 + y * y) / 0.32_R8P) - &
                 0.18_R8P * exp(-((x - 0.95_R8P)**2 + (r - 0.25_R8P)**2) / 0.25_R8P)
      endif
      d_grid = min(abs(mod(x + 10.0_R8P, 0.48_R8P)), abs(mod(y + 10.0_R8P, 0.48_R8P)))
      if (d_grid < 0.015_R8P) t_val = t_val - 0.055_R8P
      wall_pl%values(i, j) = min(max(t_val, 0.0_R8P), 1.0_R8P)
   enddo
enddo

! 4. Triangulated opaque sphere
call make_sphere_stl(R_SPH, tv)
call sphere%set_triangles(tv, ios, msg)

!region render
call vol%revolve_slice(slice_xr, -1.2_R8P, 3.4_R8P / real(NX, R8P), full=.false.)
call vol%clean_body_radius(rb, skin_cells=2.2_R8P)
call vol%gaussian_blur(0.65_R8P)
gmax = vol%percentile(99.7_R8P, positive_only=.true.)
call vol%to_u8(gmax, k_log=12.0_R8P, fade_len=0.30_R8P, mirror_y=.true., mirror_z=.true.)

call tf%set_palette('inferno')
call tf%set_piecewise([0.0_R8P, 0.24_R8P, 0.50_R8P, 0.78_R8P, 1.0_R8P], &
                      [0.0_R8P, 0.0_R8P,  0.05_R8P, 0.14_R8P, 0.22_R8P])
call tf%add_gaussian_band(0.72_R8P, 0.18_R8P, 0.05_R8P)

call sc%init(width=1024_I4P, height=620_I4P, background='#ededf0', ssao=.true.)
call sc%set_camera([-4.6_R8P, -7.8_R8P, 4.4_R8P], [0.20_R8P, 0.15_R8P, -0.30_R8P], fov_deg=34.0_R8P)
call sc%add_surface(sphere, color='#e6c924', ambient=0.30_R8P, diffuse=0.70_R8P, specular=0.45_R8P, shininess=40.0_R8P)
call sc%add_plane(floor_pl, palette='magma', clim=[0.0_R8P, 1.0_R8P], ambient=0.92_R8P, diffuse=0.08_R8P, specular=0.0_R8P)
call sc%add_plane(wall_pl,  palette='vik',   clim=[0.0_R8P, 1.0_R8P], ambient=0.88_R8P, diffuse=0.12_R8P, specular=0.0_R8P)
call sc%add_volume(vol, tf, sample_step=0.45_R8P, shade=.true., cutaway=.true., &
                   cutaway_axis=1_I4P, cutaway_angle=80.0_R8P, cutaway_bow_only=.false.)

call plate_begin(fig, 1024_I4P, 620_I4P, background='#ededf0', multiplot=.true.)
call sc%embed_in_figure(fig, ios, msg)
call plate_colorbar_pill(fig, 0.02_R8P, 0.80_R8P, 0.26_R8P, 0.17_R8P, 'vik',   2.0_R8P, 9.0_R8P, 'Temperature (1e-3)')
call plate_colorbar_pill(fig, 0.72_R8P, 0.04_R8P, 0.26_R8P, 0.17_R8P, 'magma', 0.1_R8P, 30.0_R8P, 'Schlieren magnitude')
call fig%save('cb_adam_3d_composite.png', iostat=ios, iomsg=msg)
!endregion render
if (ios /= 0_I4P) error stop msg

contains
   subroutine make_sphere_stl(rad, tris)
   real(R8P),              intent(in)  :: rad
   real(R8P), allocatable, intent(out) :: tris(:,:,:)
   integer(I4P), parameter :: NLAT = 20_I4P, NLON = 36_I4P
   real(R8P)               :: p0, p1, t0, t1, a(3), b(3), c(3), d(3)
   integer(I4P)            :: ilat, ilon, nt

   allocate(tris(3, 3, 2_I4P * NLAT * NLON))
   nt = 0_I4P
   do ilat = 1_I4P, NLAT
      p0 = -0.5_R8P * PI + PI * real(ilat - 1_I4P, R8P) / real(NLAT, R8P)
      p1 = -0.5_R8P * PI + PI * real(ilat, R8P) / real(NLAT, R8P)
      do ilon = 1_I4P, NLON
         t0 = 2.0_R8P * PI * real(ilon - 1_I4P, R8P) / real(NLON, R8P)
         t1 = 2.0_R8P * PI * real(ilon, R8P) / real(NLON, R8P)
         a = rad * [cos(p0) * cos(t0), cos(p0) * sin(t0), sin(p0)]
         b = rad * [cos(p0) * cos(t1), cos(p0) * sin(t1), sin(p0)]
         c = rad * [cos(p1) * cos(t1), cos(p1) * sin(t1), sin(p1)]
         d = rad * [cos(p1) * cos(t0), cos(p1) * sin(t0), sin(p1)]
         nt = nt + 1_I4P ; tris(:, 1, nt) = a ; tris(:, 2, nt) = b ; tris(:, 3, nt) = c
         nt = nt + 1_I4P ; tris(:, 1, nt) = a ; tris(:, 2, nt) = c ; tris(:, 3, nt) = d
      enddo
   enddo
   endsubroutine make_sphere_stl
endprogram cb_adam_3d_composite
