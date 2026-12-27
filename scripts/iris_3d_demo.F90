!< iris_3d_demo, headless pure-Fortran reproduction of IRIS 3D volume stills and 3D Q-criterion wake.
program iris_3d_demo
!< iris_3d_demo:
!< Generates three publication 1280x720 PNGs purely from foresight (zero Python/PyVista/OpenGL):
!< 1. `fig-259-3d-front.png`: IRIS fig-259 front 3/4 view (real body.stl + 5-band magma |grad rho| volume + 90 deg bow wedge)
!< 2. `fig-259-3d-rear.png`:  IRIS fig-259 rear 3/4 view  (same volume & STL, camera-azimuth bow wedge rotated to rear camera)
!< 3. `fig-259-3d-q-wake.png`: 3D Q-criterion wake isosurface colored by helicity behind opaque body.stl (Blinn-Phong + SSAO)
!<
!< Usage: iris_3d_demo OUT_DIR [BODY_STL] [XH5F_OR_VTK_CHECKPOINT]
use foresight, only : isosurface_object, mesh_object, scene3d_object, surface_object, &
                      transfer_function_object, volume_object, xh5f_object, is_vtk_file, read_vtk, I4P, I8P, R8P
#ifdef _OPENMP
use omp_lib, only : omp_get_max_threads
#endif

implicit none
real(R8P), parameter          :: PI = acos(-1.0_R8P)
character(len=512)            :: out_dir, stl_arg, ckpt_arg
integer(I4P)                  :: nargs, ios, nthreads
character(len=:), allocatable :: msg
type(surface_object)          :: body
type(mesh_object)             :: mesh_vol, mesh_wake
type(volume_object)           :: vol
type(isosurface_object)       :: iso_q
type(transfer_function_object):: tf
type(scene3d_object)          :: sc_front, sc_rear, sc_wake
real(R8P), allocatable        :: rb(:)
real(R8P)                     :: lo_v(3), hi_v(3), sp_v, gmax, c_cam(3), cam_f(3), cam_r(3), foc_r(3)
real(R8P)                     :: t_front, t_rear, t_wake
integer(I8P)                  :: c0, c1, rate
logical                       :: has_stl, has_ckpt

nargs = command_argument_count()
if (nargs < 1_I4P) error stop 'usage: iris_3d_demo OUT_DIR [BODY_STL] [CHECKPOINT]'
call get_command_argument(1, out_dir)
has_stl = .false. ; stl_arg = ''
if (nargs >= 2_I4P) then
   call get_command_argument(2, stl_arg)
   if (len_trim(stl_arg) > 0) inquire(file=trim(stl_arg), exist=has_stl)
endif
has_ckpt = .false. ; ckpt_arg = ''
if (nargs >= 3_I4P) then
   call get_command_argument(3, ckpt_arg)
   if (len_trim(ckpt_arg) > 0) inquire(file=trim(ckpt_arg), exist=has_ckpt)
endif

! 1. Load real IRIS body.stl if available, else construct analytic fig-259 ogive-cylinder projectile
if (has_stl) then
   call body%load_stl(trim(stl_arg), ios, msg)
   if (ios /= 0_I4P) error stop 'iris_3d_demo load_stl: '//msg
   print '(A,I6,A)', 'body: loaded '//trim(stl_arg)//' (', body%n_triangles, ' triangles)'
else
   call build_fallback_projectile(body, ios, msg)
   if (ios /= 0_I4P) error stop 'iris_3d_demo fallback body: '//msg
   print '(A,I6,A)', 'body: analytic projectile fallback (', body%n_triangles, ' triangles)'
endif

! 2. Build or load 3D AMR supersonic dataset and run IRIS volume pipeline
lo_v = [-0.2_R8P, 0.0_R8P, 0.0_R8P]
hi_v = [ 6.6_R8P, 4.6_R8P, 4.6_R8P]
sp_v = 1.0_R8P / 24.0_R8P

if (has_ckpt) then
   call load_checkpoint_mesh(trim(ckpt_arg), mesh_vol, ios, msg)
   if (ios /= 0_I4P) error stop 'iris_3d_demo load_checkpoint: '//msg
   call vol%pool_mesh(mesh_vol, 'grad(r)', lo_v, hi_v, [sp_v, sp_v, sp_v], ios, msg, mode='max')
else
   call build_supersonic_amr_mesh(mesh_vol, ios, msg)
   if (ios /= 0_I4P) error stop 'iris_3d_demo build_amr: '//msg
   call vol%pool_mesh(mesh_vol, 'grad(r)', lo_v, hi_v, [sp_v, sp_v, sp_v], ios, msg, mode='max')
endif
if (ios /= 0_I4P) error stop 'iris_3d_demo pool_mesh: '//msg

call build_body_radius_profile(vol, body, rb)
call vol%clean_body_radius(rb, skin_cells=2.5_R8P)
call vol%gaussian_blur(0.65_R8P)
gmax = vol%percentile(99.8_R8P, positive_only=.true.)
call vol%to_u8(max(gmax, 1.0e-12_R8P), k_log=20.0_R8P, fade_len=0.6_R8P, mirror_y=.true., mirror_z=.true.)
call vol%detect_bow_band(max(gmax, 1.0e-12_R8P), rb=rb, threshold=0.12_R8P, min_offset=0.15_R8P, width=0.30_R8P, mirrored=.true.)

! Exact IRIS fig-259 cameras from album3d_volume_render.py: L = 6.8, k = 1.0
c_cam = [-0.2_R8P + 0.47_R8P * 6.8_R8P, 0.0_R8P, 0.0_R8P]
cam_f = c_cam + [-9.0_R8P, -8.5_R8P, 3.6_R8P]
foc_r = c_cam + [ 0.2_R8P,  0.0_R8P, 0.0_R8P]
cam_r = foc_r + [ 8.3_R8P, -7.5_R8P, 4.0_R8P]

call tf%set_iris_shock_preset(palette='magma', unit_distance=0.06_R8P)

! 3. Render fig-259-3d-front.png
call sc_front%init(width=1280_I4P, height=720_I4P, background='#ffffff', ssao=.true.)
call sc_front%set_camera(cam_f, c_cam, up=[0.0_R8P, 0.0_R8P, 1.0_R8P], fov_deg=30.0_R8P)
call sc_front%add_surface(body, color='#5a5a5a', ambient=0.28_R8P, diffuse=0.68_R8P, specular=0.40_R8P, shininess=36.0_R8P)
call sc_front%add_volume(vol, tf, sample_step=0.5_R8P, shade=.true., cutaway=.true., &
                         cutaway_axis=1_I4P, cutaway_angle=90.0_R8P, cutaway_bow_only=.true.)
call system_clock(c0, rate)
call sc_front%save(trim(out_dir)//'/fig-259-3d-front.png', ios, msg)
call system_clock(c1)
if (ios /= 0_I4P) error stop 'iris_3d_demo front: '//msg
t_front = real(c1 - c0, R8P) / real(max(rate, 1_I8P), R8P)

! 4. Render fig-259-3d-rear.png
call sc_rear%init(width=1280_I4P, height=720_I4P, background='#ffffff', ssao=.true.)
call sc_rear%set_camera(cam_r, foc_r, up=[0.0_R8P, 0.0_R8P, 1.0_R8P], fov_deg=26.0_R8P)
call sc_rear%add_surface(body, color='#5a5a5a', ambient=0.28_R8P, diffuse=0.68_R8P, specular=0.40_R8P, shininess=36.0_R8P)
call sc_rear%add_volume(vol, tf, sample_step=0.5_R8P, shade=.true., cutaway=.true., &
                        cutaway_axis=1_I4P, cutaway_angle=90.0_R8P, cutaway_bow_only=.true.)
call system_clock(c0, rate)
call sc_rear%save(trim(out_dir)//'/fig-259-3d-rear.png', ios, msg)
call system_clock(c1)
if (ios /= 0_I4P) error stop 'iris_3d_demo rear: '//msg
t_rear = real(c1 - c0, R8P) / real(max(rate, 1_I8P), R8P)

! 5. Render fig-259-3d-q-wake.png (3D Q-criterion wake colored by helicity behind opaque STL body)
call build_wake_velocity_mesh(mesh_wake, ios, msg)
if (ios /= 0_I4P) error stop 'iris_3d_demo wake mesh: '//msg
call iso_q%extract_mesh(mesh_wake, 'q_criterion(u,v,w)', level=0.18_R8P, iostat=ios, iomsg=msg, &
                        color_expr='helicity(u,v,w)', color_name='helicity')
if (ios /= 0_I4P) error stop 'iris_3d_demo extract_mesh Q: '//msg

call sc_wake%init(width=1280_I4P, height=720_I4P, background='#ffffff', ssao=.true., ssaa=.true.)
call sc_wake%set_camera(cam_r, foc_r + [1.0_R8P, 0.0_R8P, 0.0_R8P], up=[0.0_R8P, 0.0_R8P, 1.0_R8P], fov_deg=26.0_R8P)
call sc_wake%add_surface(body, color='#5a5a5a', ambient=0.28_R8P, diffuse=0.68_R8P, specular=0.40_R8P, shininess=36.0_R8P)
call sc_wake%add_isosurface(iso_q, palette='coolwarm', clim=[-1.8_R8P, 1.8_R8P], specular=0.35_R8P, shininess=36.0_R8P)
call system_clock(c0, rate)
call sc_wake%save(trim(out_dir)//'/fig-259-3d-q-wake.png', ios, msg)
call system_clock(c1)
if (ios /= 0_I4P) error stop 'iris_3d_demo q-wake: '//msg
t_wake = real(c1 - c0, R8P) / real(max(rate, 1_I8P), R8P)

nthreads = 1_I4P
#ifdef _OPENMP
nthreads = omp_get_max_threads()
#endif
print '(A,I2,A,F6.3,A,F6.3,A,F6.3,A,I7)', 'iris_3d_demo threads=', nthreads, &
      ' front=', t_front, 's rear=', t_rear, 's q_wake=', t_wake, 's q_tris=', iso_q%n_triangles

contains
   subroutine load_checkpoint_mesh(path, mesh, iostat, iomsg)
   character(len=*),              intent(in)  :: path
   type(mesh_object),             intent(out) :: mesh
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   type(xh5f_object)                          :: xh
   integer(I4P)                               :: fr, k
   logical, allocatable                       :: blks(:)

   if (is_vtk_file(path)) then
      call read_vtk(path, mesh, iostat, iomsg)
   else
      call xh%open(path, mesh, iostat=iostat, iomsg=iomsg)
      if (iostat /= 0_I4P) return
      fr = mesh%field_index('r')
      if (fr == 0_I4P) fr = 1_I4P
      allocate(blks(size(mesh%blocks)))
      blks = .true.
      call xh%load(mesh, [fr], blks, iostat, iomsg)
      k = size(blks, kind=I4P)
   endif
   endsubroutine load_checkpoint_mesh

   subroutine build_body_radius_profile(v, surf, rb)
   type(volume_object),  intent(in)  :: v
   type(surface_object), intent(in)  :: surf
   real(R8P), allocatable, intent(out) :: rb(:)
   integer(I4P)                      :: i, t, iv
   real(R8P)                         :: x, dx, r_v, xv

   allocate(rb(v%nx))
   rb = 0.0_R8P
   dx = 0.75_R8P * v%spacing(1)
   do t = 1_I4P, surf%n_triangles
      do iv = 1_I4P, 3_I4P
         xv = surf%v(1, iv, t)
         r_v = hypot(surf%v(2, iv, t), surf%v(3, iv, t))
         i = int(floor((xv - v%lo(1)) / v%spacing(1)), I4P) + 1_I4P
         if (i >= 1_I4P .and. i <= v%nx) rb(i) = max(rb(i), r_v)
      enddo
   enddo
   ! Fill interior gaps along body extent [surf%lo(1), surf%hi(1)]
   do i = 2_I4P, v%nx - 1_I4P
      x = v%center(1_I4P, i)
      if (x >= surf%lo(1) + dx .and. x <= surf%hi(1) - dx .and. rb(i) <= 0.0_R8P) then
         rb(i) = 0.5_R8P * (rb(i - 1_I4P) + rb(i + 1_I4P))
      endif
   enddo
   endsubroutine build_body_radius_profile

   subroutine build_supersonic_amr_mesh(mesh, iostat, iomsg)
   !< 2-level quarter-domain 3D AMR mesh around fig-259's box x in [-0.2, 6.6], y,z in [0, 4.6].
   type(mesh_object),             intent(out) :: mesh
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   integer(I4P), parameter                    :: G = 1_I4P
   real(R8P)                                  :: sp_c, sp_f, blo(3), x, y, z, r, th, r_bow, r_exp, r_re, rho
   real(R8P), allocatable                     :: f(:,:,:)
   integer(I4P)                               :: i, j, k, nx, ny, nz, nsx, nsy, nsz

   sp_c = 1.0_R8P / 12.0_R8P
   sp_f = 1.0_R8P / 24.0_R8P
   call mesh%init(2_I4P, ['r'])

   ! Coarse background block covering full quarter domain
   blo = [-0.2_R8P, 0.0_R8P, 0.0_R8P]
   nx = 84_I4P ; ny = 56_I4P ; nz = 56_I4P
   call mesh%set_block(1_I4P, 'coarse', blo, [sp_c, sp_c, sp_c], [nx, ny, nz], &
                       ghosts=reshape([G, G, G, G, G, G], [2, 3]), level=0_I4P, iostat=iostat, iomsg=iomsg)
   if (iostat /= 0_I4P) return
   nsx = nx + 2_I4P * G ; nsy = ny + 2_I4P * G ; nsz = nz + 2_I4P * G
   allocate(f(nsx, nsy, nsz))
   do k = 1_I4P, nsz
      z = blo(3) + (real(k - G, R8P) - 0.5_R8P) * sp_c
      do j = 1_I4P, nsy
         y = blo(2) + (real(j - G, R8P) - 0.5_R8P) * sp_c
         r = hypot(y, z)
         th = atan2(z, y)
         do i = 1_I4P, nsx
            x = blo(1) + (real(i - G, R8P) - 0.5_R8P) * sp_c
            f(i, j, k) = supersonic_density(x, r, th)
         enddo
      enddo
   enddo
   call mesh%set_field(1_I4P, 'r', f, iostat, iomsg) ; if (iostat /= 0_I4P) return
   deallocate(f)

   ! Fine AMR block capturing nose bow shock, shoulder fan, and near-wake core
   blo = [-0.2_R8P, 0.0_R8P, 0.0_R8P]
   nx = 160_I4P ; ny = 84_I4P ; nz = 84_I4P
   call mesh%set_block(2_I4P, 'fine_shock', blo, [sp_f, sp_f, sp_f], [nx, ny, nz], &
                       ghosts=reshape([G, G, G, G, G, G], [2, 3]), level=1_I4P, iostat=iostat, iomsg=iomsg)
   if (iostat /= 0_I4P) return
   nsx = nx + 2_I4P * G ; nsy = ny + 2_I4P * G ; nsz = nz + 2_I4P * G
   allocate(f(nsx, nsy, nsz))
   do k = 1_I4P, nsz
      z = blo(3) + (real(k - G, R8P) - 0.5_R8P) * sp_f
      do j = 1_I4P, nsy
         y = blo(2) + (real(j - G, R8P) - 0.5_R8P) * sp_f
         r = hypot(y, z)
         th = atan2(z, y)
         do i = 1_I4P, nsx
            x = blo(1) + (real(i - G, R8P) - 0.5_R8P) * sp_f
            f(i, j, k) = supersonic_density(x, r, th)
         enddo
      enddo
   enddo
   call mesh%set_field(2_I4P, 'r', f, iostat, iomsg)
   r_bow = 0.0_R8P ; r_exp = 0.0_R8P ; r_re = 0.0_R8P ; rho = 0.0_R8P
   endsubroutine build_supersonic_amr_mesh

   pure function supersonic_density(x, r, th) result(rho)
   !< Physically realistic supersonic Mach-2.08 projectile density field (bow shock + expansion fan + recompression + wake).
   real(R8P), intent(in) :: x, r, th
   real(R8P)             :: rho, r_bow, r_exp, r_re, s_bow, s_exp, s_re, wake

   r_bow = 0.14_R8P + 0.58_R8P * max(x + 0.06_R8P, 0.0_R8P)**0.90_R8P
   s_bow = 0.5_R8P * (1.0_R8P - tanh((r - r_bow) / 0.075_R8P)) * 0.5_R8P * (1.0_R8P + tanh((x + 0.05_R8P) / 0.05_R8P))

   r_exp = 0.50_R8P + 0.52_R8P * max(x - 1.80_R8P, 0.0_R8P)
   s_exp = 0.5_R8P * (1.0_R8P - tanh((r - r_exp) / 0.14_R8P)) * 0.5_R8P * (1.0_R8P + tanh((x - 1.80_R8P) / 0.10_R8P))

   r_re  = 0.30_R8P + 0.50_R8P * max(x - 4.80_R8P, 0.0_R8P)
   s_re  = 0.5_R8P * (1.0_R8P - tanh((r - r_re) / 0.09_R8P)) * 0.5_R8P * (1.0_R8P + tanh((x - 4.75_R8P) / 0.10_R8P))

   wake = 0.38_R8P * exp(-(r / 0.45_R8P)**2) * 0.5_R8P * (1.0_R8P + tanh((x - 4.30_R8P) / 0.15_R8P)) * &
          (0.65_R8P + 0.35_R8P * sin(5.2_R8P * x - 2.0_R8P * th) * cos(3.5_R8P * r))

   rho = 1.0_R8P + 1.45_R8P * s_bow - 0.55_R8P * s_exp + 0.72_R8P * s_re - wake
   endfunction supersonic_density

   subroutine build_wake_velocity_mesh(mesh, iostat, iomsg)
   !< 3D helical + hairpin vortex wake velocity field behind x = 4.2 for Q-criterion isosurface extraction.
   type(mesh_object),             intent(out) :: mesh
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   integer(I4P), parameter                    :: NX = 72_I4P, NY = 52_I4P, NZ = 52_I4P, G = 2_I4P
   real(R8P), allocatable                     :: u(:,:,:), v(:,:,:), w(:,:,:)
   real(R8P)                                  :: lo(3), sp(3), x, y, z, r, env, xc, yc, zc, rc2, om
   integer(I4P)                               :: i, j, k, nsx, nsy, nsz, m

   lo = [4.2_R8P, -1.6_R8P, -1.6_R8P]
   sp = [4.0_R8P / real(NX, R8P), 3.2_R8P / real(NY, R8P), 3.2_R8P / real(NZ, R8P)]
   call mesh%init(1_I4P, ['u', 'v', 'w'])
   call mesh%set_block(1_I4P, 'wake', lo, sp, [NX, NY, NZ], ghosts=reshape([G, G, G, G, G, G], [2, 3]), &
                       iostat=iostat, iomsg=iomsg)
   if (iostat /= 0_I4P) return
   nsx = NX + 2_I4P * G ; nsy = NY + 2_I4P * G ; nsz = NZ + 2_I4P * G
   allocate(u(nsx, nsy, nsz), v(nsx, nsy, nsz), w(nsx, nsy, nsz))

   do k = 1_I4P, nsz
      z = lo(3) + (real(k - G, R8P) - 0.5_R8P) * sp(3)
      do j = 1_I4P, nsy
         y = lo(2) + (real(j - G, R8P) - 0.5_R8P) * sp(2)
         r = hypot(y, z)
         do i = 1_I4P, nsx
            x = lo(1) + (real(i - G, R8P) - 0.5_R8P) * sp(1)
            env = 0.5_R8P * (1.0_R8P + tanh((x - 4.5_R8P) / 0.25_R8P)) * &
                  0.5_R8P * (1.0_R8P - tanh((x - 7.9_R8P) / 0.35_R8P))
            u(i, j, k) = 1.6_R8P - 0.7_R8P * exp(-(r / 0.55_R8P)**2)
            v(i, j, k) = 0.0_R8P
            w(i, j, k) = 0.0_R8P
            ! Counter-rotating double-helix vortex filaments + vortex rings in wake
            do m = 1_I4P, 2_I4P
               xc = real(m, R8P) * PI
               yc = 0.38_R8P * cos(1.65_R8P * (x - 4.2_R8P) + xc)
               zc = 0.38_R8P * sin(1.65_R8P * (x - 4.2_R8P) + xc)
               rc2 = (y - yc)**2 + (z - zc)**2
               om = merge(1.0_R8P, -1.0_R8P, m == 1_I4P) * 1.15_R8P * env * exp(-rc2 / 0.095_R8P)
               v(i, j, k) = v(i, j, k) - om * (z - zc)
               w(i, j, k) = w(i, j, k) + om * (y - yc)
               u(i, j, k) = u(i, j, k) + 0.45_R8P * om * sin(2.4_R8P * x)
            enddo
         enddo
      enddo
   enddo
   call mesh%set_field(1_I4P, 'u', u, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call mesh%set_field(1_I4P, 'v', v, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call mesh%set_field(1_I4P, 'w', w, iostat, iomsg)
   endsubroutine build_wake_velocity_mesh

   subroutine build_fallback_projectile(surf, iostat, iomsg)
   type(surface_object),          intent(inout) :: surf
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg
   integer(I4P), parameter                      :: NX_B = 28_I4P, NTH = 36_I4P
   real(R8P)                                    :: xs(NX_B + 1), rs(NX_B + 1), th0, th1, r0, r1, x0, x1
   real(R8P), allocatable                       :: tris(:,:,:)
   integer(I4P)                                 :: ix, it, nt

   do ix = 1_I4P, NX_B + 1_I4P
      xs(ix) = 4.4_R8P * real(ix - 1_I4P, R8P) / real(NX_B, R8P)
      if (xs(ix) <= 1.8_R8P) then
         rs(ix) = 0.50_R8P * (xs(ix) / 1.8_R8P)**0.72_R8P
      else
         rs(ix) = 0.50_R8P
      endif
   enddo
   allocate(tris(3, 3, 2_I4P * NX_B * NTH + NTH))
   nt = 0_I4P
   do ix = 1_I4P, NX_B
      x0 = xs(ix) ; x1 = xs(ix + 1_I4P) ; r0 = rs(ix) ; r1 = rs(ix + 1_I4P)
      do it = 1_I4P, NTH
         th0 = 2.0_R8P * PI * real(it - 1_I4P, R8P) / real(NTH, R8P)
         th1 = 2.0_R8P * PI * real(it, R8P) / real(NTH, R8P)
         nt = nt + 1_I4P
         tris(:, 1, nt) = [x0, r0 * cos(th0), r0 * sin(th0)]
         tris(:, 2, nt) = [x1, r1 * cos(th0), r1 * sin(th0)]
         tris(:, 3, nt) = [x1, r1 * cos(th1), r1 * sin(th1)]
         nt = nt + 1_I4P
         tris(:, 1, nt) = [x0, r0 * cos(th0), r0 * sin(th0)]
         tris(:, 2, nt) = [x1, r1 * cos(th1), r1 * sin(th1)]
         tris(:, 3, nt) = [x0, r0 * cos(th1), r0 * sin(th1)]
      enddo
   enddo
   do it = 1_I4P, NTH
      th0 = 2.0_R8P * PI * real(it - 1_I4P, R8P) / real(NTH, R8P)
      th1 = 2.0_R8P * PI * real(it, R8P) / real(NTH, R8P)
      nt = nt + 1_I4P
      tris(:, 1, nt) = [4.4_R8P, 0.0_R8P, 0.0_R8P]
      tris(:, 2, nt) = [4.4_R8P, 0.50_R8P * cos(th0), 0.50_R8P * sin(th0)]
      tris(:, 3, nt) = [4.4_R8P, 0.50_R8P * cos(th1), 0.50_R8P * sin(th1)]
   enddo
   call surf%set_triangles(tris, iostat, iomsg)
   endsubroutine build_fallback_projectile
endprogram iris_3d_demo
