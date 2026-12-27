!< iris_3d_bench, Phase 7 Gate G7 benchmark: 240-frame 1280x720 3D orbit & transient batch job (OpenMP & MPI).
program iris_3d_bench
!< iris_3d_bench:
!< Reproduces the IRIS fig-259 240-frame 360-degree 3D volume orbit (`1280x720`, real `body.stl` + 5-band `magma`
!< |grad rho| volume + 90-deg camera-azimuth bow-shock wedge cutaway) and a 36-frame 3D revolved transient sequence,
!< compiled either with OpenMP alone or with MPI + OpenMP (`-DFORESIGHT_USE_MPI`).
!<
!< Usage:
!<   iris_3d_bench orbit     OUT_DIR NFRAMES W H [BODY_STL]
!<   iris_3d_bench transient OUT_DIR NFRAMES W H [BODY_STL]
use foresight, only : batch_manifest_object, ensure_directory, frame_filename, mesh_object, orbit_spec_object, &
                      render_orbit, scene3d_object, surface_object, transfer_function_object, volume_object, &
                      I4P, I8P, R8P
#ifdef FORESIGHT_USE_MPI
use foresight_mpi_batch, only : mpi_batch_orbit
use mpi_f08
#endif
#ifdef _OPENMP
use omp_lib, only : omp_get_max_threads
#endif

implicit none
real(R8P), parameter          :: PI = acos(-1.0_R8P)
character(len=64)             :: mode_arg, nf_arg, w_arg, h_arg
character(len=512)            :: out_dir, stl_arg
integer(I4P)                  :: nargs, nframes, width, height, ios, nthreads
integer                       :: me, nprocs
#ifdef FORESIGHT_USE_MPI
integer                       :: mpi_err
#endif
character(len=:), allocatable :: msg
type(surface_object)          :: body
type(mesh_object)             :: mesh_vol
type(volume_object)           :: vol
type(transfer_function_object):: tf
type(scene3d_object)          :: sc
type(orbit_spec_object)       :: orb
type(batch_manifest_object)   :: man
real(R8P), allocatable        :: rb(:)
real(R8P)                     :: lo_v(3), hi_v(3), sp_v, gmax, c_cam(3), foc_r(3), cam_r(3), t_wall
integer(I8P)                  :: c0, c1, rate
logical                       :: has_stl

me = 0 ; nprocs = 1
#ifdef FORESIGHT_USE_MPI
call MPI_Init(mpi_err)
call MPI_Comm_rank(MPI_COMM_WORLD, me, mpi_err)
call MPI_Comm_size(MPI_COMM_WORLD, nprocs, mpi_err)
#endif
nthreads = 1_I4P
#ifdef _OPENMP
nthreads = omp_get_max_threads()
#endif

nargs = command_argument_count()
if (nargs < 5_I4P) then
   if (me == 0) error stop 'usage: iris_3d_bench orbit|transient OUT_DIR NFRAMES W H [BODY_STL]'
   stop 1
endif
call get_command_argument(1, mode_arg)
call get_command_argument(2, out_dir)
call get_command_argument(3, nf_arg) ; read(nf_arg, *) nframes
call get_command_argument(4, w_arg)  ; read(w_arg, *)  width
call get_command_argument(5, h_arg)  ; read(h_arg, *)  height
has_stl = .false. ; stl_arg = ''
if (nargs >= 6_I4P) then
   call get_command_argument(6, stl_arg)
   if (len_trim(stl_arg) > 0) inquire(file=trim(stl_arg), exist=has_stl)
endif

! 1. Load real IRIS body.stl (or analytic projectile fallback)
if (has_stl) then
   call body%load_stl(trim(stl_arg), ios, msg)
   if (ios /= 0_I4P) error stop 'iris_3d_bench load_stl: '//msg
else
   call build_fallback_projectile(body, ios, msg)
   if (ios /= 0_I4P) error stop 'iris_3d_bench fallback: '//msg
endif

call tf%set_iris_shock_preset(palette='magma', unit_distance=0.06_R8P)
c_cam = [-0.2_R8P + 0.47_R8P * 6.8_R8P, 0.0_R8P, 0.0_R8P]
foc_r = c_cam + [ 0.2_R8P,  0.0_R8P, 0.0_R8P]
cam_r = foc_r + [ 8.3_R8P, -7.5_R8P, 4.0_R8P]

if (trim(mode_arg) == 'orbit') then
   lo_v = [-0.2_R8P, 0.0_R8P, 0.0_R8P]
   hi_v = [ 6.6_R8P, 4.6_R8P, 4.6_R8P]
   sp_v = 1.0_R8P / 24.0_R8P
   call build_supersonic_amr_mesh(mesh_vol, ios, msg)
   if (ios /= 0_I4P) error stop 'iris_3d_bench amr: '//msg
   call vol%pool_mesh(mesh_vol, 'grad(r)', lo_v, hi_v, [sp_v, sp_v, sp_v], ios, msg, mode='max')
   if (ios /= 0_I4P) error stop 'iris_3d_bench pool: '//msg
   call build_body_radius_profile(vol, body, rb)
   call vol%clean_body_radius(rb, skin_cells=2.5_R8P)
   call vol%gaussian_blur(0.65_R8P)
   gmax = vol%percentile(99.8_R8P, positive_only=.true.)
   call vol%to_u8(max(gmax, 1.0e-12_R8P), k_log=20.0_R8P, fade_len=0.6_R8P, mirror_y=.true., mirror_z=.true.)
   call vol%detect_bow_band(max(gmax, 1.0e-12_R8P), rb=rb, threshold=0.12_R8P, min_offset=0.15_R8P, &
                            width=0.30_R8P, mirrored=.true.)

   call sc%init(width=width, height=height, background='#ffffff', ssao=.true.)
   call sc%set_camera(cam_r, foc_r, up=[0.0_R8P, 0.0_R8P, 1.0_R8P], fov_deg=26.0_R8P)
   call sc%add_surface(body, color='#5a5a5a', ambient=0.28_R8P, diffuse=0.68_R8P, specular=0.40_R8P, shininess=36.0_R8P)
   call sc%add_volume(vol, tf, sample_step=0.5_R8P, shade=.true., cutaway=.true., &
                      cutaway_axis=1_I4P, cutaway_angle=90.0_R8P, cutaway_bow_only=.true.)
   call orb%from_camera(sc%camera, nframes)

#ifdef FORESIGHT_USE_MPI
   call MPI_Barrier(MPI_COMM_WORLD, mpi_err)
#endif
   call system_clock(c0, rate)
#ifdef FORESIGHT_USE_MPI
   call mpi_batch_orbit(MPI_COMM_WORLD, sc, orb, trim(out_dir), 'frame', man, ios, msg)
#else
   call render_orbit(sc, orb, trim(out_dir), 'frame', man, ios, msg)
#endif
   call system_clock(c1)
   if (ios /= 0_I4P) error stop 'iris_3d_bench orbit: '//msg
   t_wall = real(c1 - c0, R8P) / real(max(rate, 1_I8P), R8P)
   if (me == 0) then
      write(*, '(A,I0,A,I0,A,I0,A,I0,A,I0,A,F7.3,A,F6.2,A)') &
         'bench orbit: frames=', nframes, ' res=', width, 'x', height, ' ranks=', nprocs, &
         ' threads=', nthreads, ' wall=', t_wall, 's fps=', real(nframes, R8P) / max(t_wall, 1.0e-6_R8P), ''
   endif

elseif (trim(mode_arg) == 'transient') then
   call run_transient_3d(trim(out_dir), nframes, width, height, body, tf, c_cam, me, nprocs, nthreads)
else
   if (me == 0) error stop 'iris_3d_bench: unknown mode (expected orbit or transient)'
endif

#ifdef FORESIGHT_USE_MPI
call MPI_Finalize(mpi_err)
#endif

contains
   subroutine run_transient_3d(odir, nf, w, h, bdy, tfun, foc, rk, np, nthr)
   !< Render `nf` evolving 3D supersonic shock+wake establishment frames (revolved meridian slice -> volume raycast).
   character(len=*),               intent(in) :: odir
   integer(I4P),                   intent(in) :: nf, w, h, nthr
   type(surface_object),           intent(in) :: bdy
   type(transfer_function_object), intent(in) :: tfun
   real(R8P),                      intent(in) :: foc(3)
   integer,                        intent(in) :: rk, np
   integer(I4P), parameter                    :: NX = 136_I4P, NR = 92_I4P
   real(R8P),    parameter                    :: S = 0.05_R8P
   real(R8P)                                  :: slice_xr(NX, NR), rb_p(NX), x, r, r_sh, r_re, front_x, tau
   real(R8P)                                  :: cam_pos(3), gmax_t, t_w
   type(volume_object)                        :: vt
   type(scene3d_object)                       :: sct
   type(batch_manifest_object)                :: mant
   integer(I4P)                               :: k, i, j, st
   integer(I8P)                               :: t0, t1, rt
   character(len=:), allocatable              :: errmsg, fn

   if (rk == 0) call ensure_directory(odir, st, errmsg)
#ifdef FORESIGHT_USE_MPI
   call MPI_Barrier(MPI_COMM_WORLD, mpi_err)
#endif

   do i = 1_I4P, NX
      x = -0.2_R8P + (real(i, R8P) - 0.5_R8P) * S
      if (x >= 0.0_R8P .and. x <= 1.2_R8P) then
         rb_p(i) = 0.50_R8P * (x / 1.2_R8P)**0.72_R8P
      elseif (x > 1.2_R8P .and. x <= 3.6_R8P) then
         rb_p(i) = 0.50_R8P
      else
         rb_p(i) = 0.0_R8P
      endif
   enddo

   cam_pos = foc + [-9.0_R8P, -8.5_R8P, 3.6_R8P]
   call system_clock(t0, rt)
   do k = int(rk + 1, I4P), nf, int(np, I4P)
      tau = real(k, R8P) / real(max(nf, 1_I4P), R8P)
      front_x = -0.1_R8P + 6.7_R8P * tau
      do i = 1_I4P, NX
         x = -0.2_R8P + (real(i, R8P) - 0.5_R8P) * S
         do j = 1_I4P, NR
            r = (real(j, R8P) - 0.5_R8P) * S
            if (x > front_x + 0.25_R8P) then
               slice_xr(i, j) = 0.0_R8P
            else
               r_sh = 0.12_R8P + 0.58_R8P * max(x + 0.10_R8P, 0.0_R8P)**0.88_R8P
               r_re = 0.36_R8P + 0.44_R8P * max(x - 3.6_R8P, 0.0_R8P)
               slice_xr(i, j) = (exp(-((r - r_sh) / 0.11_R8P)**2) + &
                                 0.55_R8P * exp(-((r - r_re) / 0.13_R8P)**2) * &
                                 (0.5_R8P + 0.5_R8P * tanh((x - 3.5_R8P) / 0.2_R8P)) + &
                                 0.30_R8P * exp(-((r - 0.22_R8P) / 0.18_R8P)**2) * &
                                 (0.5_R8P + 0.5_R8P * tanh((x - 3.6_R8P) / 0.2_R8P)) * &
                                 (0.6_R8P + 0.4_R8P * sin(3.5_R8P * x - 12.0_R8P * tau))) * &
                                (0.5_R8P + 0.5_R8P * tanh((front_x - x) / 0.18_R8P))
            endif
         enddo
      enddo
      call vt%revolve_slice(slice_xr, lo_x=-0.2_R8P, spacing=S, full=.true.)
      call vt%clean_body_radius(rb_p, skin_cells=2.2_R8P)
      call vt%gaussian_blur(0.65_R8P)
      gmax_t = 0.95_R8P
      call vt%to_u8(gmax_t, k_log=20.0_R8P, fade_len=0.5_R8P, mirror_y=.false., mirror_z=.false.)
      call vt%detect_bow_band(gmax_t, rb=rb_p, threshold=0.12_R8P, min_offset=0.15_R8P, width=0.30_R8P, mirrored=.true.)

      call sct%init(width=w, height=h, background='#ffffff', ssao=.true.)
      call sct%set_camera(cam_pos, foc, up=[0.0_R8P, 0.0_R8P, 1.0_R8P], fov_deg=30.0_R8P)
      call sct%add_surface(bdy, color='#5a5a5a', ambient=0.28_R8P, diffuse=0.68_R8P, specular=0.40_R8P, shininess=36.0_R8P)
      call sct%add_volume(vt, tfun, sample_step=0.5_R8P, shade=.true., cutaway=.true., &
                          cutaway_axis=1_I4P, cutaway_angle=90.0_R8P, cutaway_bow_only=.true.)
      fn = frame_filename(odir, 'frame', k, 'png')
      call sct%save(fn, st, errmsg)
      if (st /= 0_I4P) error stop 'iris_3d_bench transient save: '//errmsg
      call sct%free()
      call vt%free()
   enddo
#ifdef FORESIGHT_USE_MPI
   call MPI_Barrier(MPI_COMM_WORLD, mpi_err)
#endif
   call system_clock(t1)
   t_w = real(t1 - t0, R8P) / real(max(rt, 1_I8P), R8P)

   if (rk == 0) then
      call mant%init(nf)
      do k = 1_I4P, nf
         fn = frame_filename('.', 'frame', k, 'png')
         call mant%add(k, fn, time=0.05_R8P * real(k, R8P), iteration=int(k * 100_I4P, I8P), azimuth_deg=0.0_R8P)
      enddo
      call mant%write(odir//'/frames.txt', st, errmsg)
      if (st /= 0_I4P) error stop 'iris_3d_bench transient manifest: '//errmsg
      write(*, '(A,I0,A,I0,A,I0,A,I0,A,I0,A,F7.3,A,F6.2,A)') &
         'bench transient: frames=', nf, ' res=', w, 'x', h, ' ranks=', np, &
         ' threads=', nthr, ' wall=', t_w, 's fps=', real(nf, R8P) / max(t_w, 1.0e-6_R8P), ''
   endif
   endsubroutine run_transient_3d

   subroutine build_supersonic_amr_mesh(mesh, iostat, iomsg)
   type(mesh_object),             intent(out) :: mesh
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   integer(I4P), parameter                    :: NG = 2_I4P, NX_C = 82_I4P, NR_C = 56_I4P, NX_F = 116_I4P, NR_F = 72_I4P
   real(R8P), allocatable                     :: rho_c(:,:,:), rho_f(:,:,:)
   real(R8P)                                  :: dx_c, dx_f

   dx_c = 1.0_R8P / 12.0_R8P
   dx_f = 1.0_R8P / 24.0_R8P
   call mesh%init(2_I4P, ['r'])
   allocate(rho_c(NX_C + 2*NG, NR_C + 2*NG, NR_C + 2*NG))
   call eval_supersonic_rho(rho_c, [-0.2_R8P, 0.0_R8P, 0.0_R8P], dx_c, NX_C, NR_C, NR_C, NG)
   call mesh%set_block(1_I4P, 'coarse', [-0.2_R8P, 0.0_R8P, 0.0_R8P], [dx_c, dx_c, dx_c], [NX_C, NR_C, NR_C], &
                       ghosts=reshape([NG, NG, NG, NG, NG, NG], [2, 3]), level=0_I4P, iostat=iostat, iomsg=iomsg)
   if (iostat /= 0_I4P) return
   call mesh%set_field(1_I4P, 'r', rho_c, iostat, iomsg)
   if (iostat /= 0_I4P) return
   deallocate(rho_c)

   allocate(rho_f(NX_F + 2*NG, NR_F + 2*NG, NR_F + 2*NG))
   call eval_supersonic_rho(rho_f, [-0.2_R8P, 0.0_R8P, 0.0_R8P], dx_f, NX_F, NR_F, NR_F, NG)
   call mesh%set_block(2_I4P, 'fine', [-0.2_R8P, 0.0_R8P, 0.0_R8P], [dx_f, dx_f, dx_f], [NX_F, NR_F, NR_F], &
                       ghosts=reshape([NG, NG, NG, NG, NG, NG], [2, 3]), level=1_I4P, iostat=iostat, iomsg=iomsg)
   if (iostat /= 0_I4P) return
   call mesh%set_field(2_I4P, 'r', rho_f, iostat, iomsg)
   deallocate(rho_f)
   endsubroutine build_supersonic_amr_mesh

   subroutine eval_supersonic_rho(rho, lo, dx, nx, ny, nz, ng)
   real(R8P),    intent(out) :: rho(:,:,:)
   real(R8P),    intent(in)  :: lo(3), dx
   integer(I4P), intent(in)  :: nx, ny, nz, ng
   integer(I4P)              :: i, j, k
   real(R8P)                 :: x, y, z, r, r_bow, r_re, r_exp, val

   !$omp parallel do default(none) shared(rho, lo, dx, nx, ny, nz, ng) &
   !$omp private(k, j, i, x, y, z, r, r_bow, r_re, r_exp, val) schedule(static)
   do k = 1_I4P, nz + 2_I4P * ng
      z = lo(3) + (real(k - ng, R8P) - 0.5_R8P) * dx
      do j = 1_I4P, ny + 2_I4P * ng
         y = lo(2) + (real(j - ng, R8P) - 0.5_R8P) * dx
         r = sqrt(y * y + z * z)
         do i = 1_I4P, nx + 2_I4P * ng
            x = lo(1) + (real(i - ng, R8P) - 0.5_R8P) * dx
            val = 1.0_R8P
            if (x > -0.12_R8P) then
               r_bow = 0.08_R8P + 0.56_R8P * max(x + 0.12_R8P, 0.0_R8P)**0.88_R8P
               val = val + 2.6_R8P * (0.5_R8P * (1.0_R8P - tanh((r - r_bow) / 0.075_R8P)))
            endif
            if (x > 3.55_R8P) then
               r_exp = 0.50_R8P + 0.72_R8P * (x - 3.55_R8P)
               val = val - 1.1_R8P * (0.5_R8P * (1.0_R8P - tanh((r - r_exp) / 0.14_R8P))) * &
                     (0.5_R8P * (1.0_R8P + tanh((x - 3.60_R8P) / 0.08_R8P)))
            endif
            if (x > 4.25_R8P) then
               r_re = 0.24_R8P + 0.42_R8P * (x - 4.25_R8P)
               val = val + 0.95_R8P * (0.5_R8P * (1.0_R8P - tanh((r - r_re) / 0.09_R8P))) * &
                     (0.5_R8P * (1.0_R8P + tanh((x - 4.30_R8P) / 0.10_R8P)))
            endif
            rho(i, j, k) = max(0.15_R8P, val)
         enddo
      enddo
   enddo
   !$omp end parallel do
   endsubroutine eval_supersonic_rho

   subroutine build_body_radius_profile(v, bdy, rb_out)
   type(volume_object),    intent(in)  :: v
   type(surface_object),   intent(in)  :: bdy
   real(R8P), allocatable, intent(out) :: rb_out(:)
   integer(I4P)                        :: i, t, vidx
   real(R8P)                           :: px, py, pz, r

   allocate(rb_out(v%nx))
   rb_out = 0.0_R8P
   do t = 1_I4P, bdy%n_triangles
      do vidx = 1_I4P, 3_I4P
         px = bdy%v(1, vidx, t) ; py = bdy%v(2, vidx, t) ; pz = bdy%v(3, vidx, t)
         r = sqrt(py * py + pz * pz)
         i = int(floor((px - v%lo(1)) / v%spacing(1)), I4P) + 1_I4P
         if (i >= 1_I4P .and. i <= v%nx) rb_out(i) = max(rb_out(i), r)
      enddo
   enddo
   endsubroutine build_body_radius_profile

   subroutine build_fallback_projectile(surf, iostat, iomsg)
   type(surface_object),          intent(out) :: surf
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   integer(I4P), parameter                    :: NS = 40_I4P, NP = 36_I4P
   real(R8P)                                  :: xs(NS), rs(NS), th0, th1, x0, x1, r0, r1
   real(R8P)                                  :: p00(3), p10(3), p01(3), p11(3)
   real(R8P), allocatable                     :: tris(:,:,:)
   integer(I4P)                               :: i, j, nt

   do i = 1_I4P, NS
      xs(i) = 3.6_R8P * real(i - 1_I4P, R8P) / real(NS - 1_I4P, R8P)
      if (xs(i) <= 1.2_R8P) then
         rs(i) = 0.50_R8P * (xs(i) / 1.2_R8P)**0.72_R8P
      else
         rs(i) = 0.50_R8P
      endif
   enddo
   allocate(tris(3, 3, 2_I4P * (NS - 1_I4P) * NP + NP))
   nt = 0_I4P
   do i = 1_I4P, NS - 1_I4P
      x0 = xs(i) ; x1 = xs(i + 1_I4P) ; r0 = rs(i) ; r1 = rs(i + 1_I4P)
      do j = 1_I4P, NP
         th0 = 2.0_R8P * PI * real(j - 1_I4P, R8P) / real(NP, R8P)
         th1 = 2.0_R8P * PI * real(j, R8P) / real(NP, R8P)
         p00 = [x0, r0 * cos(th0), r0 * sin(th0)]
         p10 = [x1, r1 * cos(th0), r1 * sin(th0)]
         p01 = [x0, r0 * cos(th1), r0 * sin(th1)]
         p11 = [x1, r1 * cos(th1), r1 * sin(th1)]
         nt = nt + 1_I4P ; tris(:, 1, nt) = p00 ; tris(:, 2, nt) = p10 ; tris(:, 3, nt) = p11
         nt = nt + 1_I4P ; tris(:, 1, nt) = p00 ; tris(:, 2, nt) = p11 ; tris(:, 3, nt) = p01
      enddo
   enddo
   do j = 1_I4P, NP
      th0 = 2.0_R8P * PI * real(j - 1_I4P, R8P) / real(NP, R8P)
      th1 = 2.0_R8P * PI * real(j, R8P) / real(NP, R8P)
      nt = nt + 1_I4P
      tris(:, 1, nt) = [3.6_R8P, 0.0_R8P, 0.0_R8P]
      tris(:, 2, nt) = [3.6_R8P, 0.50_R8P * cos(th1), 0.50_R8P * sin(th1)]
      tris(:, 3, nt) = [3.6_R8P, 0.50_R8P * cos(th0), 0.50_R8P * sin(th0)]
   enddo
   call surf%set_triangles(tris(:, :, 1:nt), iostat, iomsg)
   endsubroutine build_fallback_projectile
endprogram iris_3d_bench
