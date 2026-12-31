!< foresight_optical_ray, nonlinear curved-ray Gladstone-Dale 3D optical raytracer and oblique paraxial LOS integrator.
module foresight_optical_ray
!< foresight_optical_ray, nonlinear curved-ray Gladstone-Dale 3D optical raytracer and oblique paraxial LOS integrator.
!<
!< Traces collimated rays at arbitrary oblique viewing angles through a uniform FP32 3D density volume (`volume_object`,
!< populated analytically or pooled from AMR/unstructured meshes via `volume_object%pool_mesh`):
!< - `paraxial = .false.` (default): 4th-order Runge-Kutta (RK4) integration of the eikonal ray equation
!<   `dx/ds = d`, `d(n*d)/ds = K * grad(rho)` (`n = 1 + K*rho`) in perturbation momentum form (full FP32 precision even
!<   for weak air refractive gradients `Delta n ~ 1e-4`), capturing ray bending, shock focusing, and sharp optical caustics.
!< - `paraxial = .true.`: straight-ray arbitrary oblique-angle LOS integration of `K*(rho - rho_ref)` and transverse
!<   density gradients `(K/n_ref) * grad_perp(rho)`.
!< - Dual CPU OpenMP (`default(none)`) and FUNDAL GPU (`DEV_OAC` / `DEV_OMP`) execution with zero GPU atomics: ray
!<   endpoints `(u_hit, v_hit)` are bilinearly splatted deterministically onto `irradiance(nu, nv)` on the host.
use foresight_gpu, only : gpu_init, gpu_is_available, gpu_sync
use foresight_optical_ray_kernels, only : optical_raytrace_dev
use foresight_volume, only : volume_object
use fundal, only : dev_alloc, dev_free, dev_memcpy_from_device, dev_memcpy_to_device, mydev
use penf, only : I4P, R4P, R8P

implicit none
private
public :: optical_ray_result
public :: optical_ray_spec
public :: optical_raytrace_volume

real(R4P), parameter :: Z_INF = 1.0e30_R4P

type :: optical_ray_spec
   !< Configuration for 3D optical raytracing through a density volume.
   real(R8P)    :: origin(3)         = [0.0_R8P, 0.0_R8P, -2.0_R8P] !< Camera/beam center point.
   real(R8P)    :: view_dir(3)       = [0.0_R8P, 0.0_R8P,  1.0_R8P] !< Collimated beam direction (toward detector).
   real(R8P)    :: up(3)             = [0.0_R8P, 1.0_R8P,  0.0_R8P] !< Nominal detector vertical axis.
   real(R8P)    :: width             = 2.0_R8P                      !< Beam/detector horizontal span [world units].
   real(R8P)    :: height            = 2.0_R8P                      !< Beam/detector vertical span [world units].
   integer(I4P) :: nu                = 256_I4P                      !< Detector horizontal resolution [px].
   integer(I4P) :: nv                = 256_I4P                      !< Detector vertical resolution [px].
   real(R8P)    :: gladstone_dale    = 2.26e-4_R8P                  !< Gladstone-Dale constant `K` (`n = 1 + K*rho`).
   real(R8P)    :: rho_ref           = 0.0_R8P                      !< Reference freestream density (`n_ref = 1 + K*rho_ref`).
   real(R8P)    :: step_scale        = 0.5_R8P                      !< RK4 / LOS step size in voxel spacings.
   real(R8P)    :: screen_distance   = 1.0_R8P                      !< Free-space propagation distance past volume exit plane.
   logical      :: paraxial          = .false.                      !< `.false.` = RK4 curved rays; `.true.` = oblique LOS.
endtype optical_ray_spec

type :: optical_ray_result
   !< Outputs of `optical_raytrace_volume` on the `(nu, nv)` detector grid.
   integer(I4P)           :: nu = 0_I4P, nv = 0_I4P
   real(R8P)              :: extent(4) = [0.0_R8P, 1.0_R8P, 0.0_R8P, 1.0_R8P] !< Detector extent `[u_min, u_max, v_min, v_max]`.
   real(R8P), allocatable :: eps_u(:,:)      !< Exit horizontal deflection angle [rad] `(nu, nv)`.
   real(R8P), allocatable :: eps_v(:,:)      !< Exit vertical deflection angle [rad] `(nu, nv)`.
   real(R8P), allocatable :: opl(:,:)        !< Optical path length difference `int K*(rho - rho_ref) ds` `(nu, nv)`.
   real(R8P), allocatable :: irradiance(:,:) !< Bilinearly splatted detector irradiance (`1.0` = uniform) `(nu, nv)`.
   real(R8P), allocatable :: u_hit(:,:)      !< Detector screen horizontal hit coordinate `(nu, nv)`.
   real(R8P), allocatable :: v_hit(:,:)      !< Detector screen vertical hit coordinate `(nu, nv)`.
   contains
      procedure, pass(self) :: free !< Deallocate all detector arrays.
endtype optical_ray_result

contains
   subroutine free(self)
   !< Release all allocated detector arrays in `self`.
   class(optical_ray_result), intent(inout) :: self

   self%nu = 0_I4P ; self%nv = 0_I4P
   if (allocated(self%eps_u))      deallocate(self%eps_u)
   if (allocated(self%eps_v))      deallocate(self%eps_v)
   if (allocated(self%opl))        deallocate(self%opl)
   if (allocated(self%irradiance)) deallocate(self%irradiance)
   if (allocated(self%u_hit))      deallocate(self%u_hit)
   if (allocated(self%v_hit))      deallocate(self%v_hit)
   endsubroutine free

   subroutine optical_raytrace_volume(vol, spec, res, iostat, iomsg, use_gpu)
   !< Trace `spec%nu x spec%nv` collimated rays through FP32 3D density volume `vol` (RK4 curved rays or paraxial oblique
   !< LOS), running on FUNDAL GPU (`DEV_OAC` / `DEV_OMP`) when available or CPU OpenMP fallback, then deterministically
   !< bilinear-splatting detector hit positions onto `res%irradiance(nu, nv)`.
   type(volume_object),           intent(in)           :: vol
   type(optical_ray_spec),        intent(in)           :: spec
   type(optical_ray_result),      intent(out)          :: res
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   logical,                       intent(in), optional :: use_gpu

   integer(I4P)           :: nx, ny, nz, nu, nv, ierr, iu, iv, c_i, c_j, c_k
   real(R8P)              :: w_vec(3), u_vec(3), v_vec(3), nrm, c_w, w_plane8
   real(R4P)              :: vlo(3), vhi(3), vsp(3), inv_sp(3), org(3), uv(3), vv(3), wv(3)
   real(R4P)              :: width, height, k_gd, rho_ref, n_ref, step_s, l_screen, w_plane
   real(R4P), allocatable :: eps_u4(:,:), eps_v4(:,:), opl4(:,:), uh4(:,:), vh4(:,:)
   real(R4P), pointer     :: rho_d(:,:,:), eps_u_d(:,:), eps_v_d(:,:), opl_d(:,:), uh_d(:,:), vh_d(:,:)
   logical                :: run_gpu

   iostat = 0_I4P ; iomsg = ''
   call res%free()
   if (.not. allocated(vol%v)) then
      iostat = 1_I4P ; iomsg = 'optical_raytrace_volume: vol%v is not allocated' ; return
   endif
   nx = size(vol%v, 1, kind=I4P) ; ny = size(vol%v, 2, kind=I4P) ; nz = size(vol%v, 3, kind=I4P)
   nu = spec%nu ; nv = spec%nv
   if (nx < 2_I4P .or. ny < 2_I4P .or. nz < 2_I4P .or. nu < 1_I4P .or. nv < 1_I4P) then
      iostat = 1_I4P ; iomsg = 'optical_raytrace_volume: invalid volume or detector dimensions' ; return
   endif
   if (spec%width <= 0.0_R8P .or. spec%height <= 0.0_R8P) then
      iostat = 1_I4P ; iomsg = 'optical_raytrace_volume: width and height must be positive' ; return
   endif

   ! Orthonormal right-handed beam basis (u_vec, v_vec, w_vec) with u x v = w
   nrm = sqrt(dot_product(spec%view_dir, spec%view_dir))
   if (nrm <= 1.0e-20_R8P) then
      iostat = 1_I4P ; iomsg = 'optical_raytrace_volume: zero view_dir' ; return
   endif
   w_vec = spec%view_dir / nrm
   u_vec = cross3_r8(spec%up, w_vec)
   nrm = sqrt(dot_product(u_vec, u_vec))
   if (nrm <= 1.0e-12_R8P) then
      if (abs(w_vec(3)) < 0.9_R8P) then
         u_vec = cross3_r8([0.0_R8P, 0.0_R8P, 1.0_R8P], w_vec)
      else
         u_vec = cross3_r8([0.0_R8P, 1.0_R8P, 0.0_R8P], w_vec)
      endif
      nrm = sqrt(dot_product(u_vec, u_vec))
   endif
   u_vec = u_vec / max(nrm, 1.0e-30_R8P)
   v_vec = cross3_r8(w_vec, u_vec)
   v_vec = v_vec / max(sqrt(dot_product(v_vec, v_vec)), 1.0e-30_R8P)

   vlo = real(vol%lo, R4P)
   vsp = real(vol%spacing, R4P)
   vhi = vlo + real([nx, ny, nz], R4P) * vsp
   inv_sp = 1.0_R4P / max(vsp, 1.0e-30_R4P)

   ! Exit reference plane = furthest corner of volume AABB along beam direction w_vec
   w_plane8 = -huge(1.0_R8P)
   do c_k = 0_I4P, 1_I4P
      do c_j = 0_I4P, 1_I4P
         do c_i = 0_I4P, 1_I4P
            c_w = (real(vlo(1), R8P) + real(c_i, R8P) * real(vhi(1) - vlo(1), R8P)) * w_vec(1) + &
                  (real(vlo(2), R8P) + real(c_j, R8P) * real(vhi(2) - vlo(2), R8P)) * w_vec(2) + &
                  (real(vlo(3), R8P) + real(c_k, R8P) * real(vhi(3) - vlo(3), R8P)) * w_vec(3)
            w_plane8 = max(w_plane8, c_w)
         enddo
      enddo
   enddo

   org = real(spec%origin, R4P)
   uv = real(u_vec, R4P) ; vv = real(v_vec, R4P) ; wv = real(w_vec, R4P)
   width = real(spec%width, R4P) ; height = real(spec%height, R4P)
   k_gd = real(spec%gladstone_dale, R4P)
   rho_ref = real(spec%rho_ref, R4P)
   n_ref = 1.0_R4P + k_gd * rho_ref
   step_s = real(max(spec%step_scale, 0.05_R8P), R4P) * minval(vsp)
   l_screen = real(max(spec%screen_distance, 0.0_R8P), R4P)
   w_plane = real(w_plane8, R4P)

   allocate(eps_u4(nu, nv), eps_v4(nu, nv), opl4(nu, nv), uh4(nu, nv), vh4(nu, nv))

   run_gpu = gpu_is_available()
   if (present(use_gpu)) run_gpu = use_gpu .and. gpu_is_available()

   if (run_gpu) then
      call gpu_init()
      call dev_alloc(fptr_dev=rho_d,   ubounds=[nx, ny, nz], ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=eps_u_d, ubounds=[nu, nv],     ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=eps_v_d, ubounds=[nu, nv],     ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=opl_d,   ubounds=[nu, nv],     ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=uh_d,    ubounds=[nu, nv],     ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=vh_d,    ubounds=[nu, nv],     ierr=ierr, dev_id=mydev)
      call dev_memcpy_to_device(dst=rho_d, src=vol%v, ierr=ierr)

      call optical_raytrace_dev(nx, ny, nz, nu, nv, rho_d, eps_u_d, eps_v_d, opl_d, uh_d, vh_d, &
                                vlo(1), vlo(2), vlo(3), vhi(1), vhi(2), vhi(3), inv_sp(1), inv_sp(2), inv_sp(3), &
                                org(1), org(2), org(3), uv(1), uv(2), uv(3), vv(1), vv(2), vv(3), wv(1), wv(2), wv(3), &
                                width, height, k_gd, rho_ref, n_ref, step_s, l_screen, w_plane, &
                                merge(1_I4P, 0_I4P, spec%paraxial))
      call gpu_sync()
      call dev_memcpy_from_device(dst=eps_u4, src=eps_u_d, ierr=ierr)
      call dev_memcpy_from_device(dst=eps_v4, src=eps_v_d, ierr=ierr)
      call dev_memcpy_from_device(dst=opl4,   src=opl_d,   ierr=ierr)
      call dev_memcpy_from_device(dst=uh4,    src=uh_d,    ierr=ierr)
      call dev_memcpy_from_device(dst=vh4,    src=vh_d,    ierr=ierr)

      call dev_free(rho_d,   mydev)
      call dev_free(eps_u_d, mydev)
      call dev_free(eps_v_d, mydev)
      call dev_free(opl_d,   mydev)
      call dev_free(uh_d,    mydev)
      call dev_free(vh_d,    mydev)
   else
      call optical_raytrace_host(nx, ny, nz, nu, nv, vol%v, eps_u4, eps_v4, opl4, uh4, vh4, &
                                 vlo, vhi, inv_sp, org, uv, vv, wv, &
                                 width, height, k_gd, rho_ref, n_ref, step_s, l_screen, w_plane, spec%paraxial)
   endif

   res%nu = nu ; res%nv = nv
   res%extent = [-0.5_R8P * spec%width, 0.5_R8P * spec%width, -0.5_R8P * spec%height, 0.5_R8P * spec%height]
   allocate(res%eps_u(nu, nv), res%eps_v(nu, nv), res%opl(nu, nv), &
            res%u_hit(nu, nv), res%v_hit(nu, nv), res%irradiance(nu, nv))
   res%eps_u = real(eps_u4, R8P)
   res%eps_v = real(eps_v4, R8P)
   res%opl   = real(opl4, R8P)
   res%u_hit = real(uh4, R8P)
   res%v_hit = real(vh4, R8P)

   ! Deterministic host-side bilinear splatting onto irradiance(nu, nv) (exact energy conservation, zero atomics)
   call splat_irradiance(nu, nv, spec%width, spec%height, res%u_hit, res%v_hit, res%irradiance)
   endsubroutine optical_raytrace_volume

   subroutine optical_raytrace_host(nx, ny, nz, nu, nv, rho, eps_u, eps_v, opl, u_hit, v_hit, &
                                    vlo, vhi, inv_sp, org, u, v, w, &
                                    width, height, k_gd, rho_ref, n_ref, step_s, l_screen, w_plane, paraxial)
   !< CPU OpenMP (`default(none)`) implementation bit-matched to `optical_raytrace_dev`.
   integer(I4P), intent(in)  :: nx, ny, nz, nu, nv
   real(R4P),    intent(in)  :: rho(nx, ny, nz)
   real(R4P),    intent(out) :: eps_u(nu, nv), eps_v(nu, nv), opl(nu, nv), u_hit(nu, nv), v_hit(nu, nv)
   real(R4P),    intent(in)  :: vlo(3), vhi(3), inv_sp(3), org(3), u(3), v(3), w(3)
   real(R4P),    intent(in)  :: width, height, k_gd, rho_ref, n_ref, step_s, l_screen, w_plane
   logical,      intent(in)  :: paraxial

   integer(I4P) :: iu, iv, nsteps, st, i0, j0, k0, i1, j1, k1, im, ip, jm, jp, km, kp, stage
   real(R4P)    :: du_px, dv_px, u0, v0, ro(3), iw(3), w_det, inv_nref
   real(R4P)    :: t0x, t1x, t0y, t1y, t0z, t1z, tmin, tmax, t, t_next, ds
   real(R4P)    :: x(3), dv(3), d(3), vmag, inv_v, opl_acc, kx(3), kv(3), ax(3), av(3), px(3), qv(3)
   real(R4P)    :: fx, fy, fz, tx, ty, tz, s000, s100, s010, s110, s001, s101, s011, s111, rval, gx, gy, gz
   real(R4P)    :: w00, w10, w01, w11, fm, f0, f1, fp
   real(R4P)    :: s_det, xh(3), du_sum, dv_sum, dw_ex, n_ex, kopl, c_rk

   du_px = width / real(max(nu, 1_I4P), R4P)
   dv_px = height / real(max(nv, 1_I4P), R4P)
   inv_nref = 1.0_R4P / max(n_ref, 1.0e-6_R4P)
   w_det = w_plane + l_screen
   if (abs(w(1)) > 1.0e-12_R4P) then ; iw(1) = 1.0_R4P / w(1) ; else ; iw(1) = 0.0_R4P ; endif
   if (abs(w(2)) > 1.0e-12_R4P) then ; iw(2) = 1.0_R4P / w(2) ; else ; iw(2) = 0.0_R4P ; endif
   if (abs(w(3)) > 1.0e-12_R4P) then ; iw(3) = 1.0_R4P / w(3) ; else ; iw(3) = 0.0_R4P ; endif

   !$omp parallel do default(none) &
   !$omp shared(nx, ny, nz, nu, nv, rho, eps_u, eps_v, opl, u_hit, v_hit, vlo, vhi, inv_sp, org, u, v, w, iw, &
   !$omp        width, height, du_px, dv_px, k_gd, rho_ref, n_ref, inv_nref, step_s, l_screen, w_det, paraxial) &
   !$omp private(iu, iv, nsteps, st, i0, j0, k0, i1, j1, k1, im, ip, jm, jp, km, kp, stage, &
   !$omp         u0, v0, ro, t0x, t1x, t0y, t1y, t0z, t1z, &
   !$omp         tmin, tmax, t, t_next, ds, x, dv, d, vmag, inv_v, opl_acc, kx, kv, ax, av, px, qv, &
   !$omp         fx, fy, fz, tx, ty, tz, s000, s100, s010, s110, s001, s101, s011, s111, rval, gx, gy, gz, &
   !$omp         w00, w10, w01, w11, fm, f0, f1, fp, &
   !$omp         s_det, xh, du_sum, dv_sum, dw_ex, n_ex, kopl, c_rk) &
   !$omp schedule(dynamic, 4)
   do iv = 1_I4P, nv
      v0 = -0.5_R4P * height + (real(iv, R4P) - 0.5_R4P) * dv_px
      do iu = 1_I4P, nu
         u0 = -0.5_R4P * width + (real(iu, R4P) - 0.5_R4P) * du_px
         ro = org + u0 * u + v0 * v

         if (abs(w(1)) > 1.0e-12_R4P) then
            t0x = (vlo(1) - ro(1)) * iw(1) ; t1x = (vhi(1) - ro(1)) * iw(1)
         elseif (ro(1) < vlo(1) .or. ro(1) > vhi(1)) then
            eps_u(iu, iv) = 0.0_R4P ; eps_v(iu, iv) = 0.0_R4P ; opl(iu, iv) = 0.0_R4P
            u_hit(iu, iv) = u0 ; v_hit(iu, iv) = v0
            cycle
         else
            t0x = -Z_INF ; t1x = Z_INF
         endif
         if (abs(w(2)) > 1.0e-12_R4P) then
            t0y = (vlo(2) - ro(2)) * iw(2) ; t1y = (vhi(2) - ro(2)) * iw(2)
         elseif (ro(2) < vlo(2) .or. ro(2) > vhi(2)) then
            eps_u(iu, iv) = 0.0_R4P ; eps_v(iu, iv) = 0.0_R4P ; opl(iu, iv) = 0.0_R4P
            u_hit(iu, iv) = u0 ; v_hit(iu, iv) = v0
            cycle
         else
            t0y = -Z_INF ; t1y = Z_INF
         endif
         if (abs(w(3)) > 1.0e-12_R4P) then
            t0z = (vlo(3) - ro(3)) * iw(3) ; t1z = (vhi(3) - ro(3)) * iw(3)
         elseif (ro(3) < vlo(3) .or. ro(3) > vhi(3)) then
            eps_u(iu, iv) = 0.0_R4P ; eps_v(iu, iv) = 0.0_R4P ; opl(iu, iv) = 0.0_R4P
            u_hit(iu, iv) = u0 ; v_hit(iu, iv) = v0
            cycle
         else
            t0z = -Z_INF ; t1z = Z_INF
         endif

         tmin = max(min(t0x, t1x), max(min(t0y, t1y), min(t0z, t1z)))
         tmax = min(max(t0x, t1x), min(max(t0y, t1y), max(t0z, t1z)))
         if (tmax <= tmin + 1.0e-6_R4P) then
            eps_u(iu, iv) = 0.0_R4P ; eps_v(iu, iv) = 0.0_R4P ; opl(iu, iv) = 0.0_R4P
            u_hit(iu, iv) = u0 ; v_hit(iu, iv) = v0
            cycle
         endif

         if (paraxial) then
            opl_acc = 0.0_R4P ; du_sum = 0.0_R4P ; dv_sum = 0.0_R4P
            t = tmin
            nsteps = int((tmax - tmin) / step_s, I4P) + 4_I4P
            st = 0_I4P
            do while (t < tmax .and. st < nsteps)
               st = st + 1_I4P
               t_next = min(t + step_s, tmax)
               ds = t_next - t
               if (ds <= 1.0e-7_R4P) exit
               px = ro + (t + 0.5_R4P * ds) * w
               fx = (px(1) - vlo(1)) * inv_sp(1) + 0.5_R4P
               fy = (px(2) - vlo(2)) * inv_sp(2) + 0.5_R4P
               fz = (px(3) - vlo(3)) * inv_sp(3) + 0.5_R4P
               i0 = min(max(int(floor(fx), I4P), 1_I4P), nx - 1_I4P) ; i1 = i0 + 1_I4P
               tx = min(max(fx - real(i0, R4P), 0.0_R4P), 1.0_R4P)
               j0 = min(max(int(floor(fy), I4P), 1_I4P), ny - 1_I4P) ; j1 = j0 + 1_I4P
               ty = min(max(fy - real(j0, R4P), 0.0_R4P), 1.0_R4P)
               k0 = min(max(int(floor(fz), I4P), 1_I4P), nz - 1_I4P) ; k1 = k0 + 1_I4P
               tz = min(max(fz - real(k0, R4P), 0.0_R4P), 1.0_R4P)
               im = max(i0 - 1_I4P, 1_I4P) ; ip = min(i1 + 1_I4P, nx)
               jm = max(j0 - 1_I4P, 1_I4P) ; jp = min(j1 + 1_I4P, ny)
               km = max(k0 - 1_I4P, 1_I4P) ; kp = min(k1 + 1_I4P, nz)
               s000 = rho(i0, j0, k0) ; s100 = rho(i1, j0, k0)
               s010 = rho(i0, j1, k0) ; s110 = rho(i1, j1, k0)
               s001 = rho(i0, j0, k1) ; s101 = rho(i1, j0, k1)
               s011 = rho(i0, j1, k1) ; s111 = rho(i1, j1, k1)
               w00 = (1.0_R4P - ty) * (1.0_R4P - tz) ; w10 = ty * (1.0_R4P - tz)
               w01 = (1.0_R4P - ty) * tz             ; w11 = ty * tz
               fm = w00*rho(im,j0,k0) + w10*rho(im,j1,k0) + w01*rho(im,j0,k1) + w11*rho(im,j1,k1)
               f0 = w00*s000 + w10*s010 + w01*s001 + w11*s011
               f1 = w00*s100 + w10*s110 + w01*s101 + w11*s111
               fp = w00*rho(ip,j0,k0) + w10*rho(ip,j1,k0) + w01*rho(ip,j0,k1) + w11*rho(ip,j1,k1)
               rval = (1.0_R4P - tx) * f0 + tx * f1
               if (i0 > 1_I4P .and. i1 < nx) then
                  gx = ((-(3.0_R4P*tx*tx - 6.0_R4P*tx + 2.0_R4P)*fm + 3.0_R4P*(3.0_R4P*tx*tx - 4.0_R4P*tx - 1.0_R4P)*f0 - &
                         3.0_R4P*(3.0_R4P*tx*tx - 2.0_R4P*tx - 2.0_R4P)*f1 + (3.0_R4P*tx*tx - 1.0_R4P)*fp) / 6.0_R4P) * inv_sp(1)
               else
                  gx = ((1.0_R4P - tx)*(f1 - fm)/real(i1 - im, R4P) + tx*(fp - f0)/real(ip - i0, R4P)) * inv_sp(1)
               endif
               w00 = (1.0_R4P - tx) * (1.0_R4P - tz) ; w10 = tx * (1.0_R4P - tz)
               w01 = (1.0_R4P - tx) * tz             ; w11 = tx * tz
               fm = w00*rho(i0,jm,k0) + w10*rho(i1,jm,k0) + w01*rho(i0,jm,k1) + w11*rho(i1,jm,k1)
               f0 = w00*s000 + w10*s100 + w01*s001 + w11*s101
               f1 = w00*s010 + w10*s110 + w01*s011 + w11*s111
               fp = w00*rho(i0,jp,k0) + w10*rho(i1,jp,k0) + w01*rho(i0,jp,k1) + w11*rho(i1,jp,k1)
               if (j0 > 1_I4P .and. j1 < ny) then
                  gy = ((-(3.0_R4P*ty*ty - 6.0_R4P*ty + 2.0_R4P)*fm + 3.0_R4P*(3.0_R4P*ty*ty - 4.0_R4P*ty - 1.0_R4P)*f0 - &
                         3.0_R4P*(3.0_R4P*ty*ty - 2.0_R4P*ty - 2.0_R4P)*f1 + (3.0_R4P*ty*ty - 1.0_R4P)*fp) / 6.0_R4P) * inv_sp(2)
               else
                  gy = ((1.0_R4P - ty)*(f1 - fm)/real(j1 - jm, R4P) + ty*(fp - f0)/real(jp - j0, R4P)) * inv_sp(2)
               endif
               w00 = (1.0_R4P - tx) * (1.0_R4P - ty) ; w10 = tx * (1.0_R4P - ty)
               w01 = (1.0_R4P - tx) * ty             ; w11 = tx * ty
               fm = w00*rho(i0,j0,km) + w10*rho(i1,j0,km) + w01*rho(i0,j1,km) + w11*rho(i1,j1,km)
               f0 = w00*s000 + w10*s100 + w01*s010 + w11*s110
               f1 = w00*s001 + w10*s101 + w01*s011 + w11*s111
               fp = w00*rho(i0,j0,kp) + w10*rho(i1,j0,kp) + w01*rho(i0,j1,kp) + w11*rho(i1,j1,kp)
               if (k0 > 1_I4P .and. k1 < nz) then
                  gz = ((-(3.0_R4P*tz*tz - 6.0_R4P*tz + 2.0_R4P)*fm + 3.0_R4P*(3.0_R4P*tz*tz - 4.0_R4P*tz - 1.0_R4P)*f0 - &
                         3.0_R4P*(3.0_R4P*tz*tz - 2.0_R4P*tz - 2.0_R4P)*f1 + (3.0_R4P*tz*tz - 1.0_R4P)*fp) / 6.0_R4P) * inv_sp(3)
               else
                  gz = ((1.0_R4P - tz)*(f1 - fm)/real(k1 - km, R4P) + tz*(fp - f0)/real(kp - k0, R4P)) * inv_sp(3)
               endif
               opl_acc = opl_acc + k_gd * (rval - rho_ref) * ds
               du_sum = du_sum + (gx * u(1) + gy * u(2) + gz * u(3)) * ds
               dv_sum = dv_sum + (gx * v(1) + gy * v(2) + gz * v(3)) * ds
               t = t_next
            enddo
            eps_u(iu, iv) = (k_gd * inv_nref) * du_sum
            eps_v(iu, iv) = (k_gd * inv_nref) * dv_sum
            opl(iu, iv) = opl_acc
            u_hit(iu, iv) = u0 + l_screen * eps_u(iu, iv)
            v_hit(iu, iv) = v0 + l_screen * eps_v(iu, iv)
         else
            x = ro + tmin * w
            dv = 0.0_R4P
            opl_acc = 0.0_R4P
            nsteps = int(2.5_R4P * (tmax - tmin) / step_s, I4P) + 16_I4P
            ds = step_s
            do st = 1_I4P, nsteps
               ax = 0.0_R4P ; av = 0.0_R4P ; kopl = 0.0_R4P
               kx = 0.0_R4P ; kv = 0.0_R4P
               do stage = 1_I4P, 4_I4P
                  if (stage == 1_I4P) then
                     px = x ; qv = dv ; c_rk = 1.0_R4P / 6.0_R4P
                  elseif (stage == 2_I4P .or. stage == 3_I4P) then
                     px = x + 0.5_R4P * ds * kx ; qv = dv + 0.5_R4P * ds * kv ; c_rk = 2.0_R4P / 6.0_R4P
                  else
                     px = x + ds * kx ; qv = dv + ds * kv ; c_rk = 1.0_R4P / 6.0_R4P
                  endif

                  d = n_ref * w + qv
                  vmag = sqrt(d(1) * d(1) + d(2) * d(2) + d(3) * d(3))
                  inv_v = 1.0_R4P / max(vmag, 1.0e-12_R4P)
                  kx = d * inv_v

                  if (px(1) >= vlo(1) .and. px(1) <= vhi(1) .and. px(2) >= vlo(2) .and. px(2) <= vhi(2) .and. &
                      px(3) >= vlo(3) .and. px(3) <= vhi(3)) then
                     fx = (px(1) - vlo(1)) * inv_sp(1) + 0.5_R4P
                     fy = (px(2) - vlo(2)) * inv_sp(2) + 0.5_R4P
                     fz = (px(3) - vlo(3)) * inv_sp(3) + 0.5_R4P
                     i0 = min(max(int(floor(fx), I4P), 1_I4P), nx - 1_I4P) ; i1 = i0 + 1_I4P
                     tx = min(max(fx - real(i0, R4P), 0.0_R4P), 1.0_R4P)
                     j0 = min(max(int(floor(fy), I4P), 1_I4P), ny - 1_I4P) ; j1 = j0 + 1_I4P
                     ty = min(max(fy - real(j0, R4P), 0.0_R4P), 1.0_R4P)
                     k0 = min(max(int(floor(fz), I4P), 1_I4P), nz - 1_I4P) ; k1 = k0 + 1_I4P
                     tz = min(max(fz - real(k0, R4P), 0.0_R4P), 1.0_R4P)
                     im = max(i0 - 1_I4P, 1_I4P) ; ip = min(i1 + 1_I4P, nx)
                     jm = max(j0 - 1_I4P, 1_I4P) ; jp = min(j1 + 1_I4P, ny)
                     km = max(k0 - 1_I4P, 1_I4P) ; kp = min(k1 + 1_I4P, nz)
                     s000 = rho(i0, j0, k0) ; s100 = rho(i1, j0, k0)
                     s010 = rho(i0, j1, k0) ; s110 = rho(i1, j1, k0)
                     s001 = rho(i0, j0, k1) ; s101 = rho(i1, j0, k1)
                     s011 = rho(i0, j1, k1) ; s111 = rho(i1, j1, k1)
                     w00 = (1.0_R4P - ty) * (1.0_R4P - tz) ; w10 = ty * (1.0_R4P - tz)
                     w01 = (1.0_R4P - ty) * tz             ; w11 = ty * tz
                     fm = w00*rho(im,j0,k0) + w10*rho(im,j1,k0) + w01*rho(im,j0,k1) + w11*rho(im,j1,k1)
                     f0 = w00*s000 + w10*s010 + w01*s001 + w11*s011
                     f1 = w00*s100 + w10*s110 + w01*s101 + w11*s111
                     fp = w00*rho(ip,j0,k0) + w10*rho(ip,j1,k0) + w01*rho(ip,j0,k1) + w11*rho(ip,j1,k1)
                     rval = (1.0_R4P - tx) * f0 + tx * f1
                     if (i0 > 1_I4P .and. i1 < nx) then
                        gx = ((-(3.0_R4P*tx*tx - 6.0_R4P*tx + 2.0_R4P)*fm + &
                               3.0_R4P*(3.0_R4P*tx*tx - 4.0_R4P*tx - 1.0_R4P)*f0 - &
                               3.0_R4P*(3.0_R4P*tx*tx - 2.0_R4P*tx - 2.0_R4P)*f1 + &
                               (3.0_R4P*tx*tx - 1.0_R4P)*fp) / 6.0_R4P) * inv_sp(1)
                     else
                        gx = ((1.0_R4P - tx)*(f1 - fm)/real(i1 - im, R4P) + tx*(fp - f0)/real(ip - i0, R4P)) * inv_sp(1)
                     endif
                     w00 = (1.0_R4P - tx) * (1.0_R4P - tz) ; w10 = tx * (1.0_R4P - tz)
                     w01 = (1.0_R4P - tx) * tz             ; w11 = tx * tz
                     fm = w00*rho(i0,jm,k0) + w10*rho(i1,jm,k0) + w01*rho(i0,jm,k1) + w11*rho(i1,jm,k1)
                     f0 = w00*s000 + w10*s100 + w01*s001 + w11*s101
                     f1 = w00*s010 + w10*s110 + w01*s011 + w11*s111
                     fp = w00*rho(i0,jp,k0) + w10*rho(i1,jp,k0) + w01*rho(i0,jp,k1) + w11*rho(i1,jp,k1)
                     if (j0 > 1_I4P .and. j1 < ny) then
                        gy = ((-(3.0_R4P*ty*ty - 6.0_R4P*ty + 2.0_R4P)*fm + &
                               3.0_R4P*(3.0_R4P*ty*ty - 4.0_R4P*ty - 1.0_R4P)*f0 - &
                               3.0_R4P*(3.0_R4P*ty*ty - 2.0_R4P*ty - 2.0_R4P)*f1 + &
                               (3.0_R4P*ty*ty - 1.0_R4P)*fp) / 6.0_R4P) * inv_sp(2)
                     else
                        gy = ((1.0_R4P - ty)*(f1 - fm)/real(j1 - jm, R4P) + ty*(fp - f0)/real(jp - j0, R4P)) * inv_sp(2)
                     endif
                     w00 = (1.0_R4P - tx) * (1.0_R4P - ty) ; w10 = tx * (1.0_R4P - ty)
                     w01 = (1.0_R4P - tx) * ty             ; w11 = tx * ty
                     fm = w00*rho(i0,j0,km) + w10*rho(i1,j0,km) + w01*rho(i0,j1,km) + w11*rho(i1,j1,km)
                     f0 = w00*s000 + w10*s100 + w01*s010 + w11*s110
                     f1 = w00*s001 + w10*s101 + w01*s011 + w11*s111
                     fp = w00*rho(i0,j0,kp) + w10*rho(i1,j0,kp) + w01*rho(i0,j1,kp) + w11*rho(i1,j1,kp)
                     if (k0 > 1_I4P .and. k1 < nz) then
                        gz = ((-(3.0_R4P*tz*tz - 6.0_R4P*tz + 2.0_R4P)*fm + &
                               3.0_R4P*(3.0_R4P*tz*tz - 4.0_R4P*tz - 1.0_R4P)*f0 - &
                               3.0_R4P*(3.0_R4P*tz*tz - 2.0_R4P*tz - 2.0_R4P)*f1 + &
                               (3.0_R4P*tz*tz - 1.0_R4P)*fp) / 6.0_R4P) * inv_sp(3)
                     else
                        gz = ((1.0_R4P - tz)*(f1 - fm)/real(k1 - km, R4P) + tz*(fp - f0)/real(kp - k0, R4P)) * inv_sp(3)
                     endif
                     kv = [k_gd * gx, k_gd * gy, k_gd * gz]
                     kopl = kopl + c_rk * k_gd * (rval - rho_ref)
                  else
                     kv = 0.0_R4P
                  endif

                  ax = ax + c_rk * kx ; av = av + c_rk * kv
               enddo

               x = x + ds * ax ; dv = dv + ds * av ; opl_acc = opl_acc + ds * kopl
               if (st > 1_I4P) then
                  if (x(1) < vlo(1) .or. x(1) > vhi(1) .or. x(2) < vlo(2) .or. x(2) > vhi(2) .or. &
                      x(3) < vlo(3) .or. x(3) > vhi(3)) exit
               endif
            enddo

            d = n_ref * w + dv
            n_ex = sqrt(d(1) * d(1) + d(2) * d(2) + d(3) * d(3))
            inv_v = 1.0_R4P / max(n_ex, 1.0e-12_R4P)
            d = d * inv_v
            eps_u(iu, iv) = (dv(1) * u(1) + dv(2) * u(2) + dv(3) * u(3)) * inv_v
            eps_v(iu, iv) = (dv(1) * v(1) + dv(2) * v(2) + dv(3) * v(3)) * inv_v
            opl(iu, iv) = opl_acc

            dw_ex = d(1) * w(1) + d(2) * w(2) + d(3) * w(3)
            if (dw_ex > 1.0e-4_R4P) then
               s_det = (w_det - (x(1) * w(1) + x(2) * w(2) + x(3) * w(3))) / dw_ex
               xh = x + s_det * d
               u_hit(iu, iv) = (xh(1) - org(1)) * u(1) + (xh(2) - org(2)) * u(2) + (xh(3) - org(3)) * u(3)
               v_hit(iu, iv) = (xh(1) - org(1)) * v(1) + (xh(2) - org(2)) * v(2) + (xh(3) - org(3)) * v(3)
            else
               u_hit(iu, iv) = Z_INF ; v_hit(iu, iv) = Z_INF
            endif
         endif
      enddo
   enddo
   !$omp end parallel do
   endsubroutine optical_raytrace_host

   pure subroutine splat_irradiance(nu, nv, width, height, u_hit, v_hit, irr)
   !< Deterministically bilinear-splat ray detector hit positions `(u_hit, v_hit)` onto `irr(nu, nv)`.
   integer(I4P), intent(in)  :: nu, nv
   real(R8P),    intent(in)  :: width, height
   real(R8P),    intent(in)  :: u_hit(nu, nv), v_hit(nu, nv)
   real(R8P),    intent(out) :: irr(nu, nv)
   integer(I4P)              :: iu, iv, i0, j0, i1, j1
   real(R8P)                 :: inv_du, inv_dv, fu, fv, wu, wv

   irr = 0.0_R8P
   inv_du = real(nu, R8P) / width
   inv_dv = real(nv, R8P) / height
   do iv = 1_I4P, nv
      do iu = 1_I4P, nu
         if (abs(u_hit(iu, iv)) > 1.0e20_R8P .or. abs(v_hit(iu, iv)) > 1.0e20_R8P) cycle
         fu = (u_hit(iu, iv) + 0.5_R8P * width) * inv_du + 0.5_R8P
         fv = (v_hit(iu, iv) + 0.5_R8P * height) * inv_dv + 0.5_R8P
         i0 = int(floor(fu), I4P) ; i1 = i0 + 1_I4P ; wu = fu - real(i0, R8P)
         j0 = int(floor(fv), I4P) ; j1 = j0 + 1_I4P ; wv = fv - real(j0, R8P)
         if (i0 >= 1_I4P .and. i0 <= nu .and. j0 >= 1_I4P .and. j0 <= nv) &
            irr(i0, j0) = irr(i0, j0) + (1.0_R8P - wu) * (1.0_R8P - wv)
         if (i1 >= 1_I4P .and. i1 <= nu .and. j0 >= 1_I4P .and. j0 <= nv) &
            irr(i1, j0) = irr(i1, j0) + wu * (1.0_R8P - wv)
         if (i0 >= 1_I4P .and. i0 <= nu .and. j1 >= 1_I4P .and. j1 <= nv) &
            irr(i0, j1) = irr(i0, j1) + (1.0_R8P - wu) * wv
         if (i1 >= 1_I4P .and. i1 <= nu .and. j1 >= 1_I4P .and. j1 <= nv) &
            irr(i1, j1) = irr(i1, j1) + wu * wv
      enddo
   enddo
   endsubroutine splat_irradiance

   pure function cross3_r8(a, b) result(c)
   real(R8P), intent(in) :: a(3), b(3)
   real(R8P)             :: c(3)

   c(1) = a(2) * b(3) - a(3) * b(2)
   c(2) = a(3) * b(1) - a(1) * b(3)
   c(3) = a(1) * b(2) - a(2) * b(1)
   endfunction cross3_r8
endmodule foresight_optical_ray
