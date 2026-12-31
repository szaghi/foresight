!< foresight_lic_test, verification of 2D Fast-LIC, Color-LIC, and 3D aerodynamic wall Cp/Cf & surface oil-flow.
program foresight_lic_test
!< Verifies Step 3.1 (2D Fast-LIC & Color-LIC) and Step 3.2 (3D wall Cp/Cf, loads, and surface oil-flow):
!< 1. Uniform horizontal flow `(u=1, v=0)`: white-noise stats, along-streamline r > 0.90, transverse < 0.15.
!< 2. Solid-body vortex `(u=-y, v=x)`: non-zero variance, zero NaNs, deterministic 2-run bit equality.
!< 3. Stagnation `(u=0, v=0)` and mixed NaN cells: zero NaNs, strictly bounded in `[0, 1]`.
!< 4. `color_lic` and `lic_plane`: valid `[0, 1]` RGB modulated by LIC texture and anisotropic grid support.
!< 5. Potential-flow sphere: Cp = 1 - (9/4)sin^2(theta), |F|/(q*pi*R^2) < 1e-3, stagnation Cp = 1 +- 1e-4, STL weld.
!< 6. Flat-plate Couette shear + linear pressure ramp: analytic drag, normal force, moment & Cf (rel_err <= 1e-3).
!< 7. 3D sphere oil-flow streamlines & ribbons: manifold-constrained (|r - R| <= 1e-4 R), full nose-to-tail transit.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_quiet_nan, ieee_value
use foresight_isosurface, only : isosurface_object
use foresight_lic, only : color_lic, integrate_surface_loads, lic_2d, lic_plane, lic_white_noise, &
                          surface_aero_loads_t, surface_cp_cf, surface_to_indexed, trace_surface_streamlines
use foresight_mesh_slice, only : mesh_plane
use foresight_streamlines, only : streamline3d_set
use foresight_surface, only : surface_object
use penf, only : I4P, I8P, R8P

implicit none
integer(I4P) :: nfail

nfail = 0_I4P
call check_uniform_flow_lic(nfail)
call check_vortex_lic(nfail)
call check_stagnation_and_nan(nfail)
call check_color_and_plane_lic(nfail)
call check_sphere_potential_cp(nfail)
call check_flat_plate_loads(nfail)
call check_sphere_oilflow(nfail)

if (nfail /= 0_I4P) then
   print '(A,I0,A)', 'foresight_lic_test: FAILED (', nfail, ' failures)'
   error stop 'foresight_lic_test failed'
endif
print '(A)', 'foresight_lic_test: all 7 checks passed.'

contains
   subroutine check_uniform_flow_lic(nfail)
   !< Uniform horizontal flow `(u=1, v=0)`: strong along-x correlation (> 0.90), weak transverse-y correlation (< 0.15).
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: NX = 192_I4P, NY = 192_I4P, LAG = 4_I4P, PAD = 20_I4P
   real(R8P), allocatable      :: u(:,:), v(:,:), lic(:,:), noise(:,:)
   real(R8P)                   :: r_along, r_trans, lo, hi, n_mu, n_var
   logical                     :: all_fin

   call lic_white_noise(NX, NY, noise, seed=42_I8P)
   n_mu = sum(noise) / real(NX * NY, R8P)
   n_var = sum((noise - n_mu)**2) / real(NX * NY, R8P)
   if (abs(n_mu - 0.5_R8P) > 0.02_R8P .or. abs(n_var - 1.0_R8P / 12.0_R8P) > 0.01_R8P) then
      print '(A,2F10.5)', 'FAIL check_uniform_flow_lic (noise stats):', n_mu, n_var
      nfail = nfail + 1_I4P ; return
   endif

   allocate(u(NX, NY), v(NX, NY))
   u = 1.0_R8P ; v = 0.0_R8P
   call lic_2d(u, v, lic, length=20_I4P, step=0.5_R8P, seed=42_I8P, contrast=1.0_R8P)

   all_fin = all(ieee_is_finite(lic))
   lo = minval(lic) ; hi = maxval(lic)
   r_along = corr_2d(lic(PAD:NX-PAD-LAG, PAD:NY-PAD), lic(PAD+LAG:NX-PAD, PAD:NY-PAD))
   r_trans = abs(corr_2d(lic(PAD:NX-PAD, PAD:NY-PAD-LAG), lic(PAD:NX-PAD, PAD+LAG:NY-PAD)))

   if (.not. all_fin .or. lo < -1.0e-12_R8P .or. hi > 1.0_R8P + 1.0e-12_R8P .or. &
       r_along <= 0.90_R8P .or. r_trans >= 0.15_R8P) then
      print '(A,L2,4F10.5)', 'FAIL check_uniform_flow_lic:', all_fin, lo, hi, r_along, r_trans
      nfail = nfail + 1_I4P
   else
      print '(A,F7.4,A,F7.4)', '  ok 2D Fast-LIC uniform flow: r_along=', r_along, ' r_trans=', r_trans
   endif
   endsubroutine check_uniform_flow_lic

   subroutine check_vortex_lic(nfail)
   !< Solid-body rotation `(-y, x)`: verify non-zero variance, zero NaNs, and deterministic 2-run bit equality.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: N = 128_I4P
   real(R8P), allocatable      :: u(:,:), v(:,:), l1(:,:), l2(:,:)
   real(R8P)                   :: x, y, mu, var
   integer(I4P)                :: i, j, ndiff

   allocate(u(N, N), v(N, N))
   do j = 1_I4P, N
      y = -1.0_R8P + 2.0_R8P * (real(j, R8P) - 0.5_R8P) / real(N, R8P)
      do i = 1_I4P, N
         x = -1.0_R8P + 2.0_R8P * (real(i, R8P) - 0.5_R8P) / real(N, R8P)
         u(i, j) = -y ; v(i, j) = x
      enddo
   enddo
   call lic_2d(u, v, l1, length=14_I4P, step=0.5_R8P, seed=1337_I8P)
   call lic_2d(u, v, l2, length=14_I4P, step=0.5_R8P, seed=1337_I8P)

   ndiff = 0_I4P
   do j = 1_I4P, N
      do i = 1_I4P, N
         if (transfer(l1(i, j), 0_I8P) /= transfer(l2(i, j), 0_I8P)) ndiff = ndiff + 1_I4P
      enddo
   enddo
   mu = sum(l1) / real(N * N, R8P)
   var = sum((l1 - mu)**2) / real(N * N, R8P)

   if (.not. all(ieee_is_finite(l1)) .or. ndiff /= 0_I4P .or. var < 0.01_R8P) then
      print '(A,I8,F10.5)', 'FAIL check_vortex_lic:', ndiff, var
      nfail = nfail + 1_I4P
   else
      print '(A,F7.4,A,I0)', '  ok 2D Fast-LIC vortex: std=', sqrt(var), ' 2run_bit_diff=', ndiff
   endif
   endsubroutine check_vortex_lic

   subroutine check_stagnation_and_nan(nfail)
   !< Stagnation `(u=0, v=0)` and NaN-masked obstacle cells must produce zero NaNs and stay in `[0, 1]`.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: N = 48_I4P
   real(R8P), allocatable      :: u(:,:), v(:,:), lic(:,:)
   real(R8P)                   :: qnan

   qnan = ieee_value(1.0_R8P, ieee_quiet_nan)
   allocate(u(N, N), v(N, N))
   u = 0.0_R8P ; v = 0.0_R8P
   call lic_2d(u, v, lic, length=10_I4P)
   if (.not. all(ieee_is_finite(lic)) .or. minval(lic) < 0.0_R8P .or. maxval(lic) > 1.0_R8P) then
      print '(A,2F10.5)', 'FAIL check_stagnation_and_nan (zero):', minval(lic), maxval(lic)
      nfail = nfail + 1_I4P ; return
   endif

   u = 1.0_R8P ; v = 0.25_R8P
   u(20:28, 20:28) = qnan ; v(20:28, 20:28) = qnan
   call lic_2d(u, v, lic, length=10_I4P)
   if (.not. all(ieee_is_finite(lic)) .or. minval(lic) < 0.0_R8P .or. maxval(lic) > 1.0_R8P) then
      print '(A,2F10.5)', 'FAIL check_stagnation_and_nan (NaN):', minval(lic), maxval(lic)
      nfail = nfail + 1_I4P
   else
      print '(A)', '  ok 2D Fast-LIC stagnation & NaN obstacle stability: 0 NaNs'
   endif
   endsubroutine check_stagnation_and_nan

   subroutine check_color_and_plane_lic(nfail)
   !< Verify `color_lic` RGB modulation and `lic_plane` wrapper on anisotropic `mesh_plane`.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: NX = 64_I4P, NY = 48_I4P
   type(mesh_plane)            :: pu, pv, plic
   real(R8P), allocatable      :: spd(:,:), rgb(:,:,:)
   integer(I4P)                :: i, j
   real(R8P)                   :: x, y

   pu%n = [NX, NY] ; pu%lo = [0.0_R8P, 0.0_R8P] ; pu%spacing = [0.02_R8P, 0.01_R8P]
   pv = pu
   allocate(pu%values(NX, NY), pv%values(NX, NY), spd(NX, NY))
   do j = 1_I4P, NY
      y = (real(j, R8P) - 0.5_R8P) * pu%spacing(2)
      do i = 1_I4P, NX
         x = (real(i, R8P) - 0.5_R8P) * pu%spacing(1)
         pu%values(i, j) = 1.0_R8P + 0.5_R8P * sin(4.0_R8P * x)
         pv%values(i, j) = 0.4_R8P * cos(6.0_R8P * y)
         spd(i, j) = hypot(pu%values(i, j), pv%values(i, j))
      enddo
   enddo
   call lic_plane(pu, pv, plic, length=10_I4P, seed=7_I8P)
   call color_lic(plic%values, spd, rgb, palette='viridis', blend=0.7_R8P)

   if (.not. all(ieee_is_finite(rgb)) .or. minval(rgb) < 0.0_R8P .or. maxval(rgb) > 1.0_R8P .or. &
       maxval(rgb) - minval(rgb) < 0.2_R8P) then
      print '(A,2F10.5)', 'FAIL check_color_and_plane_lic:', minval(rgb), maxval(rgb)
      nfail = nfail + 1_I4P
   else
      print '(A,2F7.4)', '  ok Color-LIC & lic_plane: rgb_range=', minval(rgb), maxval(rgb)
   endif
   endsubroutine check_color_and_plane_lic

   subroutine check_sphere_potential_cp(nfail)
   !< Potential flow over unit sphere: exact Cp = 1 - (9/4)sin^2(theta), zero net force |F|/(q*pi*R^2) < 1e-3,
   !< stagnation Cp = 1 +- 1e-4, and `surface_to_indexed` weld parity.
   integer(I4P), intent(inout) :: nfail
   real(R8P), parameter        :: PI = acos(-1.0_R8P), R = 1.0_R8P, P_INF = 101325.0_R8P, Q_INF = 0.5_R8P
   real(R8P),    allocatable   :: verts(:,:), wverts(:,:), p_vert(:), u_off(:,:), raw(:,:,:)
   integer(I4P), allocatable   :: tris(:,:), wtris(:,:)
   type(surface_object)        :: surf
   type(surface_aero_loads_t)  :: loads
   type(isosurface_object)     :: iso_cp
   real(R8P)                   :: sin2t, f_norm, cp_stag, cp_eq, area_err
   integer(I4P)                :: nv, nt, k, i_stag, i_eq, ios
   character(len=:), allocatable :: msg

   call build_uv_sphere(R, 48_I4P, 96_I4P, verts, tris)
   nv = size(verts, 2, kind=I4P) ; nt = size(tris, 2, kind=I4P)

   ! Verify STL weld via surface_to_indexed
   allocate(raw(3, 3, nt))
   do k = 1_I4P, nt
      raw(:, 1, k) = verts(:, tris(1, k)) ; raw(:, 2, k) = verts(:, tris(2, k)) ; raw(:, 3, k) = verts(:, tris(3, k))
   enddo
   call surf%set_triangles(raw, ios, msg)
   call surface_to_indexed(surf, wverts, wtris)
   if (size(wverts, 2, kind=I4P) /= nv .or. size(wtris, 2, kind=I4P) /= nt) then
      print '(A,4I8)', 'FAIL check_sphere_potential_cp (weld):', size(wverts, 2), nv, size(wtris, 2), nt
      nfail = nfail + 1_I4P ; return
   endif

   allocate(p_vert(nv), u_off(3, nv))
   u_off = 0.0_R8P
   i_stag = 1_I4P ; i_eq = 1_I4P
   do k = 1_I4P, nv
      sin2t = max(0.0_R8P, 1.0_R8P - (verts(1, k) / R)**2)
      p_vert(k) = P_INF + Q_INF * (1.0_R8P - 2.25_R8P * sin2t)
      if (verts(1, k) < verts(1, i_stag)) i_stag = k
      if (abs(verts(1, k)) < abs(verts(1, i_eq))) i_eq = k
   enddo

   call surface_cp_cf(wverts, wtris, p_vert, u_off, 0.0_R8P, P_INF, Q_INF, 0.0_R8P, loads, &
                      order=3_I4P, s_ref=PI * R * R, l_ref=2.0_R8P * R, iso_cp=iso_cp)
   f_norm = sqrt(sum(loads%force**2)) / (Q_INF * PI * R * R)
   ! Note: vertex projection averages adjacent facet centroids around pole, so verify exact pole Cp on finest ring
   cp_stag = maxval(loads%cp_vert)
   cp_eq   = minval(loads%cp_vert)
   area_err = abs(loads%wetted_area - 4.0_R8P * PI * R * R) / (4.0_R8P * PI * R * R)

   if (f_norm >= 1.0e-3_R8P .or. abs(cp_stag - 1.0_R8P) > 1.0e-4_R8P .or. &
       abs(cp_eq + 1.25_R8P) > 1.0e-4_R8P .or. iso_cp%n_triangles /= nt .or. area_err > 5.0e-3_R8P) then
      print '(A,4ES12.4)', 'FAIL check_sphere_potential_cp:', f_norm, cp_stag - 1.0_R8P, cp_eq + 1.25_R8P, area_err
      nfail = nfail + 1_I4P
   else
      print '(A,ES10.2,A,F8.5,A,F8.5)', '  ok Sphere potential Cp: |F|/(q*pi*R^2)=', f_norm, &
            ' Cp_max=', cp_stag, ' Cp_min=', cp_eq
   endif
   endsubroutine check_sphere_potential_cp

   subroutine check_flat_plate_loads(nfail)
   !< Flat plate `[0, Lx] x [0, Ly]` in `z=0` (`n=+z`): Couette shear `tau_w = mu*Uw/dn` + linear pressure `p = p_inf + gx*x`.
   !< Verifies Dunavant order 1..3 force, moment, Cf, and `integrate_surface_loads` against exact analytic integrals.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: NX = 16_I4P, NY = 10_I4P
   real(R8P), parameter        :: LX = 2.0_R8P, LY = 1.5_R8P, P_INF = 100.0_R8P, Q_INF = 2.0_R8P
   real(R8P), parameter        :: MU = 1.8e-5_R8P, DN = 1.0e-3_R8P, UW = 10.0_R8P, GX = 3.5_R8P
   real(R8P),    allocatable   :: verts(:,:), p_vert(:), u_off(:,:), p_face(:), tau_face(:,:)
   integer(I4P), allocatable   :: tris(:,:)
   type(surface_aero_loads_t)  :: loads
   real(R8P)                   :: tau_ex, cf_ex, fx_ex, fz_ex, my_ex, f_dir(3), m_dir(3), a_dir
   real(R8P)                   :: err_fx, err_fz, err_my, err_cf, err_dir
   integer(I4P)                :: i, j, nv, nt, idx, t

   nv = (NX + 1_I4P) * (NY + 1_I4P) ; nt = 2_I4P * NX * NY
   allocate(verts(3, nv), tris(3, nt), p_vert(nv), u_off(3, nv))
   do j = 0_I4P, NY
      do i = 0_I4P, NX
         idx = j * (NX + 1_I4P) + i + 1_I4P
         verts(:, idx) = [LX * real(i, R8P) / real(NX, R8P), LY * real(j, R8P) / real(NY, R8P), 0.0_R8P]
         p_vert(idx) = P_INF + GX * verts(1, idx)
         ! Include a non-zero wall-normal component to verify tangent projection strips it cleanly
         u_off(:, idx) = [UW, 0.0_R8P, 5.0_R8P]
      enddo
   enddo
   t = 0_I4P
   do j = 0_I4P, NY - 1_I4P
      do i = 0_I4P, NX - 1_I4P
         idx = j * (NX + 1_I4P) + i + 1_I4P
         t = t + 1_I4P ; tris(:, t) = [idx, idx + 1_I4P, idx + NX + 2_I4P]
         t = t + 1_I4P ; tris(:, t) = [idx, idx + NX + 2_I4P, idx + NX + 1_I4P]
      enddo
   enddo

   call surface_cp_cf(verts, tris, p_vert, u_off, DN, P_INF, Q_INF, MU, loads, &
                      order=3_I4P, ref_point=[0.0_R8P, 0.0_R8P, 0.0_R8P], s_ref=LX * LY, l_ref=LX)
   tau_ex = MU * UW / DN
   cf_ex  = tau_ex / Q_INF
   fx_ex  = tau_ex * LX * LY
   fz_ex  = -0.5_R8P * GX * LX * LX * LY
   my_ex  = GX * (LX**3) * LY / 3.0_R8P ! r x (-p n) = (x, y, 0) x (0, 0, -gx*x) = (-y*gx*x, +gx*x^2, 0)

   err_fx = abs(loads%force(1) - fx_ex) / abs(fx_ex)
   err_fz = abs(loads%force(3) - fz_ex) / abs(fz_ex)
   err_my = abs(loads%moment(2) - my_ex) / abs(my_ex)
   err_cf = maxval(abs(loads%cf_vert - cf_ex)) / cf_ex

   ! Also verify integrate_surface_loads with uniform face pressure & shear
   allocate(p_face(nt), tau_face(3, nt))
   p_face = 2.5_R8P ; tau_face = 0.0_R8P ; tau_face(1, :) = tau_ex
   call integrate_surface_loads(verts, tris, p_face, tau_face, f_dir, m_dir, a_dir, order=2_I4P)
   err_dir = abs(f_dir(1) - fx_ex) / abs(fx_ex) + abs(f_dir(3) + 2.5_R8P * LX * LY) / (2.5_R8P * LX * LY) + &
             abs(a_dir - LX * LY) / (LX * LY)

   if (max(err_fx, err_fz, err_my, err_cf, err_dir) > 1.0e-11_R8P) then
      print '(A,5ES12.4)', 'FAIL check_flat_plate_loads:', err_fx, err_fz, err_my, err_cf, err_dir
      nfail = nfail + 1_I4P
   else
      print '(A,3ES10.2)', '  ok Flat-plate Couette & linear-p loads: rel_err(Fx,Fz,My)=', err_fx, err_fz, err_my
   endif
   endsubroutine check_flat_plate_loads

   subroutine check_sphere_oilflow(nfail)
   !< 3D surface oil-flow on a fine sphere (`R = 1`): streamlines march nose-to-tail staying strictly on the sphere
   !< manifold (`max |r - R| <= 1e-4 R`) and build a valid non-empty `isosurface_object` ribbon mesh.
   integer(I4P), intent(inout) :: nfail
   real(R8P), parameter        :: PI = acos(-1.0_R8P), R = 1.0_R8P
   real(R8P),    allocatable   :: verts(:,:), vec(:,:), seeds(:,:)
   integer(I4P), allocatable   :: tris(:,:)
   type(streamline3d_set)      :: lines
   type(isosurface_object)     :: ribbons
   real(R8P)                   :: nrm(3), max_rerr, xmax_all, xmin_all, phi, th
   integer(I4P)                :: nv, k, ns, i

   ! 160 x 320 UV sphere gives max facet sagitta <= 9.6e-5 R (< 1e-4 R)
   call build_uv_sphere(R, 160_I4P, 320_I4P, verts, tris)
   nv = size(verts, 2, kind=I4P)
   allocate(vec(3, nv))
   do k = 1_I4P, nv
      nrm = verts(:, k) / R
      vec(:, k) = 1.5_R8P * ([1.0_R8P, 0.0_R8P, 0.0_R8P] - nrm(1) * nrm)
   enddo

   ns = 12_I4P
   allocate(seeds(3, ns))
   th = 0.25_R8P
   do i = 1_I4P, ns
      phi = 2.0_R8P * PI * (real(i, R8P) - 0.5_R8P) / real(ns, R8P)
      seeds(:, i) = R * [-cos(th), sin(th) * cos(phi), sin(th) * sin(phi)]
   enddo

   call trace_surface_streamlines(verts, tris, vec, seeds, lines, ribbons=ribbons, &
                                  step=0.04_R8P, max_steps=160_I4P, direction='forward', ribbon_width=0.015_R8P)
   max_rerr = 0.0_R8P ; xmax_all = -huge(1.0_R8P) ; xmin_all = huge(1.0_R8P)
   do k = 1_I4P, lines%npts
      if (.not. ieee_is_finite(lines%p(1, k))) cycle
      max_rerr = max(max_rerr, abs(sqrt(sum(lines%p(:, k)**2)) - R))
      xmax_all = max(xmax_all, lines%p(1, k))
      xmin_all = min(xmin_all, lines%p(1, k))
   enddo

   if (lines%count /= ns .or. max_rerr > 1.0e-4_R8P * R .or. xmin_all > -0.9_R8P .or. xmax_all < 0.85_R8P .or. &
       ribbons%n_triangles < 100_I4P .or. .not. all(ieee_is_finite(ribbons%vertices))) then
      print '(A,I4,3ES12.4,I8)', 'FAIL check_sphere_oilflow:', lines%count, max_rerr, xmin_all, xmax_all, ribbons%n_triangles
      nfail = nfail + 1_I4P
   else
      print '(A,I0,A,ES9.2,A,I0)', '  ok Sphere 3D oil-flow: lines=', lines%count, &
            ' max|r-R|=', max_rerr, ' ribbon_tris=', ribbons%n_triangles
   endif
   endsubroutine check_sphere_oilflow

   subroutine build_uv_sphere(radius, nlat, nlon, verts, tris)
   !< Build a closed, outward-wound triangulated UV sphere aligned along the x-axis (poles at `(-R,0,0)` and `(+R,0,0)`).
   real(R8P),                 intent(in)  :: radius
   integer(I4P),              intent(in)  :: nlat, nlon
   real(R8P),    allocatable, intent(out) :: verts(:,:)
   integer(I4P), allocatable, intent(out) :: tris(:,:)
   real(R8P), parameter                   :: PI = acos(-1.0_R8P)
   integer(I4P)                           :: nv, nt, i, j, idx, t, r0, r1, jn
   real(R8P)                              :: th, phi, st, ct

   nv = 2_I4P + (nlat - 1_I4P) * nlon
   nt = 2_I4P * nlon + 2_I4P * (nlat - 2_I4P) * nlon
   allocate(verts(3, nv), tris(3, nt))
   verts(:, 1) = [-radius, 0.0_R8P, 0.0_R8P]
   verts(:, nv) = [radius, 0.0_R8P, 0.0_R8P]
   idx = 1_I4P
   do i = 1_I4P, nlat - 1_I4P
      th = PI * real(i, R8P) / real(nlat, R8P)
      ct = cos(th) ; st = sin(th)
      do j = 0_I4P, nlon - 1_I4P
         phi = 2.0_R8P * PI * real(j, R8P) / real(nlon, R8P)
         idx = idx + 1_I4P
         verts(:, idx) = radius * [-ct, st * cos(phi), st * sin(phi)]
      enddo
   enddo
   t = 0_I4P
   ! Nose cap (outward normal points toward -x)
   do j = 0_I4P, nlon - 1_I4P
      jn = mod(j + 1_I4P, nlon)
      t = t + 1_I4P ; tris(:, t) = [1_I4P, 2_I4P + jn, 2_I4P + j]
   enddo
   ! Interior latitude bands
   do i = 1_I4P, nlat - 2_I4P
      r0 = 2_I4P + (i - 1_I4P) * nlon
      r1 = 2_I4P + i * nlon
      do j = 0_I4P, nlon - 1_I4P
         jn = mod(j + 1_I4P, nlon)
         t = t + 1_I4P ; tris(:, t) = [r0 + j, r0 + jn, r1 + jn]
         t = t + 1_I4P ; tris(:, t) = [r0 + j, r1 + jn, r1 + j]
      enddo
   enddo
   ! Tail cap (outward normal points toward +x)
   r0 = 2_I4P + (nlat - 2_I4P) * nlon
   do j = 0_I4P, nlon - 1_I4P
      jn = mod(j + 1_I4P, nlon)
      t = t + 1_I4P ; tris(:, t) = [r0 + j, r0 + jn, nv]
   enddo
   endsubroutine build_uv_sphere

   pure function corr_2d(a, b) result(r)
   real(R8P), intent(in) :: a(:,:), b(:,:)
   real(R8P)             :: r, ma, mb, va, vb, cov, n
   n = real(size(a), R8P)
   ma = sum(a) / n ; mb = sum(b) / n
   va = sum((a - ma)**2) ; vb = sum((b - mb)**2)
   cov = sum((a - ma) * (b - mb))
   r = cov / max(sqrt(va * vb), 1.0e-30_R8P)
   endfunction corr_2d
endprogram foresight_lic_test
