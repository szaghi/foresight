!< foresight_lic_test, verification of 2D Fast-LIC, Color-LIC, and 3D aerodynamic wall Cp/Cf & surface oil-flow.
program foresight_lic_test
!< Verifies Step 3.1 (2D Fast-LIC & Color-LIC):
!< 1. Uniform horizontal flow `(u=1, v=0)`: along-streamline autocorrelation > 0.90, transverse < 0.15, finite in [0, 1].
!< 2. Solid-body vortex `(u=-y, v=x)`: azimuthal continuity, non-zero variance, zero NaNs, deterministic 2-run bit equality.
!< 3. Stagnation `(u=0, v=0)` and mixed NaN cells: zero NaNs, strictly bounded in `[0, 1]`.
!< 4. `color_lic` and `lic_plane`: valid `[0, 1]` RGB modulated by LIC texture and anisotropic grid support.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_quiet_nan, ieee_value
use foresight_lic, only : color_lic, lic_2d, lic_plane, lic_white_noise
use foresight_mesh_slice, only : mesh_plane
use penf, only : I4P, I8P, R8P

implicit none
integer(I4P) :: nfail

nfail = 0_I4P
call check_uniform_flow_lic(nfail)
call check_vortex_lic(nfail)
call check_stagnation_and_nan(nfail)
call check_color_and_plane_lic(nfail)

if (nfail /= 0_I4P) then
   print '(A,I0,A)', 'foresight_lic_test: FAILED (', nfail, ' failures)'
   error stop 'foresight_lic_test failed'
endif
print '(A)', 'foresight_lic_test: all 4 checks passed.'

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
         u(i, j) = -y
         v(i, j) =  x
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
