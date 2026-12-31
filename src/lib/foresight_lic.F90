!< foresight_lic, deterministic 2D Fast-LIC / Color-LIC and 3D aerodynamic wall Cp/Cf & surface oil-flow.
module foresight_lic
!< foresight_lic, deterministic 2D Fast-LIC / Color-LIC and 3D aerodynamic wall Cp/Cf & surface oil-flow.
!<
!< Part 1 (2D Line Integral Convolution):
!< - Overflow-free deterministic per-pixel white-noise texture (`lic_white_noise`) — bit-identical across compilers & threads.
!< - OpenMP-parallel 2D Fast-LIC (`lic_2d`, `lic_plane`) using normalized arc-length RK2 midpoint integration with a
!<   symmetric Hann convolution kernel and deterministic variance contrast stretch (`0` bit diffs across 1..N threads).
!< - Magnitude/scalar-colored Color-LIC (`color_lic`) modulating any named `foresight_palette` colormap by LIC filaments.
!<
!< Part 2 (3D Wall Cp/Cf, Aerodynamic Loads & Surface Oil-Flow):
!< - Indexed mesh extraction from STL `surface_object` (`surface_to_indexed`).
!< - Dunavant order 1..3 triangle quadrature (`integrate_surface_loads`, `surface_cp_cf`) matching FOSSIL's outward-normal
!<   sign convention `F = int(-p n + tau_w) dA`, `M = int((x - x_ref) x dF)` with Neumaier compensated summation and
!<   area-weighted Neumaier vertex projection.
!< - Tangent-projected manifold-constrained 3D surface oil-flow streamlines and ribbons (`trace_surface_streamlines`).
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
use foresight_isosurface, only : isosurface_object
use foresight_mesh_slice, only : mesh_plane
use foresight_palette, only : palette_object, palette_words
use foresight_streamlines, only : streamline3d_set
use foresight_surface, only : surface_object
use penf, only : I4P, I8P, R8P

implicit none
private
public :: color_lic
public :: integrate_surface_loads
public :: lic_2d
public :: lic_plane
public :: lic_white_noise
public :: surface_aero_loads_t
public :: surface_cp_cf
public :: surface_to_indexed
public :: trace_surface_streamlines

real(R8P), parameter :: PI_R8 = acos(-1.0_R8P)

! Dunavant (1985) triangle quadrature constants (orders 1..3, degrees 1, 2, 4; exact match to FOSSIL)
real(R8P), parameter :: Q1_C  = 1.0_R8P / 3.0_R8P
real(R8P), parameter :: Q2_A  = 2.0_R8P / 3.0_R8P
real(R8P), parameter :: Q2_B  = 1.0_R8P / 6.0_R8P
real(R8P), parameter :: Q3_A1 = 0.44594849091596488632_R8P
real(R8P), parameter :: Q3_B1 = 0.10810301816807022736_R8P
real(R8P), parameter :: Q3_W1 = 0.22338158967801146570_R8P
real(R8P), parameter :: Q3_A2 = 0.091576213509770743460_R8P
real(R8P), parameter :: Q3_B2 = 0.81684757298045851308_R8P
real(R8P), parameter :: Q3_W2 = 0.10995174365532186764_R8P

type :: surface_aero_loads_t
   !< Integrated 3D aerodynamic wall loads, coefficients, and Neumaier area-weighted vertex Cp/Cf fields.
   real(R8P)              :: force(3)     = 0.0_R8P !< Total force `force_p + force_v`.
   real(R8P)              :: force_p(3)   = 0.0_R8P !< Pressure force `int(-(p - p_inf) n dA)`.
   real(R8P)              :: force_v(3)   = 0.0_R8P !< Viscous force `int(tau_w dA)`.
   real(R8P)              :: moment(3)    = 0.0_R8P !< Total moment about `ref_point`.
   real(R8P)              :: moment_p(3)  = 0.0_R8P !< Pressure moment about `ref_point`.
   real(R8P)              :: moment_v(3)  = 0.0_R8P !< Viscous moment about `ref_point`.
   real(R8P)              :: cf_force(3)  = 0.0_R8P !< Force coefficients `(Cx, Cy, Cz) = F / (q_inf * S_ref)`.
   real(R8P)              :: cf_moment(3) = 0.0_R8P !< Moment coefficients `(Cmx, Cmy, Cmz) = M / (q_inf * S_ref * L_ref)`.
   real(R8P)              :: wetted_area  = 0.0_R8P !< Wetted surface area `int dA`.
   real(R8P), allocatable :: cp_vert(:)             !< Neumaier area-weighted vertex `Cp` `(nv)`.
   real(R8P), allocatable :: cf_vert(:)             !< Neumaier area-weighted vertex `Cf` `(nv)`.
   real(R8P), allocatable :: tau_vert(:,:)          !< Neumaier area-weighted vertex wall shear `tau_w` `(3, nv)`.
endtype surface_aero_loads_t

contains
   pure subroutine lic_white_noise(nx, ny, noise, seed)
   !< Generate a deterministic `[0, 1]` white-noise texture `(nx, ny)` via overflow-free 64-bit xorshift/Mersenne hashing.
   !< Strictly avoids signed integer overflow so `-O2`/`-O3` compilers produce bit-identical textures across threads & vendors.
   integer(I4P),           intent(in)           :: nx, ny     !< Image dimensions.
   real(R8P), allocatable, intent(out)          :: noise(:,:) !< White noise in `[0, 1]` `(nx, ny)`.
   integer(I8P),           intent(in), optional :: seed       !< Deterministic PRNG seed.
   integer(I8P), parameter :: M31    = 2147483647_I8P
   integer(I8P), parameter :: MASK53 = 9007199254740991_I8P
   real(R8P),    parameter :: INV53  = 1.0_R8P / 9007199254740992.0_R8P
   integer(I8P)            :: sd, s0, idx, h1, h2, z, u
   integer(I4P)            :: i, j, r

   sd = 20261231_I8P
   if (present(seed)) sd = seed
   allocate(noise(max(nx, 0_I4P), max(ny, 0_I4P)))
   if (nx < 1_I4P .or. ny < 1_I4P) return

   s0 = mod(iand(sd, M31), M31 - 1_I8P) + 1_I8P
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         idx = mod(int(j - 1_I4P, I8P) * int(nx, I8P) + int(i, I8P), M31)
         h1 = mod(s0 * 48271_I8P + idx * 1000003_I8P, M31)
         h2 = mod(s0 * 16807_I8P + int(i, I8P) * 65537_I8P + int(j, I8P) * 131071_I8P, M31)
         z = ior(shiftl(h1, 31), h2)
         if (z == 0_I8P) z = 88172645463325252_I8P
         do r = 1_I4P, 3_I4P
            z = ieor(z, shiftl(z, 13))
            z = ieor(z, shiftr(z, 7))
            z = ieor(z, shiftl(z, 17))
            z = ieor(z, mod(iand(z, M31) * 48271_I8P, M31))
         enddo
         u = iand(shiftr(z, 11), MASK53)
         noise(i, j) = real(u, R8P) * INV53
      enddo
   enddo
   endsubroutine lic_white_noise

   subroutine lic_2d(u, v, lic, length, step, seed, contrast, dx, dy)
   !< Compute deterministic OpenMP-parallel 2D Line Integral Convolution on vector field `(u, v)` into `lic` (`0..1`).
   !< Uses normalized pixel-space RK2 midpoint advection with a symmetric Hann kernel (`0` bit diffs across 1..N threads).
   real(R8P),              intent(in)           :: u(:,:), v(:,:) !< 2D velocity components `(nx, ny)`.
   real(R8P), allocatable, intent(out)          :: lic(:,:)       !< Normalized LIC intensity `(nx, ny)` in `[0, 1]`.
   integer(I4P),           intent(in), optional :: length         !< Half-kernel length in pixels (default `12`).
   real(R8P),              intent(in), optional :: step           !< Pixel arc-length step (default `0.5`).
   integer(I8P),           intent(in), optional :: seed           !< White-noise PRNG seed (default `20261231`).
   real(R8P),              intent(in), optional :: contrast       !< Contrast stretch weight `>= 0` (default `1.0`).
   real(R8P),              intent(in), optional :: dx, dy         !< Physical cell spacings for aspect ratio (default `1`).
   real(R8P), allocatable                       :: noise(:,:), un(:,:), vn(:,:), wk(:)
   real(R8P)                                    :: ds, con, dxf, dyf, inv_dx, inv_dy, vmax, ux, vy, spd, tol
   real(R8P)                                    :: x, y, xm, ym, u1, v1, u2, v2, s1, s2, wsum, vsum, nv
   real(R8P)                                    :: rnx, rny, mu, var, sig, inv_s
   integer(I4P)                                 :: nx, ny, len_px, nsteps, i, j, k, dir, nfin
   integer(I8P)                                 :: sd

   nx = min(size(u, 1, kind=I4P), size(v, 1, kind=I4P))
   ny = min(size(u, 2, kind=I4P), size(v, 2, kind=I4P))
   allocate(lic(max(nx, 0_I4P), max(ny, 0_I4P)))
   if (nx < 1_I4P .or. ny < 1_I4P) return

   len_px = 12_I4P ; if (present(length)) len_px = max(length, 1_I4P)
   ds = 0.5_R8P ; if (present(step)) ds = max(step, 0.1_R8P)
   sd = 20261231_I8P ; if (present(seed)) sd = seed
   con = 1.0_R8P ; if (present(contrast)) con = max(contrast, 0.0_R8P)
   dxf = 1.0_R8P ; if (present(dx)) dxf = max(abs(dx), 1.0e-30_R8P)
   dyf = 1.0_R8P ; if (present(dy)) dyf = max(abs(dy), 1.0e-30_R8P)
   inv_dx = 1.0_R8P / dxf ; inv_dy = 1.0_R8P / dyf

   call lic_white_noise(nx, ny, noise, seed=sd)
   allocate(un(nx, ny), vn(nx, ny))
   vmax = 0.0_R8P
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         if (ieee_is_finite(u(i, j)) .and. ieee_is_finite(v(i, j))) then
            ux = u(i, j) * inv_dx ; vy = v(i, j) * inv_dy
            vmax = max(vmax, hypot(ux, vy))
         endif
      enddo
   enddo
   tol = 1.0e-12_R8P * max(vmax, 1.0_R8P)

   !$omp parallel do default(none) shared(nx, ny, u, v, inv_dx, inv_dy, tol, un, vn) private(i, j, ux, vy, spd) schedule(static)
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         if (ieee_is_finite(u(i, j)) .and. ieee_is_finite(v(i, j))) then
            ux = u(i, j) * inv_dx ; vy = v(i, j) * inv_dy
            spd = hypot(ux, vy)
            if (spd > tol) then
               un(i, j) = ux / spd
               vn(i, j) = vy / spd
            else
               un(i, j) = 0.0_R8P ; vn(i, j) = 0.0_R8P
            endif
         else
            un(i, j) = 0.0_R8P ; vn(i, j) = 0.0_R8P
         endif
      enddo
   enddo
   !$omp end parallel do

   nsteps = max(1_I4P, nint(real(len_px, R8P) / ds, I4P))
   allocate(wk(nsteps))
   do k = 1_I4P, nsteps
      wk(k) = 0.5_R8P * (1.0_R8P + cos(PI_R8 * real(k, R8P) / real(nsteps + 1_I4P, R8P)))
   enddo
   rnx = real(nx, R8P) ; rny = real(ny, R8P)

   !$omp parallel do default(none) &
   !$omp shared(nx, ny, rnx, rny, nsteps, ds, un, vn, noise, wk, lic) &
   !$omp private(i, j, k, dir, x, y, xm, ym, u1, v1, u2, v2, s1, s2, wsum, vsum, nv) schedule(dynamic, 4)
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         wsum = 1.0_R8P
         vsum = noise(i, j)
         if (abs(un(i, j)) + abs(vn(i, j)) > 1.0e-12_R8P) then
            do dir = -1_I4P, 1_I4P, 2_I4P
               x = real(i, R8P) - 0.5_R8P
               y = real(j, R8P) - 0.5_R8P
               do k = 1_I4P, nsteps
                  call bilinear_vec(un, vn, nx, ny, x, y, u1, v1)
                  s1 = hypot(u1, v1)
                  if (s1 <= 1.0e-10_R8P) exit
                  u1 = u1 / s1 ; v1 = v1 / s1
                  xm = x + real(dir, R8P) * 0.5_R8P * ds * u1
                  ym = y + real(dir, R8P) * 0.5_R8P * ds * v1
                  if (xm < 0.0_R8P .or. xm > rnx .or. ym < 0.0_R8P .or. ym > rny) exit
                  call bilinear_vec(un, vn, nx, ny, xm, ym, u2, v2)
                  s2 = hypot(u2, v2)
                  if (s2 <= 1.0e-10_R8P) exit
                  u2 = u2 / s2 ; v2 = v2 / s2
                  x = x + real(dir, R8P) * ds * u2
                  y = y + real(dir, R8P) * ds * v2
                  if (x < 0.0_R8P .or. x > rnx .or. y < 0.0_R8P .or. y > rny) exit
                  nv = bilinear_scalar(noise, nx, ny, x, y)
                  vsum = vsum + wk(k) * nv
                  wsum = wsum + wk(k)
               enddo
            enddo
         endif
         lic(i, j) = vsum / wsum
      enddo
   enddo
   !$omp end parallel do

   ! Deterministic contrast normalization (sequential reduction guarantees 0 bit diffs across OpenMP threads)
   if (con > 0.0_R8P) then
      mu = 0.0_R8P ; nfin = 0_I4P
      do j = 1_I4P, ny
         do i = 1_I4P, nx
            if (ieee_is_finite(lic(i, j))) then
               mu = mu + lic(i, j)
               nfin = nfin + 1_I4P
            endif
         enddo
      enddo
      if (nfin > 1_I4P) then
         mu = mu / real(nfin, R8P)
         var = 0.0_R8P
         do j = 1_I4P, ny
            do i = 1_I4P, nx
               if (ieee_is_finite(lic(i, j))) var = var + (lic(i, j) - mu)**2
            enddo
         enddo
         sig = sqrt(var / real(nfin, R8P))
         if (sig > 1.0e-12_R8P) then
            inv_s = con / (2.5_R8P * sig)
            !$omp parallel do default(none) shared(nx, ny, lic, mu, inv_s) private(i, j) schedule(static)
            do j = 1_I4P, ny
               do i = 1_I4P, nx
                  lic(i, j) = min(1.0_R8P, max(0.0_R8P, 0.5_R8P + (lic(i, j) - mu) * inv_s))
               enddo
            enddo
            !$omp end parallel do
         endif
      endif
   endif
   endsubroutine lic_2d

   subroutine lic_plane(pu, pv, out_plane, length, step, seed, contrast)
   !< Compute 2D Fast-LIC directly on two co-located `mesh_plane` velocity components `(pu, pv)`.
   type(mesh_plane), intent(in)           :: pu, pv    !< In-plane velocity component slices.
   type(mesh_plane), intent(out)          :: out_plane !< Output LIC slice in `[0, 1]`.
   integer(I4P),     intent(in), optional :: length    !< Half-kernel length in pixels (default `12`).
   real(R8P),        intent(in), optional :: step      !< Pixel arc-length step (default `0.5`).
   integer(I8P),     intent(in), optional :: seed      !< White-noise PRNG seed.
   real(R8P),        intent(in), optional :: contrast  !< Contrast stretch weight.

   out_plane = pu
   call lic_2d(pu%values, pv%values, out_plane%values, length=length, step=step, seed=seed, contrast=contrast, &
               dx=pu%spacing(1), dy=pu%spacing(2))
   endsubroutine lic_plane

   subroutine color_lic(lic, scalar, rgb, palette, clim, blend)
   !< Combine grayscale LIC `lic(nx, ny)` (`0..1`) with colormap-mapped `scalar(nx, ny)` into RGB `rgb(3, nx, ny)` (`0..1`).
   real(R8P),              intent(in)           :: lic(:,:)    !< Normalized LIC intensity `(nx, ny)` in `[0, 1]`.
   real(R8P),              intent(in)           :: scalar(:,:) !< Coloring scalar field `(nx, ny)` (e.g., speed, vorticity).
   real(R8P), allocatable, intent(out)          :: rgb(:,:,:)  !< Output RGB image `(3, nx, ny)` in `[0, 1]`.
   character(len=*),       intent(in), optional :: palette     !< Named foresight palette (default `'inferno'`).
   real(R8P),              intent(in), optional :: clim(2)     !< Explicit scalar range `[vmin, vmax]` (default auto).
   real(R8P),              intent(in), optional :: blend       !< LIC luminance modulation strength `[0, 1]` (default `0.75`).
   type(palette_object)                         :: pal
   character(len=:), allocatable                :: pname, err
   real(R8P)                                    :: lut(3, 0:255), vlo, vhi, inv_span, bl, t, lum, sv
   integer(I4P)                                 :: nx, ny, i, j, idx

   nx = min(size(lic, 1, kind=I4P), size(scalar, 1, kind=I4P))
   ny = min(size(lic, 2, kind=I4P), size(scalar, 2, kind=I4P))
   allocate(rgb(3, max(nx, 0_I4P), max(ny, 0_I4P)))
   if (nx < 1_I4P .or. ny < 1_I4P) return

   pname = 'inferno'
   if (present(palette)) then
      if (len_trim(palette) > 0) pname = trim(palette)
   endif
   call palette_words(pname, pal, err)
   do i = 0_I4P, 255_I4P
      lut(:, i) = pal%rgb1(real(i, R8P) / 255.0_R8P)
   enddo

   if (present(clim)) then
      vlo = clim(1) ; vhi = clim(2)
   else
      vlo = huge(1.0_R8P) ; vhi = -huge(1.0_R8P)
      do j = 1_I4P, ny
         do i = 1_I4P, nx
            if (ieee_is_finite(scalar(i, j))) then
               vlo = min(vlo, scalar(i, j))
               vhi = max(vhi, scalar(i, j))
            endif
         enddo
      enddo
      if (vhi <= vlo) then ; vlo = 0.0_R8P ; vhi = 1.0_R8P ; endif
   endif
   inv_span = 1.0_R8P / max(vhi - vlo, 1.0e-30_R8P)
   bl = 0.75_R8P
   if (present(blend)) bl = min(1.0_R8P, max(0.0_R8P, blend))

   !$omp parallel do default(none) shared(nx, ny, lic, scalar, lut, vlo, inv_span, bl, rgb) &
   !$omp private(i, j, sv, t, idx, lum) schedule(static)
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         sv = scalar(i, j)
         if (.not. ieee_is_finite(sv)) sv = vlo
         t = min(1.0_R8P, max(0.0_R8P, (sv - vlo) * inv_span))
         idx = min(255_I4P, max(0_I4P, nint(255.0_R8P * t, I4P)))
         lum = (1.0_R8P - bl) + bl * (0.45_R8P + 1.10_R8P * min(1.0_R8P, max(0.0_R8P, lic(i, j))))
         rgb(1, i, j) = min(1.0_R8P, max(0.0_R8P, lut(1, idx) * lum))
         rgb(2, i, j) = min(1.0_R8P, max(0.0_R8P, lut(2, idx) * lum))
         rgb(3, i, j) = min(1.0_R8P, max(0.0_R8P, lut(3, idx) * lum))
      enddo
   enddo
   !$omp end parallel do
   endsubroutine color_lic

   pure subroutine bilinear_vec(un, vn, nx, ny, x, y, ux, vy)
   !< Bilinear interpolation of normalized 2D vector field `(un, vn)` at cell-centered coordinates `(x, y)` in `[0, nx] x [0, ny]`.
   integer(I4P), intent(in)  :: nx, ny
   real(R8P),    intent(in)  :: un(nx, ny), vn(nx, ny)
   real(R8P),    intent(in)  :: x, y
   real(R8P),    intent(out) :: ux, vy
   real(R8P)                 :: fx, fy, tx, ty, w00, w10, w01, w11
   integer(I4P)              :: i0, i1, j0, j1

   fx = min(max(x + 0.5_R8P, 1.0_R8P), real(nx, R8P))
   fy = min(max(y + 0.5_R8P, 1.0_R8P), real(ny, R8P))
   i0 = min(max(int(floor(fx), I4P), 1_I4P), nx) ; i1 = min(i0 + 1_I4P, nx)
   j0 = min(max(int(floor(fy), I4P), 1_I4P), ny) ; j1 = min(j0 + 1_I4P, ny)
   tx = fx - real(i0, R8P) ; ty = fy - real(j0, R8P)
   w00 = (1.0_R8P - tx) * (1.0_R8P - ty)
   w10 = tx * (1.0_R8P - ty)
   w01 = (1.0_R8P - tx) * ty
   w11 = tx * ty
   ux = w00 * un(i0, j0) + w10 * un(i1, j0) + w01 * un(i0, j1) + w11 * un(i1, j1)
   vy = w00 * vn(i0, j0) + w10 * vn(i1, j0) + w01 * vn(i0, j1) + w11 * vn(i1, j1)
   endsubroutine bilinear_vec

   pure function bilinear_scalar(a, nx, ny, x, y) result(val)
   !< Bilinear interpolation of scalar texture `a(nx, ny)` at `(x, y)` in `[0, nx] x [0, ny]`.
   integer(I4P), intent(in) :: nx, ny
   real(R8P),    intent(in) :: a(nx, ny)
   real(R8P),    intent(in) :: x, y
   real(R8P)                :: val, fx, fy, tx, ty
   integer(I4P)             :: i0, i1, j0, j1

   fx = min(max(x + 0.5_R8P, 1.0_R8P), real(nx, R8P))
   fy = min(max(y + 0.5_R8P, 1.0_R8P), real(ny, R8P))
   i0 = min(max(int(floor(fx), I4P), 1_I4P), nx) ; i1 = min(i0 + 1_I4P, nx)
   j0 = min(max(int(floor(fy), I4P), 1_I4P), ny) ; j1 = min(j0 + 1_I4P, ny)
   tx = fx - real(i0, R8P) ; ty = fy - real(j0, R8P)
   val = ((1.0_R8P - tx) * a(i0, j0) + tx * a(i1, j0)) * (1.0_R8P - ty) + &
         ((1.0_R8P - tx) * a(i0, j1) + tx * a(i1, j1)) * ty
   endfunction bilinear_scalar

   !--- Part 2: 3D Wall Cp/Cf, Aerodynamic Loads & Surface Oil-Flow ---------------------------------------------------

   pure subroutine neumaier_add(s, c, x)
   !< One Neumaier compensated summation step: `(s, c) += x`.
   real(R8P), intent(inout) :: s, c
   real(R8P), intent(in)    :: x
   real(R8P)                :: t
   t = s + x
   if (abs(s) >= abs(x)) then ; c = c + ((s - t) + x) ; else ; c = c + ((x - t) + s) ; endif
   s = t
   endsubroutine neumaier_add

   pure subroutine neumaier_add3(s, c, x)
   !< Componentwise 3-vector Neumaier compensated summation step.
   real(R8P), intent(inout) :: s(3), c(3)
   real(R8P), intent(in)    :: x(3)
   integer(I4P)             :: k
   do k = 1_I4P, 3_I4P ; call neumaier_add(s(k), c(k), x(k)) ; enddo
   endsubroutine neumaier_add3

   pure function cross3(a, b) result(c)
   !< 3D cross product `a x b`.
   real(R8P), intent(in) :: a(3), b(3)
   real(R8P)             :: c(3)

   c(1) = a(2) * b(3) - a(3) * b(2)
   c(2) = a(3) * b(1) - a(1) * b(3)
   c(3) = a(1) * b(2) - a(2) * b(1)
   endfunction cross3

   pure subroutine dunavant_rule(order, nq, b1, b2, b3, w)
   !< Return Dunavant order 1..3 barycentric nodes `(b1, b2, b3)` and normalized weights `w` (`sum(w) = 1`).
   integer(I4P), intent(in)  :: order
   integer(I4P), intent(out) :: nq
   real(R8P),    intent(out) :: b1(6), b2(6), b3(6), w(6)

   select case (max(1_I4P, min(3_I4P, order)))
   case (1_I4P)
      nq = 1_I4P
      b1(1) = Q1_C ; b2(1) = Q1_C ; b3(1) = Q1_C ; w(1) = 1.0_R8P
   case (2_I4P)
      nq = 3_I4P
      b1(1:3) = [Q2_A, Q2_B, Q2_B] ; b2(1:3) = [Q2_B, Q2_A, Q2_B] ; b3(1:3) = [Q2_B, Q2_B, Q2_A]
      w(1:3)  = Q1_C
   case default
      nq = 6_I4P
      b1(1:6) = [Q3_A1, Q3_A1, Q3_B1, Q3_A2, Q3_A2, Q3_B2]
      b2(1:6) = [Q3_A1, Q3_B1, Q3_A1, Q3_A2, Q3_B2, Q3_A2]
      b3(1:6) = [Q3_B1, Q3_A1, Q3_A1, Q3_B2, Q3_A2, Q3_A2]
      w(1:6)  = [Q3_W1, Q3_W1, Q3_W1, Q3_W2, Q3_W2, Q3_W2]
   endselect
   endsubroutine dunavant_rule

   subroutine surface_to_indexed(surf, vertices, triangles, tol)
   !< Weld duplicate triangle vertices of a `surface_object` into an indexed mesh `(vertices, triangles)`.
   type(surface_object),      intent(in)           :: surf
   real(R8P),    allocatable, intent(out)          :: vertices(:,:)
   integer(I4P), allocatable, intent(out)          :: triangles(:,:)
   real(R8P),                 intent(in), optional :: tol
   integer(I4P)                                    :: nt, nraw, i, j, t, nv, h, nbuck, cur
   integer(I4P), allocatable                       :: head(:), nxt(:)
   real(R8P),    allocatable                       :: vtmp(:,:)
   real(R8P)                                       :: eps, inv_e, diag, p(3)
   integer(I8P)                                    :: kx, ky, kz

   nt = surf%n_triangles
   if (nt <= 0_I4P .or. .not. allocated(surf%v)) then ; allocate(vertices(3, 0), triangles(3, 0)) ; return ; endif
   diag = sqrt(sum((surf%hi - surf%lo)**2))
   eps = max(1.0e-9_R8P * max(diag, 1.0_R8P), 1.0e-12_R8P) ; if (present(tol)) eps = max(tol, 1.0e-15_R8P)
   inv_e = 1.0_R8P / eps ; nraw = 3_I4P * nt ; nbuck = max(64_I4P, 2_I4P * nt + 1_I4P)
   allocate(head(nbuck), nxt(nraw), vtmp(3, nraw), triangles(3, nt))
   head = 0_I4P ; nxt = 0_I4P ; nv = 0_I4P
   do t = 1_I4P, nt
      do j = 1_I4P, 3_I4P
         p = surf%v(:, j, t)
         kx = nint((p(1) - surf%lo(1)) * inv_e, I8P) ; ky = nint((p(2) - surf%lo(2)) * inv_e, I8P)
         kz = nint((p(3) - surf%lo(3)) * inv_e, I8P)
         h = int(mod(abs(kx * 73856093_I8P + ky * 19349663_I8P + kz * 83492791_I8P), int(nbuck, I8P)), I4P) + 1_I4P
         cur = head(h) ; i = 0_I4P
         do while (cur > 0_I4P)
            if (sum((vtmp(:, cur) - p)**2) <= 4.0_R8P * eps * eps) then ; i = cur ; exit ; endif
            cur = nxt(cur)
         enddo
         if (i == 0_I4P) then
            nv = nv + 1_I4P ; vtmp(:, nv) = p ; nxt(nv) = head(h) ; head(h) = nv ; i = nv
         endif
         triangles(j, t) = i
      enddo
   enddo
   allocate(vertices(3, nv)) ; vertices = vtmp(:, 1:nv)
   endsubroutine surface_to_indexed

   subroutine integrate_surface_loads(vertices, triangles, p_face, tau_face, force, moment, wetted_area, order, ref_point)
   !< Integrate `p_face(nt)` and `tau_face(3, nt)` over triangulated wall (`F = int(-p n + tau) dA`, `M = int((x-xref) x dF)`).
   real(R8P),    intent(in)           :: vertices(:,:), p_face(:), tau_face(:,:)
   integer(I4P), intent(in)           :: triangles(:,:)
   real(R8P),    intent(out)          :: force(3), moment(3), wetted_area
   integer(I4P), intent(in), optional :: order
   real(R8P),    intent(in), optional :: ref_point(3)
   real(R8P)                          :: xref(3), b1(6), b2(6), b3(6), wq(6), fs(3), fc(3), ms(3), mc(3), as, ac
   real(R8P)                          :: v1(3), v2(3), v3(3), fn(3), nrm(3), area, lfn, xq(3), df(3), wda
   integer(I4P)                       :: nt, nv, ord, nq, t, q, i1, i2, i3

   nv = size(vertices, 2, kind=I4P) ; nt = size(triangles, 2, kind=I4P)
   ord = 3_I4P ; if (present(order)) ord = order
   xref = 0.0_R8P ; if (present(ref_point)) xref = ref_point
   call dunavant_rule(ord, nq, b1, b2, b3, wq)
   fs = 0.0_R8P ; fc = 0.0_R8P ; ms = 0.0_R8P ; mc = 0.0_R8P ; as = 0.0_R8P ; ac = 0.0_R8P
   do t = 1_I4P, nt
      i1 = triangles(1, t) ; i2 = triangles(2, t) ; i3 = triangles(3, t)
      if (min(i1, i2, i3) < 1_I4P .or. max(i1, i2, i3) > nv) cycle
      v1 = vertices(:, i1) ; v2 = vertices(:, i2) ; v3 = vertices(:, i3)
      fn = cross3(v2 - v1, v3 - v1) ; lfn = sqrt(sum(fn * fn))
      if (lfn <= 1.0e-30_R8P) cycle
      area = 0.5_R8P * lfn ; nrm = fn / lfn
      call neumaier_add(as, ac, area)
      do q = 1_I4P, nq
         wda = wq(q) * area ; xq = b1(q) * v1 + b2(q) * v2 + b3(q) * v3
         df = wda * (-p_face(t) * nrm + tau_face(:, t))
         call neumaier_add3(fs, fc, df)
         call neumaier_add3(ms, mc, cross3(xq - xref, df))
      enddo
   enddo
   force = fs + fc ; moment = ms + mc ; wetted_area = as + ac
   endsubroutine integrate_surface_loads

   subroutine surface_cp_cf(vertices, triangles, p_vert, u_off, delta_n, p_inf, q_inf, mu, loads, &
                            order, ref_point, s_ref, l_ref, iso_cp, iso_cf)
   !< Compute wall `Cp = (p - p_inf)/q_inf`, viscous traction `tau_w = mu * u_t / delta_n`, `Cf = |tau_w|/q_inf`,
   !< Dunavant order 1..3 integrated forces/moments, and Neumaier area-weighted vertex projections on a 3D wall mesh.
   real(R8P),                  intent(in)           :: vertices(:,:), p_vert(:), u_off(:,:)
   integer(I4P),               intent(in)           :: triangles(:,:)
   real(R8P),                  intent(in)           :: delta_n, p_inf, q_inf, mu
   type(surface_aero_loads_t), intent(out)          :: loads
   integer(I4P),               intent(in), optional :: order
   real(R8P),                  intent(in), optional :: ref_point(3), s_ref, l_ref
   type(isosurface_object),    intent(out), optional :: iso_cp, iso_cf
   real(R8P), allocatable                           :: cf_s(:), cf_c(:), wa_s(:), wa_c(:), ts(:,:), tc(:,:)
   real(R8P)                                        :: xref(3), b1(6), b2(6), b3(6), wq(6), inv_q, visc_fac, as, ac
   real(R8P)                                        :: fps(3), fpc(3), fvs(3), fvc(3), mps(3), mpc(3), mvs(3), mvc(3)
   real(R8P)                                        :: v1(3), v2(3), v3(3), fn(3), nrm(3), area, lfn, xq(3), pq, uq(3)
   real(R8P)                                        :: tauq(3), dfp(3), dfv(3), wda, cfq, wv, sref, lref, wtot
   integer(I4P)                                     :: nv, nt, ord, nq, t, q, i1, i2, i3, k, idx(3), j

   nv = size(vertices, 2, kind=I4P) ; nt = size(triangles, 2, kind=I4P)
   ord = 3_I4P ; if (present(order)) ord = order
   xref = 0.0_R8P ; if (present(ref_point)) xref = ref_point
   inv_q = 1.0_R8P / max(abs(q_inf), 1.0e-30_R8P)
   visc_fac = 0.0_R8P ; if (mu > 0.0_R8P .and. delta_n > 0.0_R8P) visc_fac = mu / delta_n
   call dunavant_rule(ord, nq, b1, b2, b3, wq)
   allocate(loads%cp_vert(nv), loads%cf_vert(nv), loads%tau_vert(3, nv))
   allocate(cf_s(nv), cf_c(nv), wa_s(nv), wa_c(nv), ts(3, nv), tc(3, nv))
   cf_s = 0.0_R8P ; cf_c = 0.0_R8P ; wa_s = 0.0_R8P ; wa_c = 0.0_R8P
   ts = 0.0_R8P ; tc = 0.0_R8P ; fps = 0.0_R8P ; fpc = 0.0_R8P ; fvs = 0.0_R8P ; fvc = 0.0_R8P
   mps = 0.0_R8P ; mpc = 0.0_R8P ; mvs = 0.0_R8P ; mvc = 0.0_R8P ; as = 0.0_R8P ; ac = 0.0_R8P

   do t = 1_I4P, nt
      i1 = triangles(1, t) ; i2 = triangles(2, t) ; i3 = triangles(3, t)
      if (min(i1, i2, i3) < 1_I4P .or. max(i1, i2, i3) > nv) cycle
      v1 = vertices(:, i1) ; v2 = vertices(:, i2) ; v3 = vertices(:, i3)
      fn = cross3(v2 - v1, v3 - v1) ; lfn = sqrt(sum(fn * fn))
      if (lfn <= 1.0e-30_R8P) cycle
      area = 0.5_R8P * lfn ; nrm = fn / lfn ; idx = [i1, i2, i3]
      call neumaier_add(as, ac, area)
      do q = 1_I4P, nq
         wda = wq(q) * area ; xq = b1(q) * v1 + b2(q) * v2 + b3(q) * v3
         pq = b1(q) * p_vert(i1) + b2(q) * p_vert(i2) + b3(q) * p_vert(i3)
         tauq = 0.0_R8P
         if (visc_fac > 0.0_R8P) then
            uq = b1(q) * u_off(:, i1) + b2(q) * u_off(:, i2) + b3(q) * u_off(:, i3)
            tauq = visc_fac * (uq - dot_product(uq, nrm) * nrm)
         endif
         dfp = -wda * (pq - p_inf) * nrm ; dfv = wda * tauq
         call neumaier_add3(fps, fpc, dfp) ; call neumaier_add3(fvs, fvc, dfv)
         call neumaier_add3(mps, mpc, cross3(xq - xref, dfp)) ; call neumaier_add3(mvs, mvc, cross3(xq - xref, dfv))
         cfq = sqrt(sum(tauq * tauq)) * inv_q ; wv = wda * Q1_C
         do j = 1_I4P, 3_I4P
            k = idx(j)
            call neumaier_add(wa_s(k), wa_c(k), wv)
            call neumaier_add(cf_s(k), cf_c(k), wv * cfq)
            call neumaier_add3(ts(:, k), tc(:, k), wv * tauq)
         enddo
      enddo
   enddo
   loads%wetted_area = as + ac
   loads%force_p = fps + fpc ; loads%force_v = fvs + fvc ; loads%force = loads%force_p + loads%force_v
   loads%moment_p = mps + mpc ; loads%moment_v = mvs + mvc ; loads%moment = loads%moment_p + loads%moment_v
   sref = max(loads%wetted_area, 1.0e-30_R8P) ; if (present(s_ref)) sref = max(abs(s_ref), 1.0e-30_R8P)
   lref = 1.0_R8P ; if (present(l_ref)) lref = max(abs(l_ref), 1.0e-30_R8P)
   loads%cf_force = loads%force * inv_q / sref ; loads%cf_moment = loads%moment * inv_q / (sref * lref)
   do k = 1_I4P, nv
      loads%cp_vert(k) = (p_vert(k) - p_inf) * inv_q
      wtot = wa_s(k) + wa_c(k)
      if (wtot > 1.0e-30_R8P) then
         loads%cf_vert(k) = (cf_s(k) + cf_c(k)) / wtot
         loads%tau_vert(:, k) = (ts(:, k) + tc(:, k)) / wtot
      else
         loads%cf_vert(k) = 0.0_R8P ; loads%tau_vert(:, k) = 0.0_R8P
      endif
   enddo
   if (present(iso_cp)) call iso_cp%set_mesh(vertices, triangles, scalars=loads%cp_vert, scalar_name='Cp')
   if (present(iso_cf)) call iso_cf%set_mesh(vertices, triangles, scalars=loads%cf_vert, scalar_name='Cf')
   endsubroutine surface_cp_cf

   subroutine trace_surface_streamlines(vertices, triangles, vec_vert, seeds, lines, ribbons, &
                                        step, max_steps, max_length, direction, ribbon_width, normal_offset)
   !< Integrate tangent-projected 3D oil-flow streamlines strictly constrained to the triangulated surface manifold
   !< via half-edge triangle adjacency traversal, optionally emitting surface-conforming `ribbons` (`isosurface_object`).
   real(R8P),               intent(in)            :: vertices(:,:), vec_vert(:,:), seeds(:,:)
   integer(I4P),            intent(in)            :: triangles(:,:)
   type(streamline3d_set),  intent(out)           :: lines
   type(isosurface_object), intent(out), optional :: ribbons
   real(R8P),               intent(in),  optional :: step, max_length, ribbon_width, normal_offset
   integer(I4P),            intent(in),  optional :: max_steps
   character(len=*),        intent(in),  optional :: direction
   integer(I4P), allocatable                      :: adj(:,:)
   real(R8P),    allocatable                      :: fnrm(:,:), vnrm(:,:), fp(:,:), fs(:), fn(:,:), bp(:,:), bs(:), bn(:,:)
   real(R8P),    allocatable                      :: cp(:,:), cs(:), cn(:,:), all_n(:,:)
   real(R8P)                                      :: ds, max_len, diag, mean_e, rw, noff, lo(3), hi(3), b0(3), p0(3)
   integer(I4P)                                   :: nv, nt, ns, nmax, s, nf, nb, nc, t0, k, n_used, n_cap
   character(len=16)                              :: dir_mode

   call lines%clear()
   nv = size(vertices, 2, kind=I4P) ; nt = size(triangles, 2, kind=I4P) ; ns = size(seeds, 2, kind=I4P)
   if (nv < 3_I4P .or. nt < 1_I4P .or. ns < 1_I4P) then
      if (present(ribbons)) call ribbons%free() ; return
   endif
   lo = minval(vertices, dim=2) ; hi = maxval(vertices, dim=2)
   diag = max(sqrt(sum((hi - lo)**2)), 1.0e-12_R8P)
   allocate(fnrm(3, nt), vnrm(3, nv))
   call build_normals_and_edges(vertices, triangles, fnrm, vnrm, adj, mean_e)
   ds = max(0.45_R8P * mean_e, 1.0e-6_R8P * diag) ; if (present(step)) ds = max(step, 1.0e-9_R8P * diag)
   nmax = 1200_I4P ; if (present(max_steps)) nmax = max(max_steps, 4_I4P)
   max_len = 8.0_R8P * diag ; if (present(max_length)) max_len = max(max_length, ds)
   dir_mode = 'both' ; if (present(direction)) dir_mode = trim(adjustl(direction))
   allocate(fp(3, nmax + 1_I4P), fs(nmax + 1_I4P), fn(3, nmax + 1_I4P))
   allocate(bp(3, nmax + 1_I4P), bs(nmax + 1_I4P), bn(3, nmax + 1_I4P))
   n_cap = max(256_I4P, ns * 64_I4P) ; n_used = 0_I4P ; allocate(all_n(3, n_cap))

   do s = 1_I4P, ns
      call nearest_triangle(vertices, triangles, seeds(:, s), t0, b0, p0)
      if (t0 < 1_I4P) cycle
      nf = 0_I4P ; nb = 0_I4P
      if (trim(dir_mode) /= 'backward') &
         call march_surface(vertices, triangles, vec_vert, fnrm, vnrm, adj, t0, b0, 1.0_R8P, ds, nmax, max_len, fp, fs, fn, nf)
      if (trim(dir_mode) /= 'forward') &
         call march_surface(vertices, triangles, vec_vert, fnrm, vnrm, adj, t0, b0, -1.0_R8P, ds, nmax, max_len, bp, bs, bn, nb)
      if (trim(dir_mode) == 'forward') then
         if (nf >= 2_I4P) then ; call lines%append_line(fp(:, 1:nf), fs(1:nf)) ; call append_nrm(all_n, n_used, fn(:, 1:nf)) ; endif
      elseif (trim(dir_mode) == 'backward') then
         if (nb >= 2_I4P) then ; call lines%append_line(bp(:, 1:nb), bs(1:nb)) ; call append_nrm(all_n, n_used, bn(:, 1:nb)) ; endif
      else
         nc = max(nb - 1_I4P, 0_I4P) + nf
         if (nc >= 2_I4P) then
            allocate(cp(3, nc), cs(nc), cn(3, nc))
            do k = 1_I4P, max(nb - 1_I4P, 0_I4P)
               cp(:, k) = bp(:, nb - k + 1_I4P) ; cs(k) = bs(nb - k + 1_I4P) ; cn(:, k) = bn(:, nb - k + 1_I4P)
            enddo
            if (nf > 0_I4P) then
               cp(:, max(nb - 1_I4P, 0_I4P) + 1_I4P:nc) = fp(:, 1:nf)
               cs(max(nb - 1_I4P, 0_I4P) + 1_I4P:nc) = fs(1:nf)
               cn(:, max(nb - 1_I4P, 0_I4P) + 1_I4P:nc) = fn(:, 1:nf)
            endif
            call lines%append_line(cp, cs) ; call append_nrm(all_n, n_used, cn)
            deallocate(cp, cs, cn)
         endif
      endif
   enddo
   call lines%trim_arrays()
   if (present(ribbons)) then
      rw = 0.008_R8P * diag ; if (present(ribbon_width)) rw = max(ribbon_width, 1.0e-6_R8P * diag)
      noff = 0.25_R8P * rw ; if (present(normal_offset)) noff = normal_offset
      call build_surface_ribbons(all_n(:, 1:n_used), lines, rw, noff, ribbons)
   endif
   endsubroutine trace_surface_streamlines

   pure subroutine append_nrm(buf, used, add)
   !< Append per-point unit normals `add(3, n)` into growable `buf`, matching `lines` (with 1 padding column on separator).
   real(R8P), allocatable, intent(inout) :: buf(:,:)
   integer(I4P),           intent(inout) :: used
   real(R8P),              intent(in)    :: add(:,:)
   real(R8P), allocatable                :: tmp(:,:)
   integer(I4P)                          :: n, need, cap

   n = size(add, 2, kind=I4P) ; need = used + n + merge(1_I4P, 0_I4P, used > 0_I4P)
   if (need > size(buf, 2, kind=I4P)) then
      cap = max(2_I4P * size(buf, 2, kind=I4P), need)
      allocate(tmp(3, cap)) ; tmp(:, 1:used) = buf(:, 1:used) ; call move_alloc(tmp, buf)
   endif
   if (used > 0_I4P) then ; used = used + 1_I4P ; buf(:, used) = 0.0_R8P ; endif
   buf(:, used + 1_I4P:used + n) = add ; used = used + n
   endsubroutine append_nrm

   subroutine build_normals_and_edges(vertices, triangles, fnrm, vnrm, adj, mean_e)
   !< Compute unit triangle normals, smooth vertex normals, mean edge length, and half-edge adjacency `adj(3, nt)`.
   real(R8P),                 intent(in)  :: vertices(:,:)
   integer(I4P),              intent(in)  :: triangles(:,:)
   real(R8P),                 intent(out) :: fnrm(:,:), vnrm(:,:)
   integer(I4P), allocatable, intent(out) :: adj(:,:)
   real(R8P),                 intent(out) :: mean_e
   integer(I4P)                           :: nv, nt, t, e, i1, i2, i3, u, v, nbuck, h, cur, ne, k
   integer(I4P), allocatable              :: head(:), nxt(:), eu(:), ev(:), et(:), ee(:)
   real(R8P)                              :: e1(3), e2(3), e3(3), fn(3), lfn, esum

   nv = size(vertices, 2, kind=I4P) ; nt = size(triangles, 2, kind=I4P)
   fnrm = 0.0_R8P ; vnrm = 0.0_R8P ; esum = 0.0_R8P
   allocate(adj(3, nt)) ; adj = 0_I4P
   nbuck = max(64_I4P, 3_I4P * nt + 1_I4P)
   ne = 3_I4P * nt
   allocate(head(nbuck), nxt(ne), eu(ne), ev(ne), et(ne), ee(ne))
   head = 0_I4P ; k = 0_I4P

   do t = 1_I4P, nt
      i1 = triangles(1, t) ; i2 = triangles(2, t) ; i3 = triangles(3, t)
      e1 = vertices(:, i2) - vertices(:, i1)
      e2 = vertices(:, i3) - vertices(:, i1)
      e3 = vertices(:, i3) - vertices(:, i2)
      esum = esum + sqrt(sum(e1 * e1)) + sqrt(sum(e2 * e2)) + sqrt(sum(e3 * e3))
      fn = cross3(e1, e2) ; lfn = sqrt(sum(fn * fn))
      if (lfn > 1.0e-30_R8P) then
         fnrm(:, t) = fn / lfn
         vnrm(:, i1) = vnrm(:, i1) + fn ; vnrm(:, i2) = vnrm(:, i2) + fn ; vnrm(:, i3) = vnrm(:, i3) + fn
      endif
      ! Edge e is opposite vertex e: e=1 -> (i2,i3), e=2 -> (i3,i1), e=3 -> (i1,i2)
      do e = 1_I4P, 3_I4P
         select case (e)
         case (1_I4P) ; u = min(i2, i3) ; v = max(i2, i3)
         case (2_I4P) ; u = min(i3, i1) ; v = max(i3, i1)
         case default ; u = min(i1, i2) ; v = max(i1, i2)
         endselect
         h = int(mod(abs(int(u, I8P) * 73856093_I8P + int(v, I8P) * 19349663_I8P), int(nbuck, I8P)), I4P) + 1_I4P
         cur = head(h)
         do while (cur > 0_I4P)
            if (eu(cur) == u .and. ev(cur) == v) then
               adj(e, t) = et(cur) ; adj(ee(cur), et(cur)) = t
               exit
            endif
            cur = nxt(cur)
         enddo
         if (cur == 0_I4P) then
            k = k + 1_I4P
            eu(k) = u ; ev(k) = v ; et(k) = t ; ee(k) = e
            nxt(k) = head(h) ; head(h) = k
         endif
      enddo
   enddo
   mean_e = esum / real(max(3_I4P * nt, 1_I4P), R8P)
   do t = 1_I4P, nv
      lfn = sqrt(sum(vnrm(:, t)**2))
      if (lfn > 1.0e-30_R8P) vnrm(:, t) = vnrm(:, t) / lfn
   enddo
   endsubroutine build_normals_and_edges

   pure subroutine project_to_triangle(p, v1, v2, v3, b, q)
   !< Project 3D point `p` onto triangle `(v1, v2, v3)` returning clamped barycentric weights `b(3)` and closest point `q(3)`.
   real(R8P), intent(in)  :: p(3), v1(3), v2(3), v3(3)
   real(R8P), intent(out) :: b(3), q(3)
   real(R8P)              :: e0(3), e1(3), d(3), d00, d01, d11, d20, d21, denom, u, v, w

   e0 = v2 - v1 ; e1 = v3 - v1 ; d = p - v1
   d00 = dot_product(e0, e0) ; d01 = dot_product(e0, e1) ; d11 = dot_product(e1, e1)
   d20 = dot_product(d, e0)  ; d21 = dot_product(d, e1)
   denom = d00 * d11 - d01 * d01
   if (abs(denom) <= 1.0e-30_R8P) then
      b = Q1_C ; q = Q1_C * (v1 + v2 + v3) ; return
   endif
   v = (d11 * d20 - d01 * d21) / denom
   w = (d00 * d21 - d01 * d20) / denom
   u = 1.0_R8P - v - w
   if (u < 0.0_R8P) then
      v = min(max(v + 0.5_R8P * u, 0.0_R8P), 1.0_R8P) ; w = 1.0_R8P - v ; u = 0.0_R8P
   endif
   if (v < 0.0_R8P) then
      w = min(max(w + 0.5_R8P * v, 0.0_R8P), 1.0_R8P) ; u = 1.0_R8P - w ; v = 0.0_R8P
   endif
   if (w < 0.0_R8P) then
      u = min(max(u + 0.5_R8P * w, 0.0_R8P), 1.0_R8P) ; v = 1.0_R8P - u ; w = 0.0_R8P
   endif
   b = [u, v, w] ; q = u * v1 + v * v2 + w * v3
   endsubroutine project_to_triangle

   pure subroutine nearest_triangle(vertices, triangles, p, tbest, bbest, qbest)
   !< Locate the triangle closest to `p(3)`, returning triangle index `tbest`, barycentric `bbest`, and surface point `qbest`.
   real(R8P),    intent(in)  :: vertices(:,:)
   integer(I4P), intent(in)  :: triangles(:,:)
   real(R8P),    intent(in)  :: p(3)
   integer(I4P), intent(out) :: tbest
   real(R8P),    intent(out) :: bbest(3), qbest(3)
   real(R8P)                 :: d2min, d2, b(3), q(3)
   integer(I4P)              :: t, nt

   nt = size(triangles, 2, kind=I4P)
   tbest = 0_I4P ; d2min = huge(1.0_R8P) ; bbest = Q1_C ; qbest = p
   do t = 1_I4P, nt
      call project_to_triangle(p, vertices(:, triangles(1, t)), vertices(:, triangles(2, t)), &
                               vertices(:, triangles(3, t)), b, q)
      d2 = sum((q - p)**2)
      if (d2 < d2min) then
         d2min = d2 ; tbest = t ; bbest = b ; qbest = q
      endif
   enddo
   endsubroutine nearest_triangle

   subroutine march_surface(vertices, triangles, vec_vert, fnrm, vnrm, adj, t0, b0, sgn, ds, nmax, max_len, op, os, onrm, nout)
   !< March one tangent-projected surface oil-flow streamline across adjacent triangles using RK2 edge-crossing steps.
   real(R8P),    intent(in)  :: vertices(:,:), vec_vert(:,:), fnrm(:,:), vnrm(:,:)
   integer(I4P), intent(in)  :: triangles(:,:), adj(:,:), t0, nmax
   real(R8P),    intent(in)  :: b0(3), sgn, ds, max_len
   real(R8P),    intent(out) :: op(3, nmax + 1_I4P), os(nmax + 1_I4P), onrm(3, nmax + 1_I4P)
   integer(I4P), intent(out) :: nout
   integer(I4P)              :: cur, nxt_t, prev_t, step_k, hops, e_hit, i1, i2, i3
   real(R8P)                 :: b(3), p(3), p_new(3), b_new(3), b_mid(3), v1(3), v2(3), v3(3), nrm(3), sn(3)
   real(R8P)                 :: vel(3), vt(3), spd, rem, dt, alpha, a_min, arc, vtol, lsn

   vtol = 1.0e-12_R8P ; cur = t0 ; b = b0 ; prev_t = 0_I4P ; arc = 0.0_R8P ; nout = 0_I4P
   i1 = triangles(1, cur) ; i2 = triangles(2, cur) ; i3 = triangles(3, cur)
   p = b(1) * vertices(:, i1) + b(2) * vertices(:, i2) + b(3) * vertices(:, i3)
   vel = b(1) * vec_vert(:, i1) + b(2) * vec_vert(:, i2) + b(3) * vec_vert(:, i3)
   nrm = fnrm(:, cur) ; vt = vel - dot_product(vel, nrm) * nrm ; spd = sqrt(sum(vt * vt))
   if (.not. ieee_is_finite(spd) .or. spd <= vtol) return
   sn = b(1) * vnrm(:, i1) + b(2) * vnrm(:, i2) + b(3) * vnrm(:, i3) ; lsn = sqrt(sum(sn * sn))
   nout = 1_I4P ; op(:, 1) = p ; os(1) = spd ; onrm(:, 1) = merge(sn / max(lsn, 1.0e-30_R8P), nrm, lsn > 1.0e-30_R8P)

   do step_k = 1_I4P, nmax
      if (arc >= max_len .or. nout >= nmax + 1_I4P) exit
      rem = min(ds, max_len - arc) ; hops = 0_I4P
      do while (rem > 1.0e-9_R8P * ds .and. hops < 16_I4P)
         hops = hops + 1_I4P
         i1 = triangles(1, cur) ; i2 = triangles(2, cur) ; i3 = triangles(3, cur)
         v1 = vertices(:, i1) ; v2 = vertices(:, i2) ; v3 = vertices(:, i3) ; nrm = fnrm(:, cur)
         vel = b(1) * vec_vert(:, i1) + b(2) * vec_vert(:, i2) + b(3) * vec_vert(:, i3)
         vt = vel - dot_product(vel, nrm) * nrm ; spd = sqrt(sum(vt * vt))
         if (.not. ieee_is_finite(spd) .or. spd <= vtol) then ; rem = -1.0_R8P ; exit ; endif
         p_new = p + (sgn * 0.5_R8P * rem / spd) * vt
         call bary_unclamped(p_new, v1, v2, v3, b_mid)
         b_mid = max(b_mid, 0.0_R8P) ; b_mid = b_mid / max(sum(b_mid), 1.0e-30_R8P)
         vel = b_mid(1) * vec_vert(:, i1) + b_mid(2) * vec_vert(:, i2) + b_mid(3) * vec_vert(:, i3)
         vt = vel - dot_product(vel, nrm) * nrm ; spd = sqrt(sum(vt * vt))
         if (.not. ieee_is_finite(spd) .or. spd <= vtol) then ; rem = -1.0_R8P ; exit ; endif
         p_new = p + (sgn * rem / spd) * vt
         call bary_unclamped(p_new, v1, v2, v3, b_new)
         if (minval(b_new) >= -1.0e-12_R8P) then
            b = max(b_new, 0.0_R8P) ; b = b / max(sum(b), 1.0e-30_R8P)
            p = b(1) * v1 + b(2) * v2 + b(3) * v3 ; arc = arc + rem ; rem = 0.0_R8P
         else
            e_hit = 0_I4P ; a_min = 2.0_R8P
            do nxt_t = 1_I4P, 3_I4P
               if (b_new(nxt_t) < -1.0e-12_R8P .and. b(nxt_t) - b_new(nxt_t) > 1.0e-15_R8P) then
                  alpha = max(0.0_R8P, b(nxt_t) / (b(nxt_t) - b_new(nxt_t)))
                  if (alpha < a_min) then ; a_min = alpha ; e_hit = nxt_t ; endif
               endif
            enddo
            if (e_hit == 0_I4P .or. a_min > 1.0_R8P) then ; rem = -1.0_R8P ; exit ; endif
            dt = a_min * rem ; b = (1.0_R8P - a_min) * b + a_min * b_new
            b(e_hit) = 0.0_R8P ; b = max(b, 0.0_R8P) ; b = b / max(sum(b), 1.0e-30_R8P)
            p = b(1) * v1 + b(2) * v2 + b(3) * v3 ; arc = arc + dt ; rem = rem - dt
            nxt_t = adj(e_hit, cur)
            if (nxt_t <= 0_I4P .or. (nxt_t == prev_t .and. dt < 1.0e-7_R8P * ds)) then ; rem = -1.0_R8P ; exit ; endif
            prev_t = cur ; cur = nxt_t
            call project_to_triangle(p, vertices(:, triangles(1, cur)), vertices(:, triangles(2, cur)), &
                                     vertices(:, triangles(3, cur)), b, p)
         endif
      enddo
      if (sum((p - op(:, nout))**2) > (1.0e-7_R8P * ds)**2) then
         i1 = triangles(1, cur) ; i2 = triangles(2, cur) ; i3 = triangles(3, cur)
         vel = b(1) * vec_vert(:, i1) + b(2) * vec_vert(:, i2) + b(3) * vec_vert(:, i3)
         vt = vel - dot_product(vel, fnrm(:, cur)) * fnrm(:, cur)
         sn = b(1) * vnrm(:, i1) + b(2) * vnrm(:, i2) + b(3) * vnrm(:, i3) ; lsn = sqrt(sum(sn * sn))
         nout = nout + 1_I4P ; op(:, nout) = p ; os(nout) = sqrt(sum(vt * vt))
         onrm(:, nout) = merge(sn / max(lsn, 1.0e-30_R8P), fnrm(:, cur), lsn > 1.0e-30_R8P)
      endif
      if (rem < 0.0_R8P) exit
   enddo
   endsubroutine march_surface

   pure subroutine bary_unclamped(p, v1, v2, v3, b)
   !< Unclamped barycentric coordinates of `p` projected onto the plane of `(v1, v2, v3)`.
   real(R8P), intent(in)  :: p(3), v1(3), v2(3), v3(3)
   real(R8P), intent(out) :: b(3)
   real(R8P)              :: e0(3), e1(3), d(3), d00, d01, d11, d20, d21, denom, v, w
   e0 = v2 - v1 ; e1 = v3 - v1 ; d = p - v1
   d00 = dot_product(e0, e0) ; d01 = dot_product(e0, e1) ; d11 = dot_product(e1, e1)
   d20 = dot_product(d, e0)  ; d21 = dot_product(d, e1) ; denom = d00 * d11 - d01 * d01
   if (abs(denom) <= 1.0e-30_R8P) then ; b = Q1_C ; return ; endif
   v = (d11 * d20 - d01 * d21) / denom ; w = (d00 * d21 - d01 * d20) / denom
   b = [1.0_R8P - v - w, v, w]
   endsubroutine bary_unclamped

   subroutine build_surface_ribbons(pt_nrm, lines, half_w, lift, ribbons)
   !< Construct an `O(N_pts)` surface-conforming `isosurface_object` ribbon mesh lifted along local wall normals.
   real(R8P),               intent(in)  :: pt_nrm(:,:)
   type(streamline3d_set),  intent(in)  :: lines
   real(R8P),               intent(in)  :: half_w, lift
   type(isosurface_object), intent(out) :: ribbons
   real(R8P),    allocatable            :: rv(:,:), rn(:,:), rs(:)
   integer(I4P), allocatable            :: rt(:,:)
   integer(I4P)                         :: nv_tot, nt_tot, l, i0, n, k, iv, it, idx
   real(R8P)                            :: nrm(3), tang(3), bin(3), ltn, lb, p(3)

   call ribbons%free() ; if (lines%count < 1_I4P) return
   nv_tot = 0_I4P ; nt_tot = 0_I4P
   do l = 1_I4P, lines%count
      if (lines%lengths(l) >= 2_I4P) then
         nv_tot = nv_tot + 2_I4P * lines%lengths(l) ; nt_tot = nt_tot + 2_I4P * (lines%lengths(l) - 1_I4P)
      endif
   enddo
   if (nv_tot < 4_I4P .or. nt_tot < 2_I4P) return
   allocate(rv(3, nv_tot), rn(3, nv_tot), rs(nv_tot), rt(3, nt_tot))
   iv = 0_I4P ; it = 0_I4P
   do l = 1_I4P, lines%count
      n = lines%lengths(l) ; if (n < 2_I4P) cycle
      i0 = lines%starts(l)
      do k = 1_I4P, n
         idx = i0 + k - 1_I4P ; p = lines%p(:, idx) ; nrm = pt_nrm(:, idx)
         if (k == 1_I4P) then ; tang = lines%p(:, idx + 1_I4P) - p
         elseif (k == n) then ; tang = p - lines%p(:, idx - 1_I4P)
         else ; tang = lines%p(:, idx + 1_I4P) - lines%p(:, idx - 1_I4P) ; endif
         tang = tang - dot_product(tang, nrm) * nrm ; ltn = sqrt(sum(tang * tang))
         if (ltn > 1.0e-30_R8P) then ; tang = tang / ltn ; else ; tang = [1.0_R8P, 0.0_R8P, 0.0_R8P] ; endif
         bin = cross3(nrm, tang) ; lb = sqrt(sum(bin * bin)) ; if (lb > 1.0e-30_R8P) bin = bin / lb
         rv(:, iv + 1_I4P) = p + lift * nrm - half_w * bin ; rv(:, iv + 2_I4P) = p + lift * nrm + half_w * bin
         rn(:, iv + 1_I4P) = nrm ; rn(:, iv + 2_I4P) = nrm
         rs(iv + 1_I4P) = lines%s(idx) ; rs(iv + 2_I4P) = lines%s(idx)
         if (k > 1_I4P) then
            rt(:, it + 1_I4P) = [iv - 1_I4P, iv, iv + 2_I4P] ; rt(:, it + 2_I4P) = [iv - 1_I4P, iv + 2_I4P, iv + 1_I4P]
            it = it + 2_I4P
         endif
         iv = iv + 2_I4P
      enddo
   enddo
   call ribbons%set_mesh(rv(:, 1:iv), rt(:, 1:it), normals=rn(:, 1:iv), scalars=rs(1:iv), scalar_name='oilflow')
   endsubroutine build_surface_ribbons
endmodule foresight_lic
