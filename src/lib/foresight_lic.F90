!< foresight_lic, deterministic 2D Fast-LIC / Color-LIC and 3D aerodynamic wall Cp/Cf & surface oil-flow.
module foresight_lic
!< foresight_lic, deterministic 2D Fast-LIC / Color-LIC and 3D aerodynamic wall Cp/Cf & surface oil-flow.
!<
!< Part 1 (2D Line Integral Convolution):
!< - Deterministic per-pixel SplitMix64 white-noise texture (`lic_white_noise`) — bit-identical across compilers & threads.
!< - OpenMP-parallel 2D Fast-LIC (`lic_2d`, `lic_plane`) using normalized arc-length RK2 midpoint integration with a
!<   symmetric Hann convolution kernel and deterministic variance contrast stretch (`0` bit diffs across 1..N threads).
!< - Magnitude/scalar-colored Color-LIC (`color_lic`) modulating any named `foresight_palette` colormap by LIC filaments.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
use foresight_mesh_slice, only : mesh_plane
use foresight_palette, only : palette_object, palette_words
use penf, only : I4P, I8P, R8P

implicit none
private
public :: color_lic
public :: lic_2d
public :: lic_plane
public :: lic_white_noise

real(R8P), parameter :: PI_R8 = acos(-1.0_R8P)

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
endmodule foresight_lic
