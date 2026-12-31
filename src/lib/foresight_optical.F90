!< foresight_optical, customizable 2D optical flow visualization presets and composable image filters.
module foresight_optical
!< foresight_optical, customizable 2D optical flow visualization presets and composable image filters.
!<
!< Implements the exact numerical formulas of ADAM's IRIS optical scripts (`shadowgraph.py`, `fig256_render.py`,
!< `album3d_render.py`) in pure Fortran:
!< - Optical presets: `shadowgraph_filter` (linear symmetric-clipped or photographic `tanh`), `schlieren_filter`
!<   (exponential bright-edges-on-black or linear knife-edge), `interferogram_filter` (`cos^2(pi*(rho-rho_ref)/fringe)`),
!<   and `fringe_count` (exact dark half-integer crossings along an arbitrary polyline).
!< - Composable 2D filters: `optical_percentile`, `percentile_clip`, `symmetric_range`, `tone_map` (`tanh`/`exp`/`log1p`),
!<   separable reflect-padded `gaussian_blur`, `body_mask`, `crop_image`/`crop_plane`, deterministic SplitMix64
!<   `film_grain`, and smooth radial `vignette`.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
use foresight_mesh_slice, only : mesh_plane
use foresight_sort, only : sort_r8
use penf, only : I4P, I8P, R8P

implicit none
private
public :: body_mask
public :: bos_background_pattern
public :: bos_from_deflections
public :: bos_render
public :: crop_image
public :: crop_plane
public :: film_grain
public :: fringe_count
public :: gaussian_blur
public :: interferogram_filter
public :: interferogram_finite
public :: optical_percentile
public :: percentile_clip
public :: schlieren_directional
public :: schlieren_filter
public :: schlieren_rainbow
public :: shadowgraph_filter
public :: symmetric_range
public :: tone_map
public :: vignette

real(R8P), parameter :: PI = acos(-1.0_R8P) !< Pi.

contains
   pure function optical_percentile(img, pct, mask) result(val)
   !< Exact linear-interpolated percentile (matching NumPy's `nanpercentile`) over finite unmasked pixels.
   real(R8P), intent(in)           :: img(:,:)  !< 2D image.
   real(R8P), intent(in)           :: pct       !< Percentile in [0, 100].
   logical,   intent(in), optional :: mask(:,:) !< Optional mask (.true. = excluded pixel).
   real(R8P)                       :: val       !< Percentile value (0 if no finite pixels).
   real(R8P), allocatable          :: vals(:)   !< Packed finite values.
   real(R8P)                       :: p, pos, frac !< Clamped percentile & fractional index.
   integer(I4P)                    :: nx, ny, i, j, n, lo, hi !< Counters.
   logical                         :: use_mask  !< Mask active.

   nx = size(img, 1, kind=I4P)
   ny = size(img, 2, kind=I4P)
   use_mask = present(mask)
   if (use_mask) use_mask = size(mask, 1) == nx .and. size(mask, 2) == ny
   n = 0_I4P
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         if (use_mask) then
            if (mask(i, j)) cycle
         endif
         if (ieee_is_finite(img(i, j))) n = n + 1_I4P
      enddo
   enddo
   if (n == 0_I4P) then
      val = 0.0_R8P
      return
   endif
   allocate(vals(n))
   n = 0_I4P
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         if (use_mask) then
            if (mask(i, j)) cycle
         endif
         if (ieee_is_finite(img(i, j))) then
            n = n + 1_I4P
            vals(n) = img(i, j)
         endif
      enddo
   enddo
   call sort_r8(vals)
   p = min(max(pct, 0.0_R8P), 100.0_R8P)
   pos = (p / 100.0_R8P) * real(n - 1_I4P, R8P)
   lo = int(floor(pos), I4P)
   hi = int(ceiling(pos), I4P)
   frac = pos - real(lo, R8P)
   val = vals(lo + 1_I4P) * (1.0_R8P - frac) + vals(hi + 1_I4P) * frac
   endfunction optical_percentile

   pure subroutine symmetric_range(img, lo_pct, hi_pct, vmax, mask)
   !< Compute symmetric range bound `vmax = max(|P_lo|, |P_hi|)` (matching `shadowgraph.py` shadowgraph range).
   real(R8P), intent(in)           :: img(:,:)  !< 2D image.
   real(R8P), intent(in)           :: lo_pct    !< Low percentile (e.g. 1.0).
   real(R8P), intent(in)           :: hi_pct    !< High percentile (e.g. 99.0).
   real(R8P), intent(out)          :: vmax      !< Symmetric half-range (>= 0).
   logical,   intent(in), optional :: mask(:,:) !< Optional excluded pixels.
   real(R8P)                       :: plo, phi  !< Percentile endpoints.

   plo = optical_percentile(img, lo_pct, mask)
   phi = optical_percentile(img, hi_pct, mask)
   vmax = max(abs(plo), abs(phi))
   endsubroutine symmetric_range

   subroutine percentile_clip(img, lo_pct, hi_pct, out, vmin, vmax, normalize, mask)
   !< Clip `img` to its `[lo_pct, hi_pct]` percentile range, optionally normalizing to `[0, 1]`.
   real(R8P),              intent(in)            :: img(:,:)  !< Input image.
   real(R8P),              intent(in)            :: lo_pct    !< Low percentile.
   real(R8P),              intent(in)            :: hi_pct    !< High percentile.
   real(R8P), allocatable, intent(out)           :: out(:,:)  !< Clipped image.
   real(R8P),              intent(out), optional :: vmin      !< Low bound used.
   real(R8P),              intent(out), optional :: vmax      !< High bound used.
   logical,                intent(in),  optional :: normalize !< Normalize to `[0, 1]`.
   logical,                intent(in),  optional :: mask(:,:) !< Excluded pixels.
   real(R8P)                                     :: lo, hi, span !< Bounds.
   logical                                       :: norm      !< Normalize flag.
   integer(I4P)                                  :: i, j, nx, ny !< Counters.

   lo = optical_percentile(img, lo_pct, mask)
   hi = optical_percentile(img, hi_pct, mask)
   if (present(vmin)) vmin = lo
   if (present(vmax)) vmax = hi
   norm = .false.
   if (present(normalize)) norm = normalize
   nx = size(img, 1, kind=I4P) ; ny = size(img, 2, kind=I4P)
   allocate(out(nx, ny))
   span = hi - lo
   !$omp parallel do default(none) shared(img, out, nx, ny, lo, hi, span, norm) private(i, j) schedule(static)
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         if (.not. ieee_is_finite(img(i, j))) then
            out(i, j) = img(i, j)
         else
            out(i, j) = min(max(img(i, j), lo), hi)
            if (norm) then
               if (span > 0.0_R8P) then
                  out(i, j) = (out(i, j) - lo) / span
               else
                  out(i, j) = 0.0_R8P
               endif
            endif
         endif
      enddo
   enddo
   !$omp end parallel do
   endsubroutine percentile_clip

   subroutine tone_map(img, mode, out, gain, scale, offset)
   !< Nonlinear tone mapping: `'tanh'` (`offset + 0.5*tanh(gain*img/scale)`), `'exp'` (`1 - exp(-gain*max(img,0)/scale)`),
   !< or `'log1p'` (`log(1 + gain*max(img,0)/scale) / log(1 + gain)`).
   real(R8P),              intent(in)           :: img(:,:) !< Input image.
   character(len=*),       intent(in)           :: mode     !< `'tanh'`, `'exp'`, or `'log1p'`.
   real(R8P), allocatable, intent(out)          :: out(:,:) !< Tone-mapped image.
   real(R8P),              intent(in), optional :: gain     !< Contrast gain (default 1.6 tanh, 6.0 exp, 10.0 log1p).
   real(R8P),              intent(in), optional :: scale    !< Normalization scale (default 1.0).
   real(R8P),              intent(in), optional :: offset   !< Center offset for `'tanh'` (default 0.5).
   real(R8P)                                    :: g, sc, off, denom, x !< Parameters.
   integer(I4P)                                 :: i, j, nx, ny, mode_id !< Counters & mode code.

   sc = 1.0_R8P
   if (present(scale)) sc = scale
   if (abs(sc) <= 1.0e-30_R8P) sc = 1.0_R8P
   off = 0.5_R8P
   if (present(offset)) off = offset
   select case (trim(mode))
   case ('tanh')
      mode_id = 1_I4P ; g = 1.6_R8P
      if (present(gain)) g = gain
   case ('exp')
      mode_id = 2_I4P ; g = 6.0_R8P
      if (present(gain)) g = gain
   case ('log1p')
      mode_id = 3_I4P ; g = 10.0_R8P
      if (present(gain)) g = gain
   case default
      mode_id = 0_I4P ; g = 1.0_R8P
      if (present(gain)) g = gain
   endselect
   denom = log(1.0_R8P + max(g, 1.0e-12_R8P))
   nx = size(img, 1, kind=I4P) ; ny = size(img, 2, kind=I4P)
   allocate(out(nx, ny))
   !$omp parallel do default(none) shared(img, out, nx, ny, mode_id, g, sc, off, denom) private(i, j, x) schedule(static)
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         if (.not. ieee_is_finite(img(i, j))) then
            out(i, j) = img(i, j)
            cycle
         endif
         x = img(i, j) / sc
         select case (mode_id)
         case (1_I4P)
            out(i, j) = off + 0.5_R8P * tanh(g * x)
         case (2_I4P)
            out(i, j) = 1.0_R8P - exp(-g * max(x, 0.0_R8P))
         case (3_I4P)
            out(i, j) = log(1.0_R8P + g * max(x, 0.0_R8P)) / denom
         case default
            out(i, j) = x
         endselect
      enddo
   enddo
   !$omp end parallel do
   endsubroutine tone_map

   subroutine gaussian_blur(img, sigma, out)
   !< Separable 2D Gaussian blur with reflect-edge boundary conditions (matching `scipy.ndimage.gaussian_filter` /
   !< `album3d_render.py`'s `gauss_blur` with `truncate = 4.0`).
   real(R8P),              intent(in)  :: img(:,:) !< Input image.
   real(R8P),              intent(in)  :: sigma    !< Standard deviation in pixels (<= 0 copies input).
   real(R8P), allocatable, intent(out) :: out(:,:) !< Blurred image.
   real(R8P), allocatable              :: ker(:), tmp(:,:) !< 1D kernel and pass-1 buffer.
   real(R8P)                           :: ksum, acc !< Normalization & accumulator.
   integer(I4P)                        :: nx, ny, rad, m, i, j, idx !< Indices.

   nx = size(img, 1, kind=I4P) ; ny = size(img, 2, kind=I4P)
   allocate(out(nx, ny))
   if (sigma <= 0.0_R8P .or. nx == 0_I4P .or. ny == 0_I4P) then
      out = img
      return
   endif
   rad = max(1_I4P, int(4.0_R8P * sigma + 0.5_R8P, I4P))
   allocate(ker(-rad:rad))
   ksum = 0.0_R8P
   do m = -rad, rad
      ker(m) = exp(-0.5_R8P * (real(m, R8P) / sigma)**2)
      ksum = ksum + ker(m)
   enddo
   ker = ker / ksum

   allocate(tmp(nx, ny))
   ! Pass 1: along axis 1 (reflect padding: -1 -> 1, 0 -> 1, nx+1 -> nx, matching scipy mode='reflect')
   !$omp parallel do default(none) shared(img, tmp, ker, nx, ny, rad) private(i, j, m, idx, acc) schedule(static)
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         acc = 0.0_R8P
         do m = -rad, rad
            idx = reflect_index(i + m, nx)
            if (ieee_is_finite(img(idx, j))) acc = acc + ker(m) * img(idx, j)
         enddo
         tmp(i, j) = acc
      enddo
   enddo
   !$omp end parallel do
   ! Pass 2: along axis 2
   !$omp parallel do default(none) shared(tmp, out, ker, nx, ny, rad) private(i, j, m, idx, acc) schedule(static)
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         acc = 0.0_R8P
         do m = -rad, rad
            idx = reflect_index(j + m, ny)
            acc = acc + ker(m) * tmp(i, idx)
         enddo
         out(i, j) = acc
      enddo
   enddo
   !$omp end parallel do
   endsubroutine gaussian_blur

   pure function reflect_index(idx, n) result(r)
   !< Reflect index `idx` into `[1, n]` matching `scipy.ndimage` `mode='reflect'` (`d c b a | a b c d | d c b a`).
   integer(I4P), intent(in) :: idx, n !< Index and length.
   integer(I4P)             :: r      !< Reflected 1-based index.
   integer(I4P)             :: k, period !< Zero-based helper.

   if (n <= 1_I4P) then
      r = 1_I4P
      return
   endif
   period = 2_I4P * n
   k = modulo(idx - 1_I4P, period)
   if (k < n) then
      r = k + 1_I4P
   else
      r = period - k
   endif
   endfunction reflect_index

   pure subroutine body_mask(img, mask, fill_value)
   !< Overwrite masked body-skin pixels (`mask == .true.`) with `fill_value` (default 0.0).
   real(R8P), intent(inout)        :: img(:,:)   !< Image to mask in place.
   logical,   intent(in)           :: mask(:,:)  !< Solid/skin mask (same shape as `img`).
   real(R8P), intent(in), optional :: fill_value !< Replacement value (default 0.0).
   real(R8P)                       :: fv         !< Fill value.
   integer(I4P)                    :: i, j, nx, ny !< Counters.

   fv = 0.0_R8P
   if (present(fill_value)) fv = fill_value
   nx = min(size(img, 1, kind=I4P), size(mask, 1, kind=I4P))
   ny = min(size(img, 2, kind=I4P), size(mask, 2, kind=I4P))
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         if (mask(i, j)) img(i, j) = fv
      enddo
   enddo
   endsubroutine body_mask

   pure subroutine crop_image(img, extent, win, out, out_extent)
   !< Crop 2D image `img(nx, ny)` with `extent = [xmin, xmax, ymin, ymax]` to window `win = [x0, x1, y0, y1]`
   !< (exact match to `fig256_render.py`'s `crop`).
   real(R8P),              intent(in)  :: img(:,:)      !< Input image.
   real(R8P),              intent(in)  :: extent(4)     !< `[xmin, xmax, ymin, ymax]`.
   real(R8P),              intent(in)  :: win(4)        !< Target `[x0, x1, y0, y1]`.
   real(R8P), allocatable, intent(out) :: out(:,:)      !< Cropped image.
   real(R8P),              intent(out) :: out_extent(4) !< Exact cropped extent.
   real(R8P)                           :: dx, dy        !< Pixel sizes.
   integer(I4P)                        :: nx, ny, i0, i1, j0, j1 !< Bounds.

   nx = size(img, 1, kind=I4P) ; ny = size(img, 2, kind=I4P)
   dx = (extent(2) - extent(1)) / real(max(nx, 1_I4P), R8P)
   dy = (extent(4) - extent(3)) / real(max(ny, 1_I4P), R8P)
   i0 = max(0_I4P, nint((win(1) - extent(1)) / dx, I4P))
   i1 = min(nx,    nint((win(2) - extent(1)) / dx, I4P))
   j0 = max(0_I4P, nint((win(3) - extent(3)) / dy, I4P))
   j1 = min(ny,    nint((win(4) - extent(3)) / dy, I4P))
   if (i1 <= i0 .or. j1 <= j0) then
      allocate(out(0, 0))
      out_extent = [extent(1), extent(1), extent(3), extent(3)]
      return
   endif
   allocate(out(i1 - i0, j1 - j0))
   out = img(i0 + 1_I4P:i1, j0 + 1_I4P:j1)
   out_extent = [extent(1) + real(i0, R8P) * dx, extent(1) + real(i1, R8P) * dx, &
                 extent(3) + real(j0, R8P) * dy, extent(3) + real(j1, R8P) * dy]
   endsubroutine crop_image

   pure subroutine crop_plane(plane, win, out)
   !< Crop a `mesh_plane` to `[x0, x1, y0, y1]`.
   type(mesh_plane), intent(in)  :: plane  !< Input plane.
   real(R8P),        intent(in)  :: win(4) !< Window `[x0, x1, y0, y1]`.
   type(mesh_plane), intent(out) :: out    !< Cropped plane.
   real(R8P)                     :: ext(4), oext(4) !< Extents.

   out = plane
   ext = [plane%lo(1), plane%lo(1) + real(plane%n(1), R8P) * plane%spacing(1), &
          plane%lo(2), plane%lo(2) + real(plane%n(2), R8P) * plane%spacing(2)]
   call crop_image(plane%values, ext, win, out%values, oext)
   out%lo = [oext(1), oext(3)]
   out%n = shape(out%values, kind=I4P)
   endsubroutine crop_plane

   pure subroutine film_grain(img, amplitude, seed)
   !< Add deterministic zero-mean film grain (`[-amplitude, +amplitude]`) using SplitMix64 integer arithmetic
   !< (100% reproducible and byte-identical across compilers), clamped to `[0, 1]`.
   real(R8P),    intent(inout)        :: img(:,:)  !< Normalized image `[0, 1]` modified in place.
   real(R8P),    intent(in)           :: amplitude !< Grain amplitude (e.g. 0.025).
   integer(I8P), intent(in), optional :: seed      !< Deterministic seed (default 1729).
   integer(I8P)                       :: st, z, u  !< PRNG state.
   real(R8P)                          :: r1, r2, noise !< Uniform & triangular noise.
   integer(I4P)                       :: i, j, nx, ny !< Counters.
   integer(I8P), parameter            :: MASK53 = int(z'001FFFFFFFFFFFFF', I8P)
   real(R8P),    parameter            :: INV53  = 1.0_R8P / 9007199254740992.0_R8P

   if (amplitude <= 0.0_R8P) return
   st = 1729_I8P
   if (present(seed)) st = seed
   nx = size(img, 1, kind=I4P) ; ny = size(img, 2, kind=I4P)
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         if (.not. ieee_is_finite(img(i, j))) cycle
         call splitmix64_next(st, z)
         u = iand(shiftr(z, 11), MASK53)
         r1 = real(u, R8P) * INV53
         call splitmix64_next(st, z)
         u = iand(shiftr(z, 11), MASK53)
         r2 = real(u, R8P) * INV53
         ! Zero-mean triangular noise in [-amplitude, +amplitude]
         noise = (r1 - r2) * amplitude
         img(i, j) = min(max(img(i, j) + noise, 0.0_R8P), 1.0_R8P)
      enddo
   enddo
   endsubroutine film_grain

   pure subroutine splitmix64_next(state, out)
   !< Portable SplitMix64 step using 64-bit two's-complement wrap-around bit ops (identical across all compilers).
   integer(I8P), intent(inout) :: state !< State, advanced in place.
   integer(I8P), intent(out)   :: out   !< Mixed output word.
   integer(I8P)                :: z     !< Work word.
   integer(I8P), parameter :: C_INC = -7046029254386353131_I8P ! 0x9E3779B97F4A7C15
   integer(I8P), parameter :: C_M1  = -4658895280553007687_I8P ! 0xBF58476D1CE4E5B9
   integer(I8P), parameter :: C_M2  = -7723592293110705685_I8P ! 0x94D049BB133111EB

   state = state + C_INC
   z = state
   z = ieor(z, shiftr(z, 30)) * C_M1
   z = ieor(z, shiftr(z, 27)) * C_M2
   out = ieor(z, shiftr(z, 31))
   endsubroutine splitmix64_next

   subroutine vignette(img, strength)
   !< Apply smooth radial darkening `1 - strength * ((2*u-1)^2 + (2*v-1)^2) / 2` to `[0, 1]` plate `img`.
   real(R8P), intent(inout) :: img(:,:) !< Normalized image modified in place.
   real(R8P), intent(in)    :: strength !< Corner falloff in `[0, 1]` (e.g. 0.18).
   real(R8P)                :: u, v, r2, fac !< Normalized coords & factor.
   integer(I4P)             :: i, j, nx, ny !< Counters.

   if (strength <= 0.0_R8P) return
   nx = size(img, 1, kind=I4P) ; ny = size(img, 2, kind=I4P)
   !$omp parallel do default(none) shared(img, nx, ny, strength) private(i, j, u, v, r2, fac) schedule(static)
   do j = 1_I4P, ny
      v = 2.0_R8P * (real(j, R8P) - 0.5_R8P) / real(max(ny, 1_I4P), R8P) - 1.0_R8P
      do i = 1_I4P, nx
         if (.not. ieee_is_finite(img(i, j))) cycle
         u = 2.0_R8P * (real(i, R8P) - 0.5_R8P) / real(max(nx, 1_I4P), R8P) - 1.0_R8P
         r2 = 0.5_R8P * (u * u + v * v)
         fac = max(1.0_R8P - strength * r2, 0.0_R8P)
         img(i, j) = min(max(img(i, j) * fac, 0.0_R8P), 1.0_R8P)
      enddo
   enddo
   !$omp end parallel do
   endsubroutine vignette

   !--- Optical flow visualization presets -----------------------------------------------------------------------------

   subroutine shadowgraph_filter(lap, out, clip_lo, clip_hi, tanh_map, gain, blur_sigma, mask, vmin, vmax, &
                                 tone, invert, grain, grain_seed, vignette_strength)
   !< Shadowgraph optical filter on Laplacian of density `lap`:
   !< - `tone = 'linear'` (default when `tanh_map` absent/`.false.`, `shadowgraph.py` parity): `shown = -lap`,
   !<   symmetric percentile range `[-m, m]` from `[clip_lo, clip_hi]` (defaults `1.0, 99.0`), clipped to `[-m, m]`.
   !< - `tone = 'tanh'` (or `tanh_map=.true.`, `album3d_render.py` parity): `scale = percentile(|lap|, clip_hi)`
   !<   (default 99.3), `out = 0.5 + 0.5 * tanh(gain * gaussian_blur(-lap / scale, blur_sigma))` (`vmin=0, vmax=1`).
   !< - `tone = 'log1p'`: signed symmetric logarithmic compression `0.5 + 0.5 * sign(u) * log(1 + gain*|u|)/log(1 + gain)`
   !<   with `u = clamp(-lap / scale, -1, 1)` (`gain` default `8.0`, `vmin=0, vmax=1`) — preserves both weak acoustic
   !<   waves and strong shocks simultaneously.
   !< - Optional post-stages: `invert`, deterministic `grain` (`film_grain`), and `vignette_strength`.
   real(R8P),              intent(in)            :: lap(:,:)          !< Density Laplacian (2D or LOS-integrated).
   real(R8P), allocatable, intent(out)           :: out(:,:)          !< Filtered shadowgraph image.
   real(R8P),              intent(in),  optional :: clip_lo           !< Low percentile (default 1.0).
   real(R8P),              intent(in),  optional :: clip_hi           !< High percentile (default 99.0 linear, 99.3 tanh/log1p).
   logical,                intent(in),  optional :: tanh_map          !< Photographic tanh tone-mapping (default `.false.`).
   real(R8P),              intent(in),  optional :: gain              !< Contrast gain (`1.6` tanh, `8.0` log1p).
   real(R8P),              intent(in),  optional :: blur_sigma        !< Optional pre-tone Gaussian blur sigma (default `0.0`).
   logical,                intent(in),  optional :: mask(:,:)         !< Solid/body mask (zeroed before filtering).
   real(R8P),              intent(out), optional :: vmin              !< Recommended color range low bound.
   real(R8P),              intent(out), optional :: vmax              !< Recommended color range high bound.
   character(len=*),       intent(in),  optional :: tone              !< `'linear'`, `'tanh'`, or `'log1p'`.
   logical,                intent(in),  optional :: invert            !< Invert bright/dark polarity (default `.false.`).
   real(R8P),              intent(in),  optional :: grain             !< Optional film grain amplitude (default `0.0`).
   integer(I8P),           intent(in),  optional :: grain_seed        !< Optional film grain SplitMix64 seed.
   real(R8P),              intent(in),  optional :: vignette_strength !< Optional radial vignette strength (default `0.0`).
   real(R8P), allocatable                        :: work(:,:), blurred(:,:) !< Work buffers.
   character(len=16)                             :: mode_str          !< Effective tone mode.
   real(R8P)                                     :: plo, phi, g, sig, m_lim, sc, gr, vig, u, denom !< Parameters.
   logical                                       :: use_tanh, do_inv  !< Mode flags.
   integer(I4P)                                  :: i, j, nx, ny      !< Counters.

   use_tanh = .false.
   if (present(tanh_map)) use_tanh = tanh_map
   if (present(tone)) then
      mode_str = trim(adjustl(tone))
      if (len_trim(mode_str) == 0) mode_str = merge('tanh  ', 'linear', use_tanh)
   else
      mode_str = merge('tanh  ', 'linear', use_tanh)
   endif

   plo = 1.0_R8P ; if (present(clip_lo)) plo = clip_lo
   phi = merge(99.0_R8P, 99.3_R8P, trim(mode_str) == 'linear')
   if (present(clip_hi)) phi = clip_hi
   g = merge(8.0_R8P, 1.6_R8P, trim(mode_str) == 'log1p')
   if (present(gain)) g = gain
   sig = 0.0_R8P ; if (present(blur_sigma)) sig = max(blur_sigma, 0.0_R8P)
   do_inv = .false. ; if (present(invert)) do_inv = invert
   gr = 0.0_R8P ; if (present(grain)) gr = max(grain, 0.0_R8P)
   vig = 0.0_R8P ; if (present(vignette_strength)) vig = max(vignette_strength, 0.0_R8P)

   nx = size(lap, 1, kind=I4P) ; ny = size(lap, 2, kind=I4P)
   allocate(work(nx, ny))
   work = -lap
   if (present(mask)) call body_mask(work, mask, 0.0_R8P)

   select case (trim(mode_str))
   case ('tanh')
      sc = optical_percentile(abs(work), phi, mask)
      if (sc <= 1.0e-30_R8P) sc = 1.0_R8P
      work = work / sc
      if (sig > 0.0_R8P) then
         call gaussian_blur(work, sig, blurred)
         call move_alloc(blurred, work)
      endif
      call tone_map(work, 'tanh', out, gain=g, scale=1.0_R8P, offset=0.5_R8P)
      call apply_unit_post(out, 1.0_R8P, do_inv, gr, grain_seed, vig)
      if (present(vmin)) vmin = 0.0_R8P
      if (present(vmax)) vmax = 1.0_R8P

   case ('log1p')
      sc = optical_percentile(abs(work), phi, mask)
      if (sc <= 1.0e-30_R8P) sc = 1.0_R8P
      work = work / sc
      if (sig > 0.0_R8P) then
         call gaussian_blur(work, sig, blurred)
         call move_alloc(blurred, work)
      endif
      denom = log(1.0_R8P + max(g, 1.0e-12_R8P))
      allocate(out(nx, ny))
      !$omp parallel do default(none) shared(work, out, nx, ny, g, denom) private(i, j, u) schedule(static)
      do j = 1_I4P, ny
         do i = 1_I4P, nx
            if (ieee_is_finite(work(i, j))) then
               u = min(max(work(i, j), -1.0_R8P), 1.0_R8P)
               out(i, j) = 0.5_R8P + 0.5_R8P * sign(log(1.0_R8P + max(g, 1.0e-12_R8P) * abs(u)) / denom, u)
            else
               out(i, j) = work(i, j)
            endif
         enddo
      enddo
      !$omp end parallel do
      call apply_unit_post(out, 1.0_R8P, do_inv, gr, grain_seed, vig)
      if (present(vmin)) vmin = 0.0_R8P
      if (present(vmax)) vmax = 1.0_R8P

   case default ! 'linear'
      if (sig > 0.0_R8P) then
         call gaussian_blur(work, sig, blurred)
         call move_alloc(blurred, work)
         if (present(mask)) call body_mask(work, mask, 0.0_R8P)
      endif
      call symmetric_range(work, plo, phi, m_lim, mask)
      allocate(out(nx, ny))
      !$omp parallel do default(none) shared(work, out, nx, ny, m_lim, do_inv) private(i, j) schedule(static)
      do j = 1_I4P, ny
         do i = 1_I4P, nx
            if (ieee_is_finite(work(i, j))) then
               out(i, j) = min(max(work(i, j), -m_lim), m_lim)
               if (do_inv) out(i, j) = -out(i, j)
            else
               out(i, j) = work(i, j)
            endif
         enddo
      enddo
      !$omp end parallel do
      if (gr > 0.0_R8P .or. vig > 0.0_R8P) then
         if (m_lim > 1.0e-30_R8P) then
            !$omp parallel do default(none) shared(out, nx, ny, m_lim) private(i, j) schedule(static)
            do j = 1_I4P, ny
               do i = 1_I4P, nx
                  if (ieee_is_finite(out(i, j))) out(i, j) = 0.5_R8P + 0.5_R8P * (out(i, j) / m_lim)
               enddo
            enddo
            !$omp end parallel do
            call apply_unit_post(out, 1.0_R8P, .false., gr, grain_seed, vig)
            if (present(vmin)) vmin = 0.0_R8P
            if (present(vmax)) vmax = 1.0_R8P
            return
         endif
      endif
      if (present(vmin)) vmin = -m_lim
      if (present(vmax)) vmax =  m_lim
   endselect
   endsubroutine shadowgraph_filter

   subroutine schlieren_filter(grad_img, out, exp_map, gain, clip_lo, clip_hi, mask, vmin, vmax, &
                               cutoff, gamma, invert, blur_sigma, grain, grain_seed, vignette_strength, &
                               knife_angle, mode, gy)
   !< Numerical schlieren optical filter on density gradient magnitude or directional component:
   !< - Default (`exp_map=.true.`, `fig256_render.py`/`album3d_render.py` parity): mask body to 0, optional
   !<   `blur_sigma`, `scale = percentile(grad, clip_hi)` (default 99.7), optional deadband `cutoff` (`0..1`),
   !<   `out = (1 - exp(-gain * g_eff)) ** gamma` (`gain=6.0`, `gamma=1.0`).
   !< - Linear (`exp_map=.false.`, `shadowgraph.py` knife-edge parity): clip to `[clip_lo, clip_hi]` (defaults `1, 99`).
   !< - Directional delegation: when `gy` is supplied, delegates directly to `schlieren_directional(grad_img, gy, ...)`.
   !< - Optional post-stages: `invert` (flip bright/dark), deterministic `grain` (`film_grain`), and `vignette_strength`.
   real(R8P),              intent(in)            :: grad_img(:,:)     !< `|grad(rho)|` or `gx = d(rho)/dx`.
   real(R8P), allocatable, intent(out)           :: out(:,:)          !< Filtered schlieren image.
   logical,                intent(in),  optional :: exp_map           !< Exponential mapping (default `.true.`).
   real(R8P),              intent(in),  optional :: gain              !< Exponential gain (default `6.0`).
   real(R8P),              intent(in),  optional :: clip_lo           !< Low percentile for linear mode (default `1.0`).
   real(R8P),              intent(in),  optional :: clip_hi           !< High percentile (default `99.7` exp, `99.0` linear).
   logical,                intent(in),  optional :: mask(:,:)         !< Solid/body mask (zeroed before filtering).
   real(R8P),              intent(out), optional :: vmin              !< Color range low bound.
   real(R8P),              intent(out), optional :: vmax              !< Color range high bound.
   real(R8P),              intent(in),  optional :: cutoff            !< Low-gradient cutoff fraction `[0, 1)` (default `0.0`).
   real(R8P),              intent(in),  optional :: gamma             !< Power-law gamma exponent `> 0` (default `1.0`).
   logical,                intent(in),  optional :: invert            !< Invert bright/dark polarity (default `.false.`).
   real(R8P),              intent(in),  optional :: blur_sigma        !< Optional pre-tone Gaussian blur sigma (default `0.0`).
   real(R8P),              intent(in),  optional :: grain             !< Optional film grain amplitude (default `0.0`).
   integer(I8P),           intent(in),  optional :: grain_seed        !< Optional film grain SplitMix64 seed.
   real(R8P),              intent(in),  optional :: vignette_strength !< Optional radial vignette strength (default `0.0`).
   real(R8P),              intent(in),  optional :: knife_angle       !< Knife normal angle [deg] when `gy` is present.
   character(len=*),       intent(in),  optional :: mode              !< `'magnitude'`, `'knife'`, or `'darkfield'`.
   real(R8P),              intent(in),  optional :: gy(:,:)           !< Optional y-gradient component for directional mode.
   real(R8P), allocatable                        :: work(:,:), blurred(:,:) !< Work buffers.
   real(R8P)                                     :: g, plo, phi, sc, lo_v, hi_v, cut, gam, sig, gr, vig, inv_c !< Params.
   logical                                       :: use_exp, do_inv   !< Mode flags.
   integer(I4P)                                  :: i, j, nx, ny      !< Counters.

   if (present(gy)) then
      call schlieren_directional(grad_img, gy, out, knife_angle=knife_angle, mode=mode, cutoff=cutoff, &
                                 exp_map=exp_map, gain=gain, gamma=gamma, clip_lo=clip_lo, clip_hi=clip_hi, &
                                 invert=invert, blur_sigma=blur_sigma, grain=grain, grain_seed=grain_seed, &
                                 vignette_strength=vignette_strength, mask=mask, vmin=vmin, vmax=vmax)
      return
   endif

   use_exp = .true.
   if (present(exp_map)) use_exp = exp_map
   g = 6.0_R8P ; if (present(gain)) g = gain
   plo = 1.0_R8P ; if (present(clip_lo)) plo = clip_lo
   phi = merge(99.7_R8P, 99.0_R8P, use_exp)
   if (present(clip_hi)) phi = clip_hi
   cut = 0.0_R8P ; if (present(cutoff)) cut = min(max(cutoff, 0.0_R8P), 0.99_R8P)
   gam = 1.0_R8P ; if (present(gamma)) gam = max(gamma, 1.0e-3_R8P)
   do_inv = .false. ; if (present(invert)) do_inv = invert
   sig = 0.0_R8P ; if (present(blur_sigma)) sig = max(blur_sigma, 0.0_R8P)
   gr = 0.0_R8P ; if (present(grain)) gr = max(grain, 0.0_R8P)
   vig = 0.0_R8P ; if (present(vignette_strength)) vig = max(vignette_strength, 0.0_R8P)

   work = grad_img
   if (present(mask)) call body_mask(work, mask, 0.0_R8P)
   if (sig > 0.0_R8P) then
      call gaussian_blur(work, sig, blurred)
      call move_alloc(blurred, work)
      if (present(mask)) call body_mask(work, mask, 0.0_R8P)
   endif

   nx = size(work, 1, kind=I4P) ; ny = size(work, 2, kind=I4P)
   if (use_exp) then
      sc = optical_percentile(work, phi)
      if (sc <= 1.0e-30_R8P) sc = 1.0_R8P
      if (cut > 0.0_R8P) then
         inv_c = 1.0_R8P / max(1.0_R8P - cut, 1.0e-12_R8P)
         !$omp parallel do default(none) shared(work, nx, ny, sc, cut, inv_c) private(i, j) schedule(static)
         do j = 1_I4P, ny
            do i = 1_I4P, nx
               if (ieee_is_finite(work(i, j))) work(i, j) = max(work(i, j) / sc - cut, 0.0_R8P) * inv_c
            enddo
         enddo
         !$omp end parallel do
         call tone_map(work, 'exp', out, gain=g, scale=1.0_R8P)
      else
         call tone_map(work, 'exp', out, gain=g, scale=sc)
      endif
      call apply_unit_post(out, gam, do_inv, gr, grain_seed, vig)
      if (present(vmin)) vmin = 0.0_R8P
      if (present(vmax)) vmax = 1.0_R8P
   else
      call percentile_clip(work, plo, phi, out, vmin=lo_v, vmax=hi_v, mask=mask)
      if (do_inv .or. abs(gam - 1.0_R8P) > 1.0e-12_R8P .or. gr > 0.0_R8P .or. vig > 0.0_R8P) then
         if (hi_v > lo_v) then
            !$omp parallel do default(none) shared(out, nx, ny, lo_v, hi_v) private(i, j) schedule(static)
            do j = 1_I4P, ny
               do i = 1_I4P, nx
                  if (ieee_is_finite(out(i, j))) out(i, j) = (out(i, j) - lo_v) / (hi_v - lo_v)
               enddo
            enddo
            !$omp end parallel do
            call apply_unit_post(out, gam, do_inv, gr, grain_seed, vig)
            lo_v = 0.0_R8P ; hi_v = 1.0_R8P
         endif
      endif
      if (present(vmin)) vmin = lo_v
      if (present(vmax)) vmax = hi_v
   endif
   endsubroutine schlieren_filter

   subroutine schlieren_directional(gx, gy, out, knife_angle, mode, cutoff, exp_map, gain, gamma, &
                                    clip_lo, clip_hi, invert, blur_sigma, grain, grain_seed, &
                                    vignette_strength, mask, vmin, vmax)
   !< Directional wind-tunnel schlieren filter from 2D density-gradient components `(gx, gy)`:
   !< - `mode = 'knife'` (default): signed knife-edge response along normal `(cos(theta), sin(theta))` where
   !<   `theta = knife_angle` [deg] (`0` = vertical knife sensing `gx`, `90` = horizontal knife sensing `gy`).
   !<   `cutoff` in `[0.05, 0.95]` (default `0.5`) sets the undisturbed background light-source transmission:
   !<   `out = clamp(cutoff + 0.5 * tanh(gain * g_theta / scale), 0, 1)` (`exp_map=.true.`, default `gain=1.6`)
   !<   or `clamp(cutoff + 0.5 * g_theta / scale, 0, 1)` (`exp_map=.false.`).
   !< - `mode = 'magnitude'`: omnidirectional `|grad(rho)| = hypot(gx, gy)` mapped through `schlieren_filter`.
   !< - `mode = 'darkfield'`: Toepler central-stop dark-field schlieren; undisturbed flow is black (`0`), and
   !<   deflections above circular stop `cutoff` (default `0.05`) light up symmetrically regardless of sign.
   real(R8P),              intent(in)            :: gx(:,:), gy(:,:)  !< Density gradient components `(nx, ny)`.
   real(R8P), allocatable, intent(out)           :: out(:,:)          !< Filtered schlieren plate `[0, 1]`.
   real(R8P),              intent(in),  optional :: knife_angle       !< Knife normal angle [deg] (default `0.0`).
   character(len=*),       intent(in),  optional :: mode              !< `'knife'` (default), `'magnitude'`, `'darkfield'`.
   real(R8P),              intent(in),  optional :: cutoff            !< Knife transmission or stop threshold.
   logical,                intent(in),  optional :: exp_map           !< Smooth nonlinear mapping (default `.true.`).
   real(R8P),              intent(in),  optional :: gain              !< Contrast gain (`1.6` knife, `6.0` mag/darkfield).
   real(R8P),              intent(in),  optional :: gamma             !< Power-law gamma exponent (default `1.0`).
   real(R8P),              intent(in),  optional :: clip_lo           !< Low percentile (default `1.0`).
   real(R8P),              intent(in),  optional :: clip_hi           !< High percentile (`99.0` knife, `99.7` mag/darkfield).
   logical,                intent(in),  optional :: invert            !< Invert bright/dark polarity (default `.false.`).
   real(R8P),              intent(in),  optional :: blur_sigma        !< Optional pre-tone Gaussian blur sigma (default `0.0`).
   real(R8P),              intent(in),  optional :: grain             !< Optional film grain amplitude (default `0.0`).
   integer(I8P),           intent(in),  optional :: grain_seed        !< Optional film grain SplitMix64 seed.
   real(R8P),              intent(in),  optional :: vignette_strength !< Optional radial vignette strength (default `0.0`).
   logical,                intent(in),  optional :: mask(:,:)         !< Solid/body mask (zeroed before filtering).
   real(R8P),              intent(out), optional :: vmin              !< Color range low bound (`0.0`).
   real(R8P),              intent(out), optional :: vmax              !< Color range high bound (`1.0`).
   real(R8P), allocatable                        :: wx(:,:), wy(:,:), proj(:,:), bl(:,:) !< Work buffers.
   character(len=16)                             :: m_str             !< Mode selector.
   real(R8P)                                     :: ang, ca, sa, cut, g, gam, plo, phi, sig, gr, vig, sc, inv_c, u !< Params.
   logical                                       :: use_exp, do_inv   !< Flags.
   integer(I4P)                                  :: i, j, nx, ny      !< Counters.

   nx = min(size(gx, 1, kind=I4P), size(gy, 1, kind=I4P))
   ny = min(size(gx, 2, kind=I4P), size(gy, 2, kind=I4P))
   m_str = 'knife'
   if (present(mode)) then
      if (len_trim(mode) > 0) m_str = trim(adjustl(mode))
   endif

   ang = 0.0_R8P ; if (present(knife_angle)) ang = knife_angle
   use_exp = .true. ; if (present(exp_map)) use_exp = exp_map
   gam = 1.0_R8P ; if (present(gamma)) gam = max(gamma, 1.0e-3_R8P)
   do_inv = .false. ; if (present(invert)) do_inv = invert
   sig = 0.0_R8P ; if (present(blur_sigma)) sig = max(blur_sigma, 0.0_R8P)
   gr = 0.0_R8P ; if (present(grain)) gr = max(grain, 0.0_R8P)
   vig = 0.0_R8P ; if (present(vignette_strength)) vig = max(vignette_strength, 0.0_R8P)
   plo = 1.0_R8P ; if (present(clip_lo)) plo = clip_lo

   allocate(wx(nx, ny), wy(nx, ny))
   wx = gx(1:nx, 1:ny) ; wy = gy(1:nx, 1:ny)
   if (present(mask)) then
      call body_mask(wx, mask, 0.0_R8P)
      call body_mask(wy, mask, 0.0_R8P)
   endif
   if (sig > 0.0_R8P) then
      call gaussian_blur(wx, sig, bl) ; call move_alloc(bl, wx)
      call gaussian_blur(wy, sig, bl) ; call move_alloc(bl, wy)
      if (present(mask)) then
         call body_mask(wx, mask, 0.0_R8P)
         call body_mask(wy, mask, 0.0_R8P)
      endif
   endif

   select case (trim(m_str))
   case ('magnitude', 'mag')
      allocate(proj(nx, ny))
      !$omp parallel do default(none) shared(wx, wy, proj, nx, ny) private(i, j) schedule(static)
      do j = 1_I4P, ny
         do i = 1_I4P, nx
            if (ieee_is_finite(wx(i, j)) .and. ieee_is_finite(wy(i, j))) then
               proj(i, j) = hypot(wx(i, j), wy(i, j))
            else
               proj(i, j) = wx(i, j)
            endif
         enddo
      enddo
      !$omp end parallel do
      call schlieren_filter(proj, out, exp_map=use_exp, gain=gain, clip_lo=clip_lo, clip_hi=clip_hi, mask=mask, &
                            vmin=vmin, vmax=vmax, cutoff=cutoff, gamma=gam, invert=do_inv, grain=gr, &
                            grain_seed=grain_seed, vignette_strength=vig)
      return

   case ('darkfield', 'dark-field', 'dark_field')
      cut = 0.05_R8P ; if (present(cutoff)) cut = min(max(cutoff, 0.0_R8P), 0.99_R8P)
      g   = 6.0_R8P  ; if (present(gain))   g   = gain
      phi = 99.7_R8P ; if (present(clip_hi)) phi = clip_hi
      allocate(proj(nx, ny), out(nx, ny))
      !$omp parallel do default(none) shared(wx, wy, proj, nx, ny) private(i, j) schedule(static)
      do j = 1_I4P, ny
         do i = 1_I4P, nx
            if (ieee_is_finite(wx(i, j)) .and. ieee_is_finite(wy(i, j))) then
               proj(i, j) = hypot(wx(i, j), wy(i, j))
            else
               proj(i, j) = wx(i, j)
            endif
         enddo
      enddo
      !$omp end parallel do
      sc = optical_percentile(proj, phi, mask)
      if (sc <= 1.0e-30_R8P) sc = 1.0_R8P
      inv_c = 1.0_R8P / max(1.0_R8P - cut, 1.0e-12_R8P)
      !$omp parallel do default(none) shared(proj, out, nx, ny, sc, cut, inv_c, use_exp, g) private(i, j, u) &
      !$omp schedule(static)
      do j = 1_I4P, ny
         do i = 1_I4P, nx
            if (.not. ieee_is_finite(proj(i, j))) then
               out(i, j) = proj(i, j)
            else
               u = max(proj(i, j) / sc - cut, 0.0_R8P) * inv_c
               if (use_exp) then
                  out(i, j) = 1.0_R8P - exp(-g * u)
               else
                  out(i, j) = min(u, 1.0_R8P)
               endif
            endif
         enddo
      enddo
      !$omp end parallel do

   case default ! 'knife'
      cut = 0.5_R8P  ; if (present(cutoff))  cut = min(max(cutoff, 0.0_R8P), 1.0_R8P)
      g   = 1.6_R8P  ; if (present(gain))    g   = gain
      phi = 99.0_R8P ; if (present(clip_hi)) phi = clip_hi
      ca  = cos(ang * PI / 180.0_R8P)
      sa  = sin(ang * PI / 180.0_R8P)
      allocate(proj(nx, ny), out(nx, ny))
      !$omp parallel do default(none) shared(wx, wy, proj, nx, ny, ca, sa) private(i, j) schedule(static)
      do j = 1_I4P, ny
         do i = 1_I4P, nx
            if (ieee_is_finite(wx(i, j)) .and. ieee_is_finite(wy(i, j))) then
               proj(i, j) = ca * wx(i, j) + sa * wy(i, j)
            else
               proj(i, j) = wx(i, j)
            endif
         enddo
      enddo
      !$omp end parallel do
      call symmetric_range(proj, plo, phi, sc, mask)
      if (sc <= 1.0e-30_R8P) sc = 1.0_R8P
      !$omp parallel do default(none) shared(proj, out, nx, ny, sc, cut, use_exp, g) private(i, j, u) schedule(static)
      do j = 1_I4P, ny
         do i = 1_I4P, nx
            if (.not. ieee_is_finite(proj(i, j))) then
               out(i, j) = proj(i, j)
            else
               u = proj(i, j) / sc
               if (use_exp) then
                  out(i, j) = min(max(cut + 0.5_R8P * tanh(g * u), 0.0_R8P), 1.0_R8P)
               else
                  out(i, j) = min(max(cut + 0.5_R8P * u, 0.0_R8P), 1.0_R8P)
               endif
            endif
         enddo
      enddo
      !$omp end parallel do
   endselect

   call apply_unit_post(out, gam, do_inv, gr, grain_seed, vig)
   if (present(vmin)) vmin = 0.0_R8P
   if (present(vmax)) vmax = 1.0_R8P
   endsubroutine schlieren_directional

   subroutine schlieren_rainbow(gx, gy, r, g, b, gain, cutoff, gamma, clip_hi, blur_sigma, &
                                grain, grain_seed, vignette_strength, invert, mask)
   !< Color rainbow schlieren (Howes 1984 / Settles): maps density-gradient direction `atan2(gy, gx)` onto the
   !< HSV hue wheel (opposite directions are strictly 180 deg opposite hues) and normalized gradient magnitude onto
   !< saturation (bright-field white background when `invert=.false.`, dark-field black background when `invert=.true.`).
   real(R8P),              intent(in)           :: gx(:,:), gy(:,:)  !< Density gradient components `(nx, ny)`.
   real(R8P), allocatable, intent(out)          :: r(:,:), g(:,:), b(:,:) !< RGB channels in `[0, 1]`.
   real(R8P),              intent(in), optional :: gain              !< Saturation gain (default `4.0`).
   real(R8P),              intent(in), optional :: cutoff            !< Deadband fraction `[0, 1)` (default `0.0`).
   real(R8P),              intent(in), optional :: gamma             !< Saturation gamma exponent (default `1.0`).
   real(R8P),              intent(in), optional :: clip_hi           !< Magnitude normalization percentile (default `99.5`).
   real(R8P),              intent(in), optional :: blur_sigma        !< Optional pre-blur sigma (default `0.0`).
   real(R8P),              intent(in), optional :: grain             !< Optional film grain amplitude (default `0.0`).
   integer(I8P),           intent(in), optional :: grain_seed        !< Optional film grain SplitMix64 seed.
   real(R8P),              intent(in), optional :: vignette_strength !< Optional radial vignette strength (default `0.0`).
   logical,                intent(in), optional :: invert            !< `.false.` = white bg (default), `.true.` = black bg.
   logical,                intent(in), optional :: mask(:,:)         !< Solid/body mask (neutral background).
   real(R8P), allocatable                       :: wx(:,:), wy(:,:), mag(:,:), bl(:,:) !< Work buffers.
   real(R8P)                                    :: kg, cut, gam, phi, sig, gr, vig, sc, inv_c !< Params.
   real(R8P)                                    :: hue, sat, val, u, rr, gg, bb !< HSV pixel state.
   logical                                      :: do_inv            !< Dark-field rainbow flag.
   integer(I4P)                                 :: i, j, nx, ny      !< Counters.

   nx = min(size(gx, 1, kind=I4P), size(gy, 1, kind=I4P))
   ny = min(size(gx, 2, kind=I4P), size(gy, 2, kind=I4P))
   kg  = 4.0_R8P  ; if (present(gain))    kg  = gain
   cut = 0.0_R8P  ; if (present(cutoff))  cut = min(max(cutoff, 0.0_R8P), 0.99_R8P)
   gam = 1.0_R8P  ; if (present(gamma))   gam = max(gamma, 1.0e-3_R8P)
   phi = 99.5_R8P ; if (present(clip_hi)) phi = clip_hi
   sig = 0.0_R8P  ; if (present(blur_sigma)) sig = max(blur_sigma, 0.0_R8P)
   gr  = 0.0_R8P  ; if (present(grain))   gr  = max(grain, 0.0_R8P)
   vig = 0.0_R8P  ; if (present(vignette_strength)) vig = max(vignette_strength, 0.0_R8P)
   do_inv = .false. ; if (present(invert)) do_inv = invert

   allocate(wx(nx, ny), wy(nx, ny), mag(nx, ny), r(nx, ny), g(nx, ny), b(nx, ny))
   wx = gx(1:nx, 1:ny) ; wy = gy(1:nx, 1:ny)
   if (present(mask)) then
      call body_mask(wx, mask, 0.0_R8P)
      call body_mask(wy, mask, 0.0_R8P)
   endif
   if (sig > 0.0_R8P) then
      call gaussian_blur(wx, sig, bl) ; call move_alloc(bl, wx)
      call gaussian_blur(wy, sig, bl) ; call move_alloc(bl, wy)
      if (present(mask)) then
         call body_mask(wx, mask, 0.0_R8P)
         call body_mask(wy, mask, 0.0_R8P)
      endif
   endif

   !$omp parallel do default(none) shared(wx, wy, mag, nx, ny) private(i, j) schedule(static)
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         if (ieee_is_finite(wx(i, j)) .and. ieee_is_finite(wy(i, j))) then
            mag(i, j) = hypot(wx(i, j), wy(i, j))
         else
            mag(i, j) = 0.0_R8P
         endif
      enddo
   enddo
   !$omp end parallel do
   sc = optical_percentile(mag, phi, mask)
   if (sc <= 1.0e-30_R8P) sc = 1.0_R8P
   inv_c = 1.0_R8P / max(1.0_R8P - cut, 1.0e-12_R8P)

   !$omp parallel do default(none) shared(wx, wy, mag, r, g, b, nx, ny, sc, cut, inv_c, kg, gam, do_inv) &
   !$omp private(i, j, val, u, sat, hue, rr, gg, bb) schedule(static)
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         if (.not. ieee_is_finite(wx(i, j)) .or. .not. ieee_is_finite(wy(i, j))) then
            val = merge(0.0_R8P, 1.0_R8P, do_inv)
            r(i, j) = val ; g(i, j) = val ; b(i, j) = val
            cycle
         endif
         u = max(mag(i, j) / sc - cut, 0.0_R8P) * inv_c
         sat = (1.0_R8P - exp(-kg * u))**gam
         if (mag(i, j) > 1.0e-30_R8P) then
            hue = modulo(atan2(wy(i, j), wx(i, j)) / (2.0_R8P * PI), 1.0_R8P)
         else
            hue = 0.0_R8P
         endif
         if (do_inv) then
            call hsv_to_rgb(hue, 1.0_R8P, sat, rr, gg, bb)
         else
            call hsv_to_rgb(hue, sat, 1.0_R8P, rr, gg, bb)
         endif
         r(i, j) = rr ; g(i, j) = gg ; b(i, j) = bb
      enddo
   enddo
   !$omp end parallel do

   if (gr > 0.0_R8P) then
      call film_grain(r, gr, seed=grain_seed)
      call film_grain(g, gr, seed=grain_seed)
      call film_grain(b, gr, seed=grain_seed)
   endif
   if (vig > 0.0_R8P) then
      call vignette(r, vig)
      call vignette(g, vig)
      call vignette(b, vig)
   endif
   endsubroutine schlieren_rainbow

   subroutine apply_unit_post(img, gam, do_inv, gr, grain_seed, vig)
   !< Apply optional gamma, inversion, deterministic film grain, and radial vignette on a `[0, 1]` plate.
   real(R8P),    intent(inout)        :: img(:,:)
   real(R8P),    intent(in)           :: gam, gr, vig
   logical,      intent(in)           :: do_inv
   integer(I8P), intent(in), optional :: grain_seed
   integer(I4P)                       :: i, j, nx, ny

   nx = size(img, 1, kind=I4P) ; ny = size(img, 2, kind=I4P)
   if (abs(gam - 1.0_R8P) > 1.0e-12_R8P) then
      !$omp parallel do default(none) shared(img, nx, ny, gam) private(i, j) schedule(static)
      do j = 1_I4P, ny
         do i = 1_I4P, nx
            if (ieee_is_finite(img(i, j))) img(i, j) = min(max(img(i, j), 0.0_R8P), 1.0_R8P)**gam
         enddo
      enddo
      !$omp end parallel do
   endif
   if (do_inv) then
      !$omp parallel do default(none) shared(img, nx, ny) private(i, j) schedule(static)
      do j = 1_I4P, ny
         do i = 1_I4P, nx
            if (ieee_is_finite(img(i, j))) img(i, j) = 1.0_R8P - min(max(img(i, j), 0.0_R8P), 1.0_R8P)
         enddo
      enddo
      !$omp end parallel do
   endif
   if (gr > 0.0_R8P) call film_grain(img, gr, seed=grain_seed)
   if (vig > 0.0_R8P) call vignette(img, vig)
   endsubroutine apply_unit_post

   pure subroutine hsv_to_rgb(h, s, v, r, g, b)
   !< Convert HSV in `[0, 1]^3` to RGB in `[0, 1]^3`.
   real(R8P), intent(in)  :: h, s, v
   real(R8P), intent(out) :: r, g, b
   real(R8P)              :: hf, f, p, q, t
   integer(I4P)           :: sector

   if (s <= 0.0_R8P) then
      r = v ; g = v ; b = v
      return
   endif
   hf = 6.0_R8P * modulo(h, 1.0_R8P)
   sector = int(floor(hf), I4P)
   f = hf - real(sector, R8P)
   p = v * (1.0_R8P - s)
   q = v * (1.0_R8P - s * f)
   t = v * (1.0_R8P - s * (1.0_R8P - f))
   select case (modulo(sector, 6_I4P))
   case (0_I4P) ; r = v ; g = t ; b = p
   case (1_I4P) ; r = q ; g = v ; b = p
   case (2_I4P) ; r = p ; g = v ; b = t
   case (3_I4P) ; r = p ; g = q ; b = v
   case (4_I4P) ; r = t ; g = p ; b = v
   case default ; r = v ; g = p ; b = q
   endselect
   endsubroutine hsv_to_rgb

   subroutine interferogram_filter(rho, fringe, rho_ref, out, phase_shift, contrast, invert, &
                                   blur_sigma, grain, grain_seed, vignette_strength, mask)
   !< Infinite-fringe interferogram intensity:
   !< `I = 0.5*(1 - contrast) + contrast * cos^2(pi*(rho - rho_ref)/fringe + phase_shift)`.
   !< Defaults (`phase_shift=0`, `contrast=1`, `invert=.false.`) reproduce `cos^2(pi*(rho - rho_ref)/fringe)`
   !< bit-identically (1 on uniform stream, 0 on dark half-integer fringes).
   real(R8P),              intent(in)           :: rho(:,:)          !< Density image (2D or LOS-integrated).
   real(R8P),              intent(in)           :: fringe            !< Density step of one fringe (`drho`).
   real(R8P),              intent(in)           :: rho_ref           !< Reference (freestream) density.
   real(R8P), allocatable, intent(out)          :: out(:,:)          !< Intensity in `[(1-contrast)/2, (1+contrast)/2]`.
   real(R8P),              intent(in), optional :: phase_shift       !< Initial optical phase offset [rad] (default `0.0`).
   real(R8P),              intent(in), optional :: contrast          !< Fringe visibility `C in [0, 1]` (default `1.0`).
   logical,                intent(in), optional :: invert            !< Invert bright/dark fringes (`1 - I`, default `.false.`).
   real(R8P),              intent(in), optional :: blur_sigma        !< Optional pre-blur on density (default `0.0`).
   real(R8P),              intent(in), optional :: grain             !< Optional film grain amplitude (default `0.0`).
   integer(I8P),           intent(in), optional :: grain_seed        !< Optional film grain SplitMix64 seed.
   real(R8P),              intent(in), optional :: vignette_strength !< Optional radial vignette strength (default `0.0`).
   logical,                intent(in), optional :: mask(:,:)         !< Optional solid/body mask (set to 0.0).
   real(R8P), allocatable                       :: work(:,:)         !< Working density buffer.
   integer(I4P)                                 :: i, j, nx, ny      !< Counters.
   real(R8P)                                    :: p0, con, sig, gr, vig, c, base !< Parameters.
   logical                                      :: do_inv            !< Invert flag.

   p0  = 0.0_R8P ; if (present(phase_shift)) p0  = phase_shift
   con = 1.0_R8P ; if (present(contrast))    con = min(max(contrast, 0.0_R8P), 1.0_R8P)
   do_inv = .false. ; if (present(invert)) do_inv = invert
   sig = 0.0_R8P ; if (present(blur_sigma)) sig = max(blur_sigma, 0.0_R8P)
   gr  = 0.0_R8P ; if (present(grain))      gr  = max(grain, 0.0_R8P)
   vig = 0.0_R8P ; if (present(vignette_strength)) vig = max(vignette_strength, 0.0_R8P)
   base = 0.5_R8P * (1.0_R8P - con)

   nx = size(rho, 1, kind=I4P) ; ny = size(rho, 2, kind=I4P)
   if (sig > 0.0_R8P) then
      call gaussian_blur(rho, sig, work)
   else
      allocate(work(nx, ny))
      work = rho
   endif

   allocate(out(nx, ny))
   !$omp parallel do default(none) shared(work, out, nx, ny, rho_ref, fringe, p0, base, con) private(i, j, c) &
   !$omp schedule(static)
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         if (ieee_is_finite(work(i, j))) then
            c = cos(PI * (work(i, j) - rho_ref) / fringe + p0)
            out(i, j) = base + con * (c * c)
         else
            out(i, j) = work(i, j)
         endif
      enddo
   enddo
   !$omp end parallel do
   call apply_unit_post(out, 1.0_R8P, do_inv, gr, grain_seed, vig)
   if (present(mask)) call body_mask(out, mask, 0.0_R8P)
   endsubroutine interferogram_filter

   subroutine interferogram_finite(rho, x, y, fringe, rho_ref, carrier_spacing, out, &
                                   carrier_angle, phase_shift, contrast, invert, blur_sigma, &
                                   grain, grain_seed, vignette_strength, mask)
   !< Finite-fringe (tilted-mirror Mach-Zehnder) interferogram:
   !< `s(x, y) = x*cos(alpha) + y*sin(alpha)`,
   !< `phi(x, y) = pi*((rho - rho_ref)/fringe + s/carrier_spacing) + phase_shift`,
   !< `I = 0.5*(1 - contrast) + contrast * cos^2(phi)`.
   !< In undisturbed flow (`rho = rho_ref`), parallel dark reference fringes repeat with exact spatial period
   !< `carrier_spacing`; across a density jump `drho`, each fringe shifts laterally by `-(drho/fringe)*carrier_spacing`.
   real(R8P),              intent(in)           :: rho(:,:)          !< Density image `(nx, ny)`.
   real(R8P),              intent(in)           :: x(:), y(:)        !< Physical coordinates `(nx)` and `(ny)`.
   real(R8P),              intent(in)           :: fringe            !< Density step of one fringe (`drho`).
   real(R8P),              intent(in)           :: rho_ref           !< Reference (freestream) density.
   real(R8P),              intent(in)           :: carrier_spacing   !< Reference fringe spatial period (> 0).
   real(R8P), allocatable, intent(out)          :: out(:,:)          !< Intensity in `[(1-contrast)/2, (1+contrast)/2]`.
   real(R8P),              intent(in), optional :: carrier_angle     !< Carrier wave-vector angle [deg] (default `90.0`).
   real(R8P),              intent(in), optional :: phase_shift       !< Initial optical phase offset [rad] (default `0.0`).
   real(R8P),              intent(in), optional :: contrast          !< Fringe visibility `C in [0, 1]` (default `1.0`).
   logical,                intent(in), optional :: invert            !< Invert bright/dark fringes (default `.false.`).
   real(R8P),              intent(in), optional :: blur_sigma        !< Optional pre-blur on density (default `0.0`).
   real(R8P),              intent(in), optional :: grain             !< Optional film grain amplitude (default `0.0`).
   integer(I8P),           intent(in), optional :: grain_seed        !< Optional film grain SplitMix64 seed.
   real(R8P),              intent(in), optional :: vignette_strength !< Optional radial vignette strength (default `0.0`).
   logical,                intent(in), optional :: mask(:,:)         !< Optional solid/body mask (set to 0.0).
   real(R8P), allocatable                       :: work(:,:)         !< Working density buffer.
   integer(I4P)                                 :: i, j, nx, ny      !< Counters.
   real(R8P)                                    :: ang, ca, sa, p0, con, sig, gr, vig, c, base, s_coord, lam !< Params.
   logical                                      :: do_inv            !< Invert flag.

   ang = 90.0_R8P ; if (present(carrier_angle)) ang = carrier_angle
   ca  = cos(ang * PI / 180.0_R8P)
   sa  = sin(ang * PI / 180.0_R8P)
   lam = max(abs(carrier_spacing), 1.0e-30_R8P)
   p0  = 0.0_R8P ; if (present(phase_shift)) p0  = phase_shift
   con = 1.0_R8P ; if (present(contrast))    con = min(max(contrast, 0.0_R8P), 1.0_R8P)
   do_inv = .false. ; if (present(invert)) do_inv = invert
   sig = 0.0_R8P ; if (present(blur_sigma)) sig = max(blur_sigma, 0.0_R8P)
   gr  = 0.0_R8P ; if (present(grain))      gr  = max(grain, 0.0_R8P)
   vig = 0.0_R8P ; if (present(vignette_strength)) vig = max(vignette_strength, 0.0_R8P)
   base = 0.5_R8P * (1.0_R8P - con)

   nx = size(rho, 1, kind=I4P) ; ny = size(rho, 2, kind=I4P)
   if (sig > 0.0_R8P) then
      call gaussian_blur(rho, sig, work)
   else
      allocate(work(nx, ny))
      work = rho
   endif

   allocate(out(nx, ny))
   !$omp parallel do default(none) shared(work, x, y, out, nx, ny, rho_ref, fringe, ca, sa, lam, p0, base, con) &
   !$omp private(i, j, s_coord, c) schedule(static)
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         if (ieee_is_finite(work(i, j))) then
            s_coord = x(i) * ca + y(j) * sa
            c = cos(PI * ((work(i, j) - rho_ref) / fringe + s_coord / lam) + p0)
            out(i, j) = base + con * (c * c)
         else
            out(i, j) = work(i, j)
         endif
      enddo
   enddo
   !$omp end parallel do
   call apply_unit_post(out, 1.0_R8P, do_inv, gr, grain_seed, vig)
   if (present(mask)) call body_mask(out, mask, 0.0_R8P)
   endsubroutine interferogram_finite

   !--- Synthetic Background-Oriented Schlieren (BOS) ------------------------------------------------------------------

   subroutine bos_background_pattern(nu, nv, bg_ref, dot_radius, density, seed)
   !< Generate a deterministic, high-contrast random Gaussian-dot BOS background plate `bg_ref(nu, nv)` in `[0, 1]`.
   !< Uses per-tile SplitMix64 hashing so results are 100% bit-identical across compilers and OpenMP thread counts.
   integer(I4P),           intent(in)           :: nu, nv     !< Background plate resolution [px].
   real(R8P), allocatable, intent(out)          :: bg_ref(:,:) !< Reference BOS speckle plate in `[0, 1]`.
   real(R8P),              intent(in), optional :: dot_radius !< 1-sigma Gaussian dot radius [px] (default `1.5`).
   real(R8P),              intent(in), optional :: density    !< Mean dots per pixel `in [0.005, 0.4]` (default `0.08`).
   integer(I8P),           intent(in), optional :: seed       !< Deterministic SplitMix64 seed (default `2718281828`).
   real(R8P)                                    :: rad, dens, p_occ, inv_2r2, dx, dy, cx_pos, cy_pos, amp, acc
   real(R8P)                                    :: u0, u1, u2, u3
   integer(I4P)                                 :: cell, srch, i, j, cx0, cy0, cx, cy
   integer(I8P)                                 :: base_seed, st, z
   integer(I8P), parameter                      :: MASK53 = int(z'001FFFFFFFFFFFFF', I8P)
   real(R8P),    parameter                      :: INV53  = 1.0_R8P / 9007199254740992.0_R8P
   integer(I8P), parameter                      :: H_X    = 2654435761_I8P
   integer(I8P), parameter                      :: H_Y    = 2246822519_I8P

   rad = 1.5_R8P ; if (present(dot_radius)) rad = max(dot_radius, 0.5_R8P)
   dens = 0.08_R8P ; if (present(density)) dens = min(max(density, 0.005_R8P), 0.4_R8P)
   base_seed = 2718281828_I8P ; if (present(seed)) base_seed = seed

   cell = max(2_I4P, int(floor(1.0_R8P / sqrt(dens)), I4P))
   p_occ = min(1.0_R8P, dens * real(cell * cell, R8P))
   srch = max(1_I4P, int(ceiling(3.5_R8P * rad / real(cell, R8P)), I4P))
   inv_2r2 = 0.5_R8P / (rad * rad)

   allocate(bg_ref(nu, nv))
   !$omp parallel do default(none) shared(bg_ref, nu, nv, cell, srch, p_occ, inv_2r2, base_seed) &
   !$omp private(i, j, cx0, cy0, cx, cy, st, z, u0, u1, u2, u3, cx_pos, cy_pos, amp, dx, dy, acc) schedule(static)
   do j = 1_I4P, nv
      cy0 = (j - 1_I4P) / cell
      do i = 1_I4P, nu
         cx0 = (i - 1_I4P) / cell
         acc = 0.0_R8P
         do cy = cy0 - srch, cy0 + srch
            do cx = cx0 - srch, cx0 + srch
               st = ieor(base_seed, int(cx, I8P) * H_X + int(cy, I8P) * H_Y)
               call splitmix64_next(st, z) ; u0 = real(iand(shiftr(z, 11), MASK53), R8P) * INV53
               if (u0 > p_occ) cycle
               call splitmix64_next(st, z) ; u1 = real(iand(shiftr(z, 11), MASK53), R8P) * INV53
               call splitmix64_next(st, z) ; u2 = real(iand(shiftr(z, 11), MASK53), R8P) * INV53
               call splitmix64_next(st, z) ; u3 = real(iand(shiftr(z, 11), MASK53), R8P) * INV53
               cx_pos = real(cx * cell, R8P) + 1.0_R8P + (0.12_R8P + 0.76_R8P * u1) * real(cell, R8P)
               cy_pos = real(cy * cell, R8P) + 1.0_R8P + (0.12_R8P + 0.76_R8P * u2) * real(cell, R8P)
               amp = 0.78_R8P + 0.22_R8P * u3
               dx = real(i, R8P) - cx_pos
               dy = real(j, R8P) - cy_pos
               acc = acc + amp * exp(-(dx * dx + dy * dy) * inv_2r2)
            enddo
         enddo
         bg_ref(i, j) = max(0.0_R8P, 1.0_R8P - min(acc, 1.0_R8P))
      enddo
   enddo
   !$omp end parallel do
   endsubroutine bos_background_pattern

   subroutine bos_render(bg_ref, du, dv, img_flow)
   !< Warp reference BOS background `bg_ref(nu, nv)` by apparent pixel displacements `(du, dv)` via sub-pixel
   !< bilinear interpolation `img_flow(i, j) = bg_ref(i - du(i, j), j - dv(i, j))` with reflect boundaries.
   !< Exact zero displacement (`du = dv = 0`) reproduces `bg_ref` bit-identically.
   real(R8P),              intent(in)  :: bg_ref(:,:)   !< Reference background plate `(nu, nv)`.
   real(R8P),              intent(in)  :: du(:,:), dv(:,:) !< Apparent pixel shift `(nu, nv)`.
   real(R8P), allocatable, intent(out) :: img_flow(:,:) !< Flow-distorted BOS plate `(nu, nv)`.
   integer(I4P)                        :: nu, nv, i, j, i0, j0, i1, j1, r0, r1, c0, c1
   real(R8P)                           :: fu, fv, tx, ty

   nu = min(size(bg_ref, 1, kind=I4P), min(size(du, 1, kind=I4P), size(dv, 1, kind=I4P)))
   nv = min(size(bg_ref, 2, kind=I4P), min(size(du, 2, kind=I4P), size(dv, 2, kind=I4P)))
   allocate(img_flow(nu, nv))
   !$omp parallel do default(none) shared(bg_ref, du, dv, img_flow, nu, nv) &
   !$omp private(i, j, fu, fv, i0, j0, i1, j1, tx, ty, r0, r1, c0, c1) schedule(static)
   do j = 1_I4P, nv
      do i = 1_I4P, nu
         if (.not. (ieee_is_finite(du(i, j)) .and. ieee_is_finite(dv(i, j)))) then
            img_flow(i, j) = bg_ref(i, j)
            cycle
         endif
         fu = real(i, R8P) - du(i, j)
         fv = real(j, R8P) - dv(i, j)
         i0 = int(floor(fu), I4P) ; i1 = i0 + 1_I4P ; tx = fu - real(i0, R8P)
         j0 = int(floor(fv), I4P) ; j1 = j0 + 1_I4P ; ty = fv - real(j0, R8P)
         r0 = reflect_index(i0, nu) ; r1 = reflect_index(i1, nu)
         c0 = reflect_index(j0, nv) ; c1 = reflect_index(j1, nv)
         img_flow(i, j) = (1.0_R8P - tx) * (1.0_R8P - ty) * bg_ref(r0, c0) + &
                          tx             * (1.0_R8P - ty) * bg_ref(r1, c0) + &
                          (1.0_R8P - tx) * ty             * bg_ref(r0, c1) + &
                          tx             * ty             * bg_ref(r1, c1)
      enddo
   enddo
   !$omp end parallel do
   endsubroutine bos_render

   subroutine bos_from_deflections(eps_u, eps_v, standoff, spacing_u, spacing_v, bg_ref, img_flow, du, dv)
   !< Convert angular ray deflections `(eps_u, eps_v)` [rad] to apparent background pixel displacements
   !< `du = standoff * eps_u / spacing_u`, `dv = standoff * eps_v / spacing_v`, and warp `bg_ref` into `img_flow`.
   real(R8P),              intent(in)            :: eps_u(:,:), eps_v(:,:) !< Deflection angles [rad] `(nu, nv)`.
   real(R8P),              intent(in)            :: standoff               !< Background standoff distance `Z_D`.
   real(R8P),              intent(in)            :: spacing_u, spacing_v   !< Pixel spacing in world units (> 0).
   real(R8P),              intent(in)            :: bg_ref(:,:)            !< Reference BOS background plate `(nu, nv)`.
   real(R8P), allocatable, intent(out)           :: img_flow(:,:)          !< Flow-distorted BOS plate `(nu, nv)`.
   real(R8P), allocatable, intent(out), optional :: du(:,:), dv(:,:)       !< Optional apparent shifts [px].
   real(R8P), allocatable                        :: du_loc(:,:), dv_loc(:,:)
   real(R8P)                                     :: su, sv
   integer(I4P)                                  :: nu, nv, i, j

   nu = min(size(bg_ref, 1, kind=I4P), min(size(eps_u, 1, kind=I4P), size(eps_v, 1, kind=I4P)))
   nv = min(size(bg_ref, 2, kind=I4P), min(size(eps_u, 2, kind=I4P), size(eps_v, 2, kind=I4P)))
   su = standoff / max(abs(spacing_u), 1.0e-30_R8P)
   sv = standoff / max(abs(spacing_v), 1.0e-30_R8P)
   allocate(du_loc(nu, nv), dv_loc(nu, nv))
   !$omp parallel do default(none) shared(eps_u, eps_v, du_loc, dv_loc, nu, nv, su, sv) private(i, j) schedule(static)
   do j = 1_I4P, nv
      do i = 1_I4P, nu
         du_loc(i, j) = su * eps_u(i, j)
         dv_loc(i, j) = sv * eps_v(i, j)
      enddo
   enddo
   !$omp end parallel do
   call bos_render(bg_ref(1:nu, 1:nv), du_loc, dv_loc, img_flow)
   if (present(du)) call move_alloc(du_loc, du)
   if (present(dv)) call move_alloc(dv_loc, dv)
   endsubroutine bos_from_deflections

   pure function fringe_count(rho, extent, points, fringe, rho_ref, samples) result(count_val)
   !< Count dark fringes crossed along polyline `points(2, npts)` in `[xmin, xmax, ymin, ymax]` coordinates
   !< (exact match to `shadowgraph.py`'s `fringe_count`: half-integer level crossings of `(rho - rho_ref) / fringe`).
   real(R8P),    intent(in)           :: rho(:,:)    !< Density image `(nx, ny)`.
   real(R8P),    intent(in)           :: extent(4)   !< `[xmin, xmax, ymin, ymax]`.
   real(R8P),    intent(in)           :: points(:,:) !< Polyline vertices `(2, npts)`.
   real(R8P),    intent(in)           :: fringe      !< Density step of one fringe.
   real(R8P),    intent(in)           :: rho_ref     !< Reference density.
   integer(I4P), intent(in), optional :: samples     !< Sample points along polyline (default 4000).
   integer(I4P)                       :: count_val   !< Total dark fringes crossed.
   real(R8P), allocatable             :: cum(:)      !< Cumulative arc length.
   real(R8P)                          :: hx, hy, total_s, s, t, x, y, fx, fy, tx, ty, val !< Interpolation.
   integer(I4P)                       :: nx, ny, npts, ns, k, seg, i, j, i1, j1, lvl, prev_lvl !< Counters.

   count_val = 0_I4P
   nx = size(rho, 1, kind=I4P) ; ny = size(rho, 2, kind=I4P)
   npts = size(points, 2, kind=I4P)
   if (nx < 1_I4P .or. ny < 1_I4P .or. npts < 2_I4P) return
   ns = 4000_I4P
   if (present(samples)) ns = max(2_I4P, samples)
   hx = (extent(2) - extent(1)) / real(nx, R8P)
   hy = (extent(4) - extent(3)) / real(ny, R8P)

   allocate(cum(npts))
   cum(1) = 0.0_R8P
   do k = 2_I4P, npts
      cum(k) = cum(k - 1_I4P) + hypot(points(1, k) - points(1, k - 1_I4P), points(2, k) - points(2, k - 1_I4P))
   enddo
   total_s = cum(npts)
   if (total_s <= 0.0_R8P) return

   seg = 1_I4P
   prev_lvl = 0_I4P
   do k = 1_I4P, ns
      s = total_s * real(k - 1_I4P, R8P) / real(ns - 1_I4P, R8P)
      do while (seg < npts - 1_I4P .and. cum(seg + 1_I4P) < s)
         seg = seg + 1_I4P
      enddo
      if (cum(seg + 1_I4P) > cum(seg)) then
         t = (s - cum(seg)) / (cum(seg + 1_I4P) - cum(seg))
      else
         t = 0.0_R8P
      endif
      x = points(1, seg) + t * (points(1, seg + 1_I4P) - points(1, seg))
      y = points(2, seg) + t * (points(2, seg + 1_I4P) - points(2, seg))
      fx = min(max((x - extent(1)) / hx - 0.5_R8P, 0.0_R8P), real(nx, R8P) - 1.000001_R8P)
      fy = min(max((y - extent(3)) / hy - 0.5_R8P, 0.0_R8P), real(ny, R8P) - 1.000001_R8P)
      i = int(fx, I4P) + 1_I4P ; j = int(fy, I4P) + 1_I4P
      tx = fx - real(i - 1_I4P, R8P) ; ty = fy - real(j - 1_I4P, R8P)
      i1 = min(i + 1_I4P, nx) ; j1 = min(j + 1_I4P, ny)
      val = (1.0_R8P - tx) * (1.0_R8P - ty) * rho(i,  j ) + tx * (1.0_R8P - ty) * rho(i1, j ) + &
            (1.0_R8P - tx) * ty             * rho(i,  j1) + tx * ty             * rho(i1, j1)
      lvl = int(floor((val - rho_ref) / fringe - 0.5_R8P), I4P)
      if (k > 1_I4P) count_val = count_val + abs(lvl - prev_lvl)
      prev_lvl = lvl
   enddo
   endfunction fringe_count
endmodule foresight_optical
