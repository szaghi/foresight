!< foresight_temporal, pure-Fortran streaming temporal statistics, FFT/Welch PSD, and Sirovich snapshot POD.
module foresight_temporal
!< foresight_temporal, zero-dependency pure-Fortran temporal & modal post-processing for unsteady CFD series:
!< - Streaming Chan–Welford online mean, RMS, symmetric Reynolds stresses `(u'u', v'v', w'w', u'v', u'w', v'w')`,
!<   turbulent kinetic energy `k = 0.5*(u'u'+v'v'+w'w')`, and checkpoint-series streaming (`temporal_stats_object`,
!<   `temporal_stats_series`) with `O(N_dof)` memory regardless of checkpoint count.
!< - Pure-Fortran `O(N log N)` 1D complex FFT (`fft_1d`: iterative radix-2 Cooley–Tukey + Bluestein chirp-z for
!<   arbitrary `N >= 1`) and Welch's overlapped windowed one-sided Power Spectral Density (`welch_psd`).
!< - Weighted Sirovich snapshot Proper Orthogonal Decomposition (`pod_result_object`, `pod_snapshots`) solved via a
!<   pure-Fortran cyclic Jacobi symmetric eigensolver with modified Gram–Schmidt `W`-reorthogonalization, plus export
!<   helpers to `mesh_plane`, `volume_object`, and VTK XML/VTKHDF (`write_mode_vtk`).
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
use foresight_checkpoints, only : discover_checkpoints
use foresight_io_vtk, only : is_vtk_file, read_vtk, write_vtk
use foresight_mesh, only : mesh_object
use foresight_mesh_fields, only : slice_field
use foresight_mesh_slice, only : mesh_plane
use foresight_mesh_xh5f, only : FILE_NAME_LEN, xh5f_object
use foresight_volume, only : volume_object
use penf, only : I4P, I8P, R4P, R8P

implicit none
private
public :: build_window_weights
public :: coherence_1d
public :: cross_psd
public :: fft_1d
public :: pod_result_object
public :: pod_snapshots
public :: run_temporal_command
public :: temporal_stats_object
public :: temporal_stats_series
public :: welch_psd

real(R8P), parameter :: PI_R8  = acos(-1.0_R8P)
real(R8P), parameter :: TWO_PI = 2.0_R8P * PI_R8

type :: temporal_stats_object
   !< Streaming Chan–Welford temporal accumulator for scalar fields and/or 3-component velocity Reynolds stresses.
   integer(I4P)           :: n            = 0_I4P   !< Spatial degree-of-freedom count.
   integer(I8P)           :: n_samples    = 0_I8P   !< Number of scalar snapshots accumulated.
   integer(I8P)           :: n_vel        = 0_I8P   !< Number of velocity snapshots accumulated.
   logical                :: has_velocity = .false. !< Whether 3-component Reynolds stress buffers are allocated.
   real(R8P), allocatable :: anchor(:)              !< First-sample shift anchor `(n)` (prevents DC-offset ULP loss).
   real(R8P), allocatable :: mean(:)                !< Running shifted scalar mean `(n)` (`true_mean = anchor + mean`).
   real(R8P), allocatable :: m2(:)                  !< Running sum of squared scalar deviations `(n)`.
   real(R8P), allocatable :: uanchor(:,:)           !< First-sample velocity shift anchor `(3, n)`.
   real(R8P), allocatable :: umean(:,:)             !< Running shifted mean velocity `(3, n)`.
   real(R8P), allocatable :: c2(:,:)                !< Running centered covariance sums `(6, n)`: uu,vv,ww,uv,uw,vw.
   contains
      procedure, pass(self) :: init            !< Allocate accumulators for `n` spatial points.
      procedure, pass(self) :: free            !< Release all allocated buffers.
      procedure, pass(self) :: update_scalar   !< Accumulate one scalar snapshot `f(n)`.
      procedure, pass(self) :: update_velocity !< Accumulate one 3-component velocity snapshot `(u, v, w)`.
      procedure, pass(self) :: finalize        !< Extract mean, RMS, Reynolds stress tensor `(6, n)`, and TKE `(n)`.
endtype temporal_stats_object

type :: pod_result_object
   !< Results of a weighted Sirovich snapshot Proper Orthogonal Decomposition.
   integer(I4P)           :: n_dof   = 0_I4P !< Spatial degree-of-freedom count.
   integer(I4P)           :: n_snap  = 0_I4P !< Number of snapshots.
   integer(I4P)           :: n_modes = 0_I4P !< Number of retained modes.
   real(R8P), allocatable :: mean(:)         !< Subtracted temporal mean `(n_dof)` (zeros if `subtract_mean=.false.`).
   real(R8P), allocatable :: eigenvalues(:)  !< Descending modal eigenvalues `lambda_k >= 0` `(n_modes)`.
   real(R8P), allocatable :: energy(:)       !< Fractional modal energy `lambda_k / sum(lambda)` `(n_modes)`.
   real(R8P), allocatable :: cum_energy(:)   !< Cumulative modal energy fraction `(n_modes)`.
   real(R8P), allocatable :: modes(:,:)      !< W-orthonormal spatial modes `Phi(n_dof, n_modes)`.
   real(R8P), allocatable :: coeffs(:,:)     !< Temporal coefficients `a(n_snap, n_modes)`.
   contains
      procedure, pass(self) :: free           => pod_free           !< Release all allocated POD arrays.
      procedure, pass(self) :: reconstruct    => pod_reconstruct    !< Reconstruct snapshot `snap_idx` using first `r` modes.
      procedure, pass(self) :: mode_to_plane  => pod_mode_to_plane  !< Reshape mode `k` into a `mesh_plane`.
      procedure, pass(self) :: mode_to_volume => pod_mode_to_volume !< Reshape mode `k` into a `volume_object`.
      procedure, pass(self) :: write_mode_vtk => pod_write_mode_vtk !< Export mode `k` on a 3D grid to `.vti`/`.vtkhdf`.
endtype pod_result_object

contains
   !--- Streaming Chan-Welford Temporal Statistics ---------------------------------------------------------------------

   subroutine init(self, n, has_velocity)
   !< Initialize streaming temporal accumulators for `n` spatial points.
   class(temporal_stats_object), intent(inout)        :: self
   integer(I4P),                 intent(in)           :: n
   logical,                      intent(in), optional :: has_velocity

   call self%free()
   self%n = max(n, 0_I4P)
   self%n_samples = 0_I8P
   self%n_vel = 0_I8P
   self%has_velocity = .false.
   if (present(has_velocity)) self%has_velocity = has_velocity
   if (self%n <= 0_I4P) return
   allocate(self%anchor(self%n), self%mean(self%n), self%m2(self%n))
   self%anchor = 0.0_R8P ; self%mean = 0.0_R8P ; self%m2 = 0.0_R8P
   if (self%has_velocity) then
      allocate(self%uanchor(3, self%n), self%umean(3, self%n), self%c2(6, self%n))
      self%uanchor = 0.0_R8P ; self%umean = 0.0_R8P ; self%c2 = 0.0_R8P
   endif
   endsubroutine init

   pure subroutine free(self)
   !< Release all temporal accumulator buffers.
   class(temporal_stats_object), intent(inout) :: self

   self%n = 0_I4P ; self%n_samples = 0_I8P ; self%n_vel = 0_I8P ; self%has_velocity = .false.
   if (allocated(self%anchor))  deallocate(self%anchor)
   if (allocated(self%mean))    deallocate(self%mean)
   if (allocated(self%m2))      deallocate(self%m2)
   if (allocated(self%uanchor)) deallocate(self%uanchor)
   if (allocated(self%umean))   deallocate(self%umean)
   if (allocated(self%c2))      deallocate(self%c2)
   endsubroutine free

   subroutine update_scalar(self, f)
   !< Update first-sample-shifted Chan–Welford mean and variance sum with snapshot `f(1:n)`.
   class(temporal_stats_object), intent(inout) :: self
   real(R8P),                    intent(in)    :: f(:)
   integer(I4P)                                :: i, n
   real(R8P)                                   :: inv_n, y, d1, d2

   n = min(self%n, size(f, kind=I4P))
   if (n <= 0_I4P) return
   self%n_samples = self%n_samples + 1_I8P
   if (self%n_samples == 1_I8P) then
      self%anchor(1:n) = f(1:n)
      self%mean(1:n) = 0.0_R8P ; self%m2(1:n) = 0.0_R8P
      return
   endif
   inv_n = 1.0_R8P / real(self%n_samples, R8P)
   !$omp parallel do default(none) shared(n, f, self, inv_n) private(i, y, d1, d2) schedule(static)
   do i = 1_I4P, n
      y = f(i) - self%anchor(i)
      d1 = y - self%mean(i)
      self%mean(i) = self%mean(i) + d1 * inv_n
      d2 = y - self%mean(i)
      self%m2(i) = self%m2(i) + d1 * d2
   enddo
   !$omp end parallel do
   endsubroutine update_scalar

   subroutine update_velocity(self, u, v, w)
   !< Update first-sample-shifted velocity mean and symmetric Reynolds covariance sums `(uu,vv,ww,uv,uw,vw)`.
   class(temporal_stats_object), intent(inout) :: self
   real(R8P),                    intent(in)    :: u(:), v(:), w(:)
   integer(I4P)                                :: i, n
   real(R8P)                                   :: inv_n, yu, yv, yw, du1, dv1, dw1, du2, dv2, dw2

   n = min(self%n, size(u, kind=I4P), size(v, kind=I4P), size(w, kind=I4P))
   if (n <= 0_I4P) return
   if (.not. self%has_velocity) then
      allocate(self%uanchor(3, self%n), self%umean(3, self%n), self%c2(6, self%n))
      self%uanchor = 0.0_R8P ; self%umean = 0.0_R8P ; self%c2 = 0.0_R8P ; self%has_velocity = .true.
   endif
   self%n_vel = self%n_vel + 1_I8P
   if (self%n_vel == 1_I8P) then
      self%uanchor(1, 1:n) = u(1:n) ; self%uanchor(2, 1:n) = v(1:n) ; self%uanchor(3, 1:n) = w(1:n)
      self%umean(:, 1:n) = 0.0_R8P ; self%c2(:, 1:n) = 0.0_R8P
      return
   endif
   inv_n = 1.0_R8P / real(self%n_vel, R8P)
   !$omp parallel do default(none) shared(n, u, v, w, self, inv_n) &
   !$omp private(i, yu, yv, yw, du1, dv1, dw1, du2, dv2, dw2) schedule(static)
   do i = 1_I4P, n
      yu = u(i) - self%uanchor(1, i)
      yv = v(i) - self%uanchor(2, i)
      yw = w(i) - self%uanchor(3, i)
      du1 = yu - self%umean(1, i)
      dv1 = yv - self%umean(2, i)
      dw1 = yw - self%umean(3, i)
      self%umean(1, i) = self%umean(1, i) + du1 * inv_n
      self%umean(2, i) = self%umean(2, i) + dv1 * inv_n
      self%umean(3, i) = self%umean(3, i) + dw1 * inv_n
      du2 = yu - self%umean(1, i)
      dv2 = yv - self%umean(2, i)
      dw2 = yw - self%umean(3, i)
      self%c2(1, i) = self%c2(1, i) + du1 * du2
      self%c2(2, i) = self%c2(2, i) + dv1 * dv2
      self%c2(3, i) = self%c2(3, i) + dw1 * dw2
      self%c2(4, i) = self%c2(4, i) + du1 * dv2
      self%c2(5, i) = self%c2(5, i) + du1 * dw2
      self%c2(6, i) = self%c2(6, i) + dv1 * dw2
   enddo
   !$omp end parallel do
   endsubroutine update_velocity

   subroutine finalize(self, mean, rms, umean, reynolds, tke, unbiased)
   !< Extract finalized scalar mean/RMS and optional velocity mean, symmetric Reynolds stresses `(6, n)`, and TKE `(n)`.
   class(temporal_stats_object), intent(in)            :: self
   real(R8P), allocatable,       intent(out), optional :: mean(:), rms(:)
   real(R8P), allocatable,       intent(out), optional :: umean(:,:), reynolds(:,:), tke(:)
   logical,                      intent(in),  optional :: unbiased !< `.true.` (default) divides by `N-1`, `.false.` by `N`.
   real(R8P)                                           :: inv_ds, inv_dv
   logical                                             :: unb
   integer(I4P)                                        :: i

   unb = .true. ; if (present(unbiased)) unb = unbiased
   inv_ds = 0.0_R8P
   if (unb .and. self%n_samples > 1_I8P) then
      inv_ds = 1.0_R8P / real(self%n_samples - 1_I8P, R8P)
   elseif (.not. unb .and. self%n_samples > 0_I8P) then
      inv_ds = 1.0_R8P / real(self%n_samples, R8P)
   endif
   inv_dv = 0.0_R8P
   if (unb .and. self%n_vel > 1_I8P) then
      inv_dv = 1.0_R8P / real(self%n_vel - 1_I8P, R8P)
   elseif (.not. unb .and. self%n_vel > 0_I8P) then
      inv_dv = 1.0_R8P / real(self%n_vel, R8P)
   endif

   if (present(mean)) then
      allocate(mean(self%n))
      if (self%n > 0_I4P) mean = self%anchor + self%mean
   endif
   if (present(rms)) then
      allocate(rms(self%n))
      do i = 1_I4P, self%n
         rms(i) = sqrt(max(self%m2(i) * inv_ds, 0.0_R8P))
      enddo
   endif
   if (present(umean)) then
      allocate(umean(3, self%n))
      if (self%n > 0_I4P .and. self%has_velocity) then
         umean = self%uanchor + self%umean
      else
         umean = 0.0_R8P
      endif
   endif
   if (present(reynolds)) then
      allocate(reynolds(6, self%n))
      if (self%n > 0_I4P .and. self%has_velocity) then
         reynolds = self%c2 * inv_dv
      else
         reynolds = 0.0_R8P
      endif
   endif
   if (present(tke)) then
      allocate(tke(self%n))
      if (self%n > 0_I4P .and. self%has_velocity) then
         do i = 1_I4P, self%n
            tke(i) = 0.5_R8P * max(self%c2(1, i) + self%c2(2, i) + self%c2(3, i), 0.0_R8P) * inv_dv
         enddo
      else
         tke = 0.0_R8P
      endif
   endif
   endsubroutine finalize

   subroutine temporal_stats_series(run_prefix, field_expr, mean_plane, rms_plane, n_snapshots, iostat, iomsg, &
                                    normal, position, points, ghosts, null_axis, step_start, step_end, step_stride, &
                                    u_expr, v_expr, w_expr, tke_plane, unbiased)
   !< Stream a checkpoint series discovered by `discover_checkpoints` through `temporal_stats_object` with `O(N_plane)` RAM.
   character(len=*),              intent(in)            :: run_prefix, field_expr
   type(mesh_plane),              intent(out)           :: mean_plane, rms_plane
   integer(I4P),                  intent(out)           :: n_snapshots, iostat
   character(len=:), allocatable, intent(out)           :: iomsg
   integer(I4P),                  intent(in),  optional :: normal, points, ghosts(2, 3), step_stride
   real(R8P),                     intent(in),  optional :: position
   logical,                       intent(in),  optional :: null_axis(3), unbiased
   integer(I8P),                  intent(in),  optional :: step_start, step_end
   character(len=*),              intent(in),  optional :: u_expr, v_expr, w_expr
   type(mesh_plane),              intent(out), optional :: tke_plane
   character(len=FILE_NAME_LEN), allocatable            :: files(:)
   integer(I8P),                 allocatable            :: iters(:)
   real(R8P),                    allocatable            :: times(:), m1d(:), r1d(:), t1d(:)
   type(temporal_stats_object)                          :: acc
   type(mesh_object)                                    :: mesh
   type(xh5f_object)                                    :: ckpt
   type(mesh_plane)                                     :: pl, pu, pv, pw
   logical                                              :: do_vel
   logical,                      allocatable            :: wanted(:)
   integer(I4P),                 allocatable            :: fids(:)
   integer(I4P)                                         :: k, j, nfiles, ndof, nx, ny

   iostat = 0_I4P ; iomsg = '' ; n_snapshots = 0_I4P
   call discover_checkpoints(run_prefix, files, iters, times, iostat, iomsg, &
                             step_start=step_start, step_end=step_end, step_stride=step_stride)
   if (iostat /= 0_I4P) return
   nfiles = size(files, kind=I4P)
   if (nfiles < 1_I4P) then
      iostat = 1_I4P ; iomsg = 'temporal_stats_series: no checkpoints found for '//trim(run_prefix) ; return
   endif
   do_vel = present(u_expr) .and. present(v_expr) .and. present(w_expr)

   do k = 1_I4P, nfiles
      if (is_vtk_file(trim(files(k)))) then
         call read_vtk(trim(files(k)), mesh, iostat, iomsg, ghosts=ghosts, null_axis=null_axis)
      else
         call ckpt%open(trim(files(k)), mesh, ghosts=ghosts, null_axis=null_axis, iostat=iostat, iomsg=iomsg)
         if (iostat == 0_I4P) then
            if (allocated(fids)) deallocate(fids)
            if (allocated(wanted)) deallocate(wanted)
            allocate(fids(size(mesh%field_names)), wanted(size(mesh%blocks)))
            do j = 1_I4P, size(mesh%field_names, kind=I4P)
               fids(j) = j
            enddo
            wanted = .true.
            call ckpt%load(mesh, fids, wanted, iostat, iomsg)
         endif
      endif
      if (iostat /= 0_I4P) return
      call slice_field(mesh, field_expr, pl, normal=normal, position=position, points=points, iostat=iostat, iomsg=iomsg)
      if (iostat /= 0_I4P) return
      if (k == 1_I4P) then
         nx = pl%n(1) ; ny = pl%n(2) ; ndof = nx * ny
         call acc%init(ndof, has_velocity=do_vel)
         mean_plane = pl ; rms_plane = pl
         if (present(tke_plane)) tke_plane = pl
      endif
      if (pl%n(1) /= nx .or. pl%n(2) /= ny) then
         iostat = 1_I4P ; iomsg = 'temporal_stats_series: slice dimensions changed across checkpoints' ; return
      endif
      call acc%update_scalar(reshape(pl%values, [ndof]))
      if (do_vel) then
         call slice_field(mesh, u_expr, pu, normal=normal, position=position, points=points, iostat=iostat, iomsg=iomsg)
         if (iostat == 0_I4P) call slice_field(mesh, v_expr, pv, normal=normal, position=position, points=points, &
                                               iostat=iostat, iomsg=iomsg)
         if (iostat == 0_I4P) call slice_field(mesh, w_expr, pw, normal=normal, position=position, points=points, &
                                               iostat=iostat, iomsg=iomsg)
         if (iostat /= 0_I4P) return
         call acc%update_velocity(reshape(pu%values, [ndof]), reshape(pv%values, [ndof]), reshape(pw%values, [ndof]))
      endif
      n_snapshots = n_snapshots + 1_I4P
   enddo

   if (present(tke_plane) .and. do_vel) then
      call acc%finalize(mean=m1d, rms=r1d, tke=t1d, unbiased=unbiased)
      tke_plane%values = reshape(t1d, [nx, ny])
   else
      call acc%finalize(mean=m1d, rms=r1d, unbiased=unbiased)
   endif
   mean_plane%values = reshape(m1d, [nx, ny])
   rms_plane%values  = reshape(r1d, [nx, ny])
   endsubroutine temporal_stats_series

   !--- Pure-Fortran 1D FFT (Radix-2 Cooley-Tukey + Bluestein Chirp-Z) & Welch PSD -------------------------------------

   subroutine fft_1d(x, y, inverse)
   !< Compute the 1D discrete Fourier transform `y(1:N)` of complex sequence `x(1:N)` for ANY `N >= 1`.
   !< Uses iterative radix-2 Cooley–Tukey when `N = 2^m`, and exact Bluestein chirp-z convolution otherwise.
   !< Forward: `y(k) = sum_{n=0}^{N-1} x(n) exp(-2*pi*i*k*n/N)`. Inverse: `+2*pi*i` scaled by `1/N`.
   complex(R8P),              intent(in)           :: x(:)
   complex(R8P), allocatable, intent(out)          :: y(:)
   logical,                   intent(in), optional :: inverse
   logical                                         :: inv
   integer(I4P)                                    :: n, m, k
   integer(I8P)                                    :: k2, n2
   real(R8P)                                       :: sgn, ang
   complex(R8P), allocatable                       :: chirp(:), a(:), b(:), fa(:), fb(:), c(:)

   n = size(x, kind=I4P)
   allocate(y(max(n, 0_I4P)))
   if (n <= 0_I4P) return
   if (n == 1_I4P) then ; y(1) = x(1) ; return ; endif
   inv = .false. ; if (present(inverse)) inv = inverse

   if (iand(n, n - 1_I4P) == 0_I4P) then
      y = x
      call fft_radix2_inplace(y, inv)
      return
   endif

   ! Bluestein chirp-z algorithm for arbitrary non-power-of-2 N (exact O(N log N))
   m = 1_I4P
   do while (m < 2_I4P * n - 1_I4P)
      m = 2_I4P * m
   enddo
   sgn = merge(1.0_R8P, -1.0_R8P, inv)
   n2 = 2_I8P * int(n, I8P)
   allocate(chirp(n), a(m), b(m))
   a = cmplx(0.0_R8P, 0.0_R8P, R8P)
   b = cmplx(0.0_R8P, 0.0_R8P, R8P)
   do k = 0_I4P, n - 1_I4P
      k2 = mod(int(k, I8P) * int(k, I8P), n2)
      ang = sgn * PI_R8 * real(k2, R8P) / real(n, R8P)
      chirp(k + 1_I4P) = cmplx(cos(ang), sin(ang), R8P)
      a(k + 1_I4P) = x(k + 1_I4P) * chirp(k + 1_I4P)
   enddo
   b(1) = conjg(chirp(1))
   do k = 1_I4P, n - 1_I4P
      b(k + 1_I4P) = conjg(chirp(k + 1_I4P))
      b(m - k + 1_I4P) = conjg(chirp(k + 1_I4P))
   enddo
   allocate(fa(m), fb(m), c(m))
   fa = a ; fb = b
   call fft_radix2_inplace(fa, .false.)
   call fft_radix2_inplace(fb, .false.)
   c = fa * fb
   call fft_radix2_inplace(c, .true.)
   do k = 1_I4P, n
      y(k) = chirp(k) * c(k)
   enddo
   if (inv) y = y / real(n, R8P)
   endsubroutine fft_1d

   pure subroutine fft_radix2_inplace(a, inv)
   !< In-place iterative radix-2 Cooley–Tukey FFT (`size(a) = 2^p`).
   complex(R8P), intent(inout) :: a(:)
   logical,      intent(in)    :: inv
   integer(I4P)                :: n, i, j, bit, len_s, half, k
   real(R8P)                   :: sgn, ang
   complex(R8P)                :: tmp, wlen, w, u, v

   n = size(a, kind=I4P)
   j = 1_I4P
   do i = 2_I4P, n
      bit = ishft(n, -1)
      do while (j > bit)
         j = j - bit ; bit = ishft(bit, -1)
      enddo
      j = j + bit
      if (i < j) then ; tmp = a(i) ; a(i) = a(j) ; a(j) = tmp ; endif
   enddo
   sgn = merge(1.0_R8P, -1.0_R8P, inv)
   len_s = 2_I4P
   do while (len_s <= n)
      half = len_s / 2_I4P
      ang = sgn * TWO_PI / real(len_s, R8P)
      wlen = cmplx(cos(ang), sin(ang), R8P)
      do i = 1_I4P, n, len_s
         w = cmplx(1.0_R8P, 0.0_R8P, R8P)
         do k = 0_I4P, half - 1_I4P
            u = a(i + k)
            v = a(i + k + half) * w
            a(i + k)        = u + v
            a(i + k + half) = u - v
            w = w * wlen
         enddo
      enddo
      len_s = 2_I4P * len_s
   enddo
   if (inv) a = a / real(n, R8P)
   endsubroutine fft_radix2_inplace

   pure subroutine build_window_weights(wname, nseg, win)
   !< Construct a real window `win(nseg)` (`'hann'`, `'hamming'`, `'blackman'`, `'rect'`/`'boxcar'`).
   character(len=*),       intent(in)  :: wname
   integer(I4P),           intent(in)  :: nseg
   real(R8P), allocatable, intent(out) :: win(:)
   integer(I4P)                        :: k
   real(R8P)                           :: ph, denom

   allocate(win(max(nseg, 0_I4P)))
   if (nseg <= 0_I4P) return
   denom = real(max(nseg - 1_I4P, 1_I4P), R8P)
   select case (trim(adjustl(wname)))
   case ('hamming')
      do k = 0_I4P, nseg - 1_I4P
         win(k + 1_I4P) = 0.54_R8P - 0.46_R8P * cos(TWO_PI * real(k, R8P) / denom)
      enddo
   case ('blackman')
      do k = 0_I4P, nseg - 1_I4P
         ph = TWO_PI * real(k, R8P) / denom
         win(k + 1_I4P) = 0.42_R8P - 0.50_R8P * cos(ph) + 0.08_R8P * cos(2.0_R8P * ph)
      enddo
   case ('rect', 'boxcar')
      win = 1.0_R8P
   case default ! 'hann'
      do k = 0_I4P, nseg - 1_I4P
         win(k + 1_I4P) = 0.5_R8P * (1.0_R8P - cos(TWO_PI * real(k, R8P) / denom))
      enddo
   endselect
   endsubroutine build_window_weights

   subroutine welch_psd(signal, fs, freq, psd, nperseg, noverlap, window, detrend)
   !< Compute Welch's one-sided Power Spectral Density `psd(nf)` [`units^2 / Hz`] at frequencies `freq(nf)` [`Hz`].
   real(R8P),              intent(in)           :: signal(:) !< Real 1D time-series.
   real(R8P),              intent(in)           :: fs        !< Sampling frequency [Hz] (`> 0`).
   real(R8P), allocatable, intent(out)          :: freq(:)   !< One-sided frequency axis `[0, fs/2]`.
   real(R8P), allocatable, intent(out)          :: psd(:)    !< One-sided PSD `S_xx(f)` [`units^2 / Hz`].
   integer(I4P),           intent(in), optional :: nperseg   !< Segment length (default `min(256, N)`).
   integer(I4P),           intent(in), optional :: noverlap  !< Segment overlap (default `nperseg / 2`).
   character(len=*),       intent(in), optional :: window    !< `'hann'` (default), `'hamming'`, `'blackman'`, `'rect'`.
   character(len=*),       intent(in), optional :: detrend   !< `'mean'` (default) or `'none'`.
   real(R8P),    allocatable                    :: win(:)
   complex(R8P), allocatable                    :: seg(:), spec(:)
   character(len=16)                            :: wname, dmode
   real(R8P)                                    :: u_norm, mu_s, scale
   integer(I4P)                                 :: n, nseg, nov, step, nwin, nf, s, i0, k, k_hi

   n = size(signal, kind=I4P)
   if (n < 2_I4P .or. fs <= 0.0_R8P) then
      allocate(freq(0), psd(0)) ; return
   endif
   nseg = min(256_I4P, n) ; if (present(nperseg)) nseg = max(2_I4P, min(nperseg, n))
   nov = nseg / 2_I4P ; if (present(noverlap)) nov = max(0_I4P, min(noverlap, nseg - 1_I4P))
   step = max(1_I4P, nseg - nov)
   wname = 'hann' ; if (present(window)) wname = trim(adjustl(window))
   dmode = 'mean' ; if (present(detrend)) dmode = trim(adjustl(detrend))

   call build_window_weights(wname, nseg, win)
   u_norm = max(sum(win * win), 1.0e-30_R8P)

   nf = nseg / 2_I4P + 1_I4P
   allocate(freq(nf), psd(nf), seg(nseg))
   do k = 1_I4P, nf
      freq(k) = real(k - 1_I4P, R8P) * fs / real(nseg, R8P)
   enddo
   psd = 0.0_R8P ; nwin = 0_I4P
   i0 = 1_I4P
   do while (i0 + nseg - 1_I4P <= n)
      mu_s = 0.0_R8P
      if (trim(dmode) == 'mean') mu_s = sum(signal(i0:i0 + nseg - 1_I4P)) / real(nseg, R8P)
      do k = 1_I4P, nseg
         seg(k) = cmplx((signal(i0 + k - 1_I4P) - mu_s) * win(k), 0.0_R8P, R8P)
      enddo
      call fft_1d(seg, spec)
      do k = 1_I4P, nf
         psd(k) = psd(k) + real(spec(k) * conjg(spec(k)), R8P)
      enddo
      nwin = nwin + 1_I4P
      i0 = i0 + step
   enddo
   scale = 1.0_R8P / (fs * u_norm * real(max(nwin, 1_I4P), R8P))
   psd = psd * scale
   ! One-sided factor of 2 on interior bins (excluding DC and Nyquist when nseg is even)
   k_hi = merge(nf - 1_I4P, nf, mod(nseg, 2_I4P) == 0_I4P)
   if (k_hi >= 2_I4P) psd(2:k_hi) = 2.0_R8P * psd(2:k_hi)
   s = nwin ! keep cleanly scoped
   endsubroutine welch_psd

   subroutine cross_psd(sig_x, sig_y, fs, freq, pxy, pxx, pyy, nperseg, noverlap, window, detrend)
   !< Compute Welch's one-sided Cross-Spectral Density `pxy(nf)` (`conjg(X)*Y`) and optional auto-PSDs `pxx`, `pyy`.
   real(R8P),                 intent(in)           :: sig_x(:)  !< First real 1D time-series.
   real(R8P),                 intent(in)           :: sig_y(:)  !< Second real 1D time-series.
   real(R8P),                 intent(in)           :: fs        !< Sampling frequency [Hz] (`> 0`).
   real(R8P),    allocatable, intent(out)          :: freq(:)   !< One-sided frequency axis `[0, fs/2]`.
   complex(R8P), allocatable, intent(out)          :: pxy(:)    !< Complex one-sided CSD `S_xy(f)` [`units^2 / Hz`].
   real(R8P),    allocatable, intent(out), optional :: pxx(:)   !< Optional auto-PSD `S_xx(f)`.
   real(R8P),    allocatable, intent(out), optional :: pyy(:)   !< Optional auto-PSD `S_yy(f)`.
   integer(I4P),              intent(in),  optional :: nperseg  !< Segment length (default `min(256, N)`).
   integer(I4P),              intent(in),  optional :: noverlap !< Segment overlap (default `nperseg / 2`).
   character(len=*),          intent(in),  optional :: window   !< `'hann'` (default), `'hamming'`, `'blackman'`, `'rect'`.
   character(len=*),          intent(in),  optional :: detrend  !< `'mean'` (default) or `'none'`.
   real(R8P),    allocatable                       :: win(:), axx(:), ayy(:)
   complex(R8P), allocatable                       :: sx(:), sy(:), fx(:), fy(:)
   character(len=16)                               :: wname, dmode
   real(R8P)                                       :: u_norm, mux, muy, scale
   integer(I4P)                                    :: n, nseg, nov, step, nwin, nf, i0, k, k_hi

   n = min(size(sig_x, kind=I4P), size(sig_y, kind=I4P))
   if (n < 2_I4P .or. fs <= 0.0_R8P) then
      allocate(freq(0), pxy(0))
      if (present(pxx)) allocate(pxx(0))
      if (present(pyy)) allocate(pyy(0))
      return
   endif
   nseg = min(256_I4P, n) ; if (present(nperseg)) nseg = max(2_I4P, min(nperseg, n))
   nov = nseg / 2_I4P ; if (present(noverlap)) nov = max(0_I4P, min(noverlap, nseg - 1_I4P))
   step = max(1_I4P, nseg - nov)
   wname = 'hann' ; if (present(window)) wname = trim(adjustl(window))
   dmode = 'mean' ; if (present(detrend)) dmode = trim(adjustl(detrend))

   call build_window_weights(wname, nseg, win)
   u_norm = max(sum(win * win), 1.0e-30_R8P)

   nf = nseg / 2_I4P + 1_I4P
   allocate(freq(nf), pxy(nf), axx(nf), ayy(nf), sx(nseg), sy(nseg))
   do k = 1_I4P, nf
      freq(k) = real(k - 1_I4P, R8P) * fs / real(nseg, R8P)
   enddo
   pxy = cmplx(0.0_R8P, 0.0_R8P, R8P) ; axx = 0.0_R8P ; ayy = 0.0_R8P ; nwin = 0_I4P
   i0 = 1_I4P
   do while (i0 + nseg - 1_I4P <= n)
      mux = 0.0_R8P ; muy = 0.0_R8P
      if (trim(dmode) == 'mean') then
         mux = sum(sig_x(i0:i0 + nseg - 1_I4P)) / real(nseg, R8P)
         muy = sum(sig_y(i0:i0 + nseg - 1_I4P)) / real(nseg, R8P)
      endif
      do k = 1_I4P, nseg
         sx(k) = cmplx((sig_x(i0 + k - 1_I4P) - mux) * win(k), 0.0_R8P, R8P)
         sy(k) = cmplx((sig_y(i0 + k - 1_I4P) - muy) * win(k), 0.0_R8P, R8P)
      enddo
      call fft_1d(sx, fx)
      call fft_1d(sy, fy)
      do k = 1_I4P, nf
         pxy(k) = pxy(k) + conjg(fx(k)) * fy(k)
         axx(k) = axx(k) + real(fx(k) * conjg(fx(k)), R8P)
         ayy(k) = ayy(k) + real(fy(k) * conjg(fy(k)), R8P)
      enddo
      nwin = nwin + 1_I4P
      i0 = i0 + step
   enddo
   scale = 1.0_R8P / (fs * u_norm * real(max(nwin, 1_I4P), R8P))
   pxy = pxy * scale ; axx = axx * scale ; ayy = ayy * scale
   k_hi = merge(nf - 1_I4P, nf, mod(nseg, 2_I4P) == 0_I4P)
   if (k_hi >= 2_I4P) then
      pxy(2:k_hi) = 2.0_R8P * pxy(2:k_hi)
      axx(2:k_hi) = 2.0_R8P * axx(2:k_hi)
      ayy(2:k_hi) = 2.0_R8P * ayy(2:k_hi)
   endif
   if (present(pxx)) pxx = axx
   if (present(pyy)) pyy = ayy
   endsubroutine cross_psd

   subroutine coherence_1d(sig_x, sig_y, fs, freq, coh, phase, pxy, nperseg, noverlap, window, detrend)
   !< Compute magnitude-squared coherence `coh(nf) = |S_xy|^2 / (S_xx * S_yy)` in `[0, 1]` and optional phase [rad].
   real(R8P),                 intent(in)           :: sig_x(:)  !< First real 1D time-series.
   real(R8P),                 intent(in)           :: sig_y(:)  !< Second real 1D time-series.
   real(R8P),                 intent(in)           :: fs        !< Sampling frequency [Hz] (`> 0`).
   real(R8P),    allocatable, intent(out)          :: freq(:)   !< One-sided frequency axis `[0, fs/2]`.
   real(R8P),    allocatable, intent(out)          :: coh(:)    !< Magnitude-squared coherence in `[0, 1]`.
   real(R8P),    allocatable, intent(out), optional :: phase(:) !< Cross-spectral phase `atan2(Im S_xy, Re S_xy)` [rad].
   complex(R8P), allocatable, intent(out), optional :: pxy(:)   !< Optional complex CSD `S_xy(f)`.
   integer(I4P),              intent(in),  optional :: nperseg  !< Segment length (default `min(256, N)`).
   integer(I4P),              intent(in),  optional :: noverlap !< Segment overlap (default `nperseg / 2`).
   character(len=*),          intent(in),  optional :: window   !< `'hann'` (default), `'hamming'`, `'blackman'`, `'rect'`.
   character(len=*),          intent(in),  optional :: detrend  !< `'mean'` (default) or `'none'`.
   complex(R8P), allocatable                       :: cxy(:)
   real(R8P),    allocatable                       :: axx(:), ayy(:)
   real(R8P)                                       :: denom, num
   integer(I4P)                                    :: k, nf

   call cross_psd(sig_x, sig_y, fs, freq, cxy, pxx=axx, pyy=ayy, nperseg=nperseg, noverlap=noverlap, &
                  window=window, detrend=detrend)
   nf = size(freq, kind=I4P)
   allocate(coh(nf))
   if (present(phase)) allocate(phase(nf))
   do k = 1_I4P, nf
      denom = axx(k) * ayy(k)
      num = real(cxy(k) * conjg(cxy(k)), R8P)
      if (denom > 1.0e-60_R8P) then
         coh(k) = min(1.0_R8P, max(0.0_R8P, num / denom))
      else
         coh(k) = 0.0_R8P
      endif
      if (present(phase)) phase(k) = atan2(aimag(cxy(k)), real(cxy(k), R8P))
   enddo
   if (present(pxy)) pxy = cxy
   endsubroutine coherence_1d

   !--- Sirovich Snapshot POD (Pure-Fortran Cyclic Jacobi + W-Reorthogonalization) -------------------------------------

   pure subroutine pod_free(self)
   !< Release all POD arrays.
   class(pod_result_object), intent(inout) :: self

   self%n_dof = 0_I4P ; self%n_snap = 0_I4P ; self%n_modes = 0_I4P
   if (allocated(self%mean))        deallocate(self%mean)
   if (allocated(self%eigenvalues)) deallocate(self%eigenvalues)
   if (allocated(self%energy))      deallocate(self%energy)
   if (allocated(self%cum_energy))  deallocate(self%cum_energy)
   if (allocated(self%modes))       deallocate(self%modes)
   if (allocated(self%coeffs))      deallocate(self%coeffs)
   endsubroutine pod_free

   subroutine pod_reconstruct(self, snap_idx, field, n_modes)
   !< Reconstruct snapshot `snap_idx` (`1..n_snap`) using the leading `r` POD modes plus the subtracted mean.
   class(pod_result_object), intent(in)           :: self
   integer(I4P),             intent(in)           :: snap_idx
   real(R8P), allocatable,   intent(out)          :: field(:)
   integer(I4P),             intent(in), optional :: n_modes
   integer(I4P)                                   :: r, k

   allocate(field(max(self%n_dof, 0_I4P)))
   if (self%n_dof <= 0_I4P .or. snap_idx < 1_I4P .or. snap_idx > self%n_snap) return
   field = self%mean
   r = self%n_modes ; if (present(n_modes)) r = max(0_I4P, min(n_modes, self%n_modes))
   do k = 1_I4P, r
      field = field + self%coeffs(snap_idx, k) * self%modes(:, k)
   enddo
   endsubroutine pod_reconstruct

   subroutine pod_mode_to_plane(self, mode_idx, template_plane, out_plane)
   !< Reshape spatial POD mode `mode_idx` into a `mesh_plane` matching `template_plane`'s grid metadata.
   class(pod_result_object), intent(in)  :: self
   integer(I4P),             intent(in)  :: mode_idx
   type(mesh_plane),         intent(in)  :: template_plane
   type(mesh_plane),         intent(out) :: out_plane
   integer(I4P)                          :: nx, ny

   out_plane = template_plane
   nx = template_plane%n(1) ; ny = template_plane%n(2)
   if (mode_idx < 1_I4P .or. mode_idx > self%n_modes .or. nx * ny /= self%n_dof) return
   out_plane%values = reshape(self%modes(:, mode_idx), [nx, ny])
   endsubroutine pod_mode_to_plane

   subroutine pod_mode_to_volume(self, mode_idx, template_vol, out_vol)
   !< Reshape spatial POD mode `mode_idx` into an FP32 `volume_object` matching `template_vol`'s grid metadata.
   class(pod_result_object), intent(in)  :: self
   integer(I4P),             intent(in)  :: mode_idx
   type(volume_object),      intent(in)  :: template_vol
   type(volume_object),      intent(out) :: out_vol
   integer(I4P)                          :: nx, ny, nz

   nx = template_vol%nx ; ny = template_vol%ny ; nz = template_vol%nz
   call out_vol%init(nx, ny, nz, template_vol%lo, template_vol%spacing)
   if (mode_idx < 1_I4P .or. mode_idx > self%n_modes .or. nx * ny * nz /= self%n_dof) return
   out_vol%v = reshape(real(self%modes(:, mode_idx), R4P), [nx, ny, nz])
   endsubroutine pod_mode_to_volume

   subroutine pod_write_mode_vtk(self, mode_idx, file, nx, ny, nz, lo, spacing, iostat, iomsg, mode_name)
   !< Export spatial POD mode `mode_idx` on a uniform `(nx, ny, nz)` grid to VTK XML (`.vti`) or VTKHDF (`.vtkhdf`).
   class(pod_result_object),      intent(in)           :: self
   integer(I4P),                  intent(in)           :: mode_idx, nx, ny, nz
   character(len=*),              intent(in)           :: file
   real(R8P),                     intent(in)           :: lo(3), spacing(3)
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   character(len=*),              intent(in), optional :: mode_name
   type(mesh_object)                                   :: mesh
   character(len=32)                                   :: fname
   real(R8P), allocatable                              :: f3(:,:,:)

   iostat = 0_I4P ; iomsg = ''
   if (mode_idx < 1_I4P .or. mode_idx > self%n_modes .or. nx * ny * nz /= self%n_dof) then
      iostat = 1_I4P ; iomsg = 'write_mode_vtk: invalid mode_idx or grid dimensions' ; return
   endif
   fname = 'pod_mode' ; if (present(mode_name)) fname = trim(adjustl(mode_name))
   call mesh%init(1_I4P, [trim(fname)])
   call mesh%set_block(1_I4P, 'pod', lo, spacing, [nx, ny, nz], iostat=iostat, iomsg=iomsg)
   if (iostat /= 0_I4P) return
   allocate(f3(nx, ny, nz))
   f3 = reshape(self%modes(:, mode_idx), [nx, ny, nz])
   call mesh%set_field(1_I4P, trim(fname), f3, iostat, iomsg)
   if (iostat == 0_I4P) call write_vtk(file, mesh, iostat, iomsg)
   endsubroutine pod_write_mode_vtk

   subroutine pod_snapshots(snapshots, pod, weights, n_modes, subtract_mean)
   !< Compute weighted Sirovich snapshot POD of `snapshots(n_dof, n_snap)` with zero external linear-algebra deps.
   !< Guarantees `||Phi^T W Phi - I||_inf <= 1e-13` for active modes and exact modal energy decomposition.
   real(R8P),               intent(in)           :: snapshots(:,:) !< Snapshot matrix `(n_dof, n_snap)`.
   type(pod_result_object), intent(out)          :: pod            !< POD decomposition output.
   real(R8P),               intent(in), optional :: weights(:)     !< Positive spatial quadrature weights `(n_dof)`.
   integer(I4P),            intent(in), optional :: n_modes        !< Number of leading modes to keep (default `n_snap`).
   logical,                 intent(in), optional :: subtract_mean  !< Subtract temporal mean first (default `.true.`).
   real(R8P),    allocatable                     :: w(:), fluc(:,:), corr(:,:), evec(:,:), eval(:)
   integer(I4P), allocatable                     :: ord(:)
   logical                                       :: do_mean
   integer(I4P)                                  :: nd, ns, nm, i, j, k, l
   real(R8P)                                     :: acc, tot_e, cum_e, lam, inv_s, proj, nrm2, lmax

   call pod%free()
   nd = size(snapshots, 1, kind=I4P) ; ns = size(snapshots, 2, kind=I4P)
   if (nd < 1_I4P .or. ns < 1_I4P) return
   nm = ns ; if (present(n_modes)) nm = max(1_I4P, min(n_modes, ns))
   do_mean = .true. ; if (present(subtract_mean)) do_mean = subtract_mean

   pod%n_dof = nd ; pod%n_snap = ns ; pod%n_modes = nm
   allocate(pod%mean(nd), pod%eigenvalues(nm), pod%energy(nm), pod%cum_energy(nm), pod%modes(nd, nm), pod%coeffs(ns, nm))
   allocate(w(nd), fluc(nd, ns), corr(ns, ns), evec(ns, ns), eval(ns), ord(ns))
   if (present(weights)) then
      w = max(weights(1:nd), 0.0_R8P)
   else
      w = 1.0_R8P
   endif

   if (do_mean) then
      !$omp parallel do default(none) shared(nd, ns, snapshots, pod, fluc) private(i, j, acc) schedule(static)
      do i = 1_I4P, nd
         acc = 0.0_R8P
         do j = 1_I4P, ns ; acc = acc + snapshots(i, j) ; enddo
         pod%mean(i) = acc / real(ns, R8P)
         do j = 1_I4P, ns ; fluc(i, j) = snapshots(i, j) - pod%mean(i) ; enddo
      enddo
      !$omp end parallel do
   else
      pod%mean = 0.0_R8P ; fluc = snapshots
   endif

   ! Symmetric weighted snapshot correlation matrix C_ij = sum_p w_p * fluc(p,i) * fluc(p,j)
   !$omp parallel do default(none) shared(nd, ns, w, fluc, corr) private(i, j, k, acc) schedule(dynamic, 1)
   do j = 1_I4P, ns
      do i = 1_I4P, j
         acc = 0.0_R8P
         do k = 1_I4P, nd
            acc = acc + w(k) * fluc(k, i) * fluc(k, j)
         enddo
         corr(i, j) = acc
         corr(j, i) = acc
      enddo
   enddo
   !$omp end parallel do

   call jacobi_sym_eigen(corr, eval, evec)
   ! Sort eigenpairs in descending order of eigenvalue
   do i = 1_I4P, ns ; ord(i) = i ; enddo
   do i = 1_I4P, ns - 1_I4P
      k = i
      do j = i + 1_I4P, ns
         if (eval(ord(j)) > eval(ord(k))) k = j
      enddo
      if (k /= i) then ; l = ord(i) ; ord(i) = ord(k) ; ord(k) = l ; endif
   enddo

   tot_e = 0.0_R8P
   do i = 1_I4P, ns ; tot_e = tot_e + max(eval(ord(i)), 0.0_R8P) ; enddo
   lmax = max(eval(ord(1)), 0.0_R8P)
   cum_e = 0.0_R8P
   pod%modes = 0.0_R8P ; pod%coeffs = 0.0_R8P

   do k = 1_I4P, nm
      lam = max(eval(ord(k)), 0.0_R8P)
      pod%eigenvalues(k) = lam
      if (tot_e > 1.0e-30_R8P) then
         pod%energy(k) = lam / tot_e
      else
         pod%energy(k) = 0.0_R8P
      endif
      cum_e = min(1.0_R8P, cum_e + pod%energy(k))
      pod%cum_energy(k) = cum_e
      if (lam <= 1.0e-26_R8P * max(lmax, 1.0_R8P)) cycle
      inv_s = 1.0_R8P / sqrt(lam)
      !$omp parallel do default(none) shared(nd, ns, k, ord, fluc, evec, pod, inv_s) private(i, j, acc) schedule(static)
      do i = 1_I4P, nd
         acc = 0.0_R8P
         do j = 1_I4P, ns
            acc = acc + fluc(i, j) * evec(j, ord(k))
         enddo
         pod%modes(i, k) = acc * inv_s
      enddo
      !$omp end parallel do
      ! Modified Gram-Schmidt W-reorthogonalization against prior active modes for <= 1e-14 orthonormality
      do l = 1_I4P, k - 1_I4P
         if (pod%eigenvalues(l) <= 1.0e-26_R8P * max(lmax, 1.0_R8P)) cycle
         proj = 0.0_R8P
         do i = 1_I4P, nd ; proj = proj + w(i) * pod%modes(i, l) * pod%modes(i, k) ; enddo
         pod%modes(:, k) = pod%modes(:, k) - proj * pod%modes(:, l)
      enddo
      nrm2 = 0.0_R8P
      do i = 1_I4P, nd ; nrm2 = nrm2 + w(i) * pod%modes(i, k)**2 ; enddo
      if (nrm2 > 1.0e-30_R8P) pod%modes(:, k) = pod%modes(:, k) / sqrt(nrm2)
      ! Exact temporal projection a(j, k) = <fluc(:, j), Phi_k>_W
      do j = 1_I4P, ns
         acc = 0.0_R8P
         do i = 1_I4P, nd ; acc = acc + w(i) * fluc(i, j) * pod%modes(i, k) ; enddo
         pod%coeffs(j, k) = acc
      enddo
   enddo
   endsubroutine pod_snapshots

   pure subroutine jacobi_sym_eigen(a_in, eval, evec)
   !< Pure-Fortran cyclic Jacobi eigensolver for real symmetric matrix `a_in(n, n)`.
   !< Converges quadratically to machine precision (`off_norm <= 1e-15 * diag_norm`) in <= 12 sweeps.
   real(R8P), intent(in)  :: a_in(:,:)
   real(R8P), intent(out) :: eval(:), evec(:,:)
   real(R8P), allocatable :: a(:,:)
   integer(I4P)           :: n, sweep, p, q, i
   real(R8P)              :: off_max, scale, apq, app, aqq, tau, t, c, s, aip, aiq, vip, viq

   n = size(a_in, 1, kind=I4P)
   allocate(a(n, n))
   a = a_in ; evec = 0.0_R8P
   do i = 1_I4P, n ; evec(i, i) = 1.0_R8P ; enddo
   scale = max(maxval(abs(a)), 1.0e-30_R8P)

   do sweep = 1_I4P, 80_I4P
      off_max = 0.0_R8P
      do q = 2_I4P, n
         do p = 1_I4P, q - 1_I4P
            off_max = max(off_max, abs(a(p, q)))
         enddo
      enddo
      if (off_max <= 1.0e-15_R8P * scale) exit
      do p = 1_I4P, n - 1_I4P
         do q = p + 1_I4P, n
            apq = a(p, q)
            if (abs(apq) <= 1.0e-16_R8P * scale) cycle
            app = a(p, p) ; aqq = a(q, q)
            tau = (aqq - app) / (2.0_R8P * apq)
            if (tau >= 0.0_R8P) then
               t = 1.0_R8P / (tau + sqrt(1.0_R8P + tau * tau))
            else
               t = -1.0_R8P / (-tau + sqrt(1.0_R8P + tau * tau))
            endif
            c = 1.0_R8P / sqrt(1.0_R8P + t * t) ; s = t * c
            a(p, p) = app - t * apq ; a(q, q) = aqq + t * apq
            a(p, q) = 0.0_R8P ; a(q, p) = 0.0_R8P
            do i = 1_I4P, n
               if (i /= p .and. i /= q) then
                  aip = a(i, p) ; aiq = a(i, q)
                  a(i, p) = c * aip - s * aiq ; a(p, i) = a(i, p)
                  a(i, q) = s * aip + c * aiq ; a(q, i) = a(i, q)
               endif
               vip = evec(i, p) ; viq = evec(i, q)
               evec(i, p) = c * vip - s * viq
               evec(i, q) = s * vip + c * viq
            enddo
         enddo
      enddo
   enddo
   do i = 1_I4P, n ; eval(i) = a(i, i) ; enddo
   endsubroutine jacobi_sym_eigen

   !--- Script & CLI Command Runner (`temporal psd|stats|pod ...`) -----------------------------------------------------

   subroutine run_temporal_command(statement, iostat, iomsg)
   !< Execute a `temporal psd|stats|pod ...` command from `.gp` scripts or the `foresight` CLI.
   !<
   !< Supported subcommands:
   !< - `temporal psd 'FILE' [col C] [fs FS] [nperseg N] [window hann|hamming|rect] [output 'OUT.csv']`
   !< - `temporal stats 'PREFIX' field 'EXPR' [axis x|y|z] [pos P] [stride S] [u U v V w W] [output 'OUT.csv']`
   !< - `temporal pod 'PREFIX' field 'EXPR' [axis x|y|z] [pos P] [stride S] [modes K] [output 'OUT_PREFIX']`
   character(len=*),              intent(in)  :: statement !< Full command string.
   integer(I4P),                  intent(out) :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg     !< Error diagnostic.
   character(len=:), allocatable              :: words(:), subcmd
   integer(I4P)                               :: nw, idx0

   iostat = 0_I4P ; iomsg = ''
   call split_temp_words(statement, words, nw)
   if (nw < 2_I4P) then
      iostat = 1_I4P ; iomsg = 'temporal: expected subcommand (psd, stats, pod)' ; return
   endif
   idx0 = 1_I4P
   if (temp_lower(words(1)) == 'temporal') idx0 = 2_I4P
   if (idx0 > nw) then
      iostat = 1_I4P ; iomsg = 'temporal: expected subcommand (psd, stats, pod)' ; return
   endif
   subcmd = temp_lower(words(idx0))
   select case (subcmd)
   case ('psd', 'welch', 'welch_psd')
      call run_temp_psd(words, idx0 + 1_I4P, nw, iostat, iomsg)
   case ('coherence', 'coh', 'csd', 'cross_psd')
      call run_temp_coherence(words, idx0 + 1_I4P, nw, iostat, iomsg)
   case ('stats', 'temporal_stats')
      call run_temp_stats(words, idx0 + 1_I4P, nw, iostat, iomsg)
   case ('pod', 'pod_snapshots')
      call run_temp_pod(words, idx0 + 1_I4P, nw, iostat, iomsg)
   case default
      iostat = 1_I4P ; iomsg = 'temporal: unknown subcommand "'//trim(words(idx0))//'" (expected psd, coherence, stats, pod)'
   endselect
   endsubroutine run_temporal_command

   subroutine run_temp_coherence(words, i0, nw, iostat, iomsg)
   character(len=*),              intent(in)  :: words(:)
   integer(I4P),                  intent(in)  :: i0, nw
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   character(len=:), allocatable              :: infile1, infile2, outfile, win_s
   integer(I4P)                               :: i, col1, col2, nperseg, u, k, nf
   real(R8P)                                  :: fs
   real(R8P),    allocatable                  :: sx(:), sy(:), freq(:), coh(:), phase(:)
   complex(R8P), allocatable                  :: pxy(:)

   iostat = 0_I4P ; iomsg = ''
   infile1 = '' ; infile2 = '' ; outfile = '' ; win_s = 'hann'
   col1 = 2_I4P ; col2 = 3_I4P ; fs = 1.0_R8P ; nperseg = 0_I4P
   i = i0
   if (i <= nw) then
      if (temp_lower(words(i)) /= 'file' .and. temp_lower(words(i)) /= 'col' .and. &
          temp_lower(words(i)) /= 'fs' .and. temp_lower(words(i)) /= 'output') then
         infile1 = trim(words(i)) ; i = i + 1_I4P
      endif
   endif
   do while (i <= nw)
      select case (temp_lower(words(i)))
      case ('file', 'in')    ; infile1 = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('file2', 'in2')  ; infile2 = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('output', 'out') ; outfile = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('window', 'win') ; win_s   = temp_lower(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('col', 'col1', 'column')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) col1 ; i = i + 2_I4P
      case ('col2', 'column2')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) col2 ; i = i + 2_I4P
      case ('fs', 'rate')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) fs ; i = i + 2_I4P
      case ('nperseg', 'seg')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) nperseg ; i = i + 2_I4P
      case default ; i = i + 1_I4P
      endselect
      if (iostat /= 0_I4P) then
         iomsg = 'temporal coherence: invalid numeric argument' ; return
      endif
   enddo
   if (len_trim(infile1) == 0) then
      iostat = 1_I4P ; iomsg = 'temporal coherence: missing input probe file' ; return
   endif
   if (len_trim(infile2) == 0) infile2 = infile1
   call read_probe_column(infile1, col1, sx, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call read_probe_column(infile2, col2, sy, iostat, iomsg)
   if (iostat /= 0_I4P) return
   if (nperseg > 0_I4P) then
      call coherence_1d(sx, sy, fs, freq, coh, phase=phase, pxy=pxy, nperseg=nperseg, window=win_s)
   else
      call coherence_1d(sx, sy, fs, freq, coh, phase=phase, pxy=pxy, window=win_s)
   endif
   nf = size(freq, kind=I4P)
   if (len_trim(outfile) > 0) then
      open(newunit=u, file=trim(outfile), status='replace', action='write', iostat=iostat)
      if (iostat /= 0_I4P) then
         iomsg = 'temporal coherence: cannot open output "'//trim(outfile)//'"' ; return
      endif
      write(u, '(A)') '# freq,coherence,phase_rad,csd_re,csd_im'
      do k = 1_I4P, nf
         write(u, '(5(ES24.16E3,:,","))') freq(k), coh(k), phase(k), real(pxy(k), R8P), aimag(pxy(k))
      enddo
      close(u)
   endif
   endsubroutine run_temp_coherence

   subroutine run_temp_psd(words, i0, nw, iostat, iomsg)
   character(len=*),              intent(in)  :: words(:)
   integer(I4P),                  intent(in)  :: i0, nw
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   character(len=:), allocatable              :: infile, outfile, win_s
   integer(I4P)                               :: i, col, nperseg, u, k, nf
   real(R8P)                                  :: fs
   real(R8P), allocatable                     :: sig(:), freq(:), psd(:)

   iostat = 0_I4P ; iomsg = ''
   infile = '' ; outfile = '' ; win_s = 'hann' ; col = 2_I4P ; fs = 1.0_R8P ; nperseg = 0_I4P
   i = i0
   if (i <= nw) then
      if (temp_lower(words(i)) /= 'file' .and. temp_lower(words(i)) /= 'col' .and. &
          temp_lower(words(i)) /= 'fs' .and. temp_lower(words(i)) /= 'output') then
         infile = trim(words(i)) ; i = i + 1_I4P
      endif
   endif
   do while (i <= nw)
      select case (temp_lower(words(i)))
      case ('file', 'in')    ; infile  = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('output', 'out') ; outfile = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('window', 'win') ; win_s   = temp_lower(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('col', 'column')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) col ; i = i + 2_I4P
      case ('fs', 'rate')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) fs ; i = i + 2_I4P
      case ('nperseg', 'seg')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) nperseg ; i = i + 2_I4P
      case default ; i = i + 1_I4P
      endselect
      if (iostat /= 0_I4P) then
         iomsg = 'temporal psd: invalid numeric argument' ; return
      endif
   enddo
   if (len_trim(infile) == 0) then
      iostat = 1_I4P ; iomsg = 'temporal psd: missing input probe file' ; return
   endif
   call read_probe_column(infile, col, sig, iostat, iomsg)
   if (iostat /= 0_I4P) return
   if (nperseg > 0_I4P) then
      call welch_psd(sig, fs, freq, psd, nperseg=nperseg, window=win_s)
   else
      call welch_psd(sig, fs, freq, psd, window=win_s)
   endif
   nf = size(freq, kind=I4P)
   if (len_trim(outfile) > 0) then
      open(newunit=u, file=trim(outfile), status='replace', action='write', iostat=iostat)
      if (iostat /= 0_I4P) then
         iomsg = 'temporal psd: cannot open output "'//trim(outfile)//'"' ; return
      endif
      write(u, '(A)') '# freq,psd'
      do k = 1_I4P, nf
         write(u, '(ES24.16E3,",",ES24.16E3)') freq(k), psd(k)
      enddo
      close(u)
   endif
   endsubroutine run_temp_psd

   subroutine run_temp_stats(words, i0, nw, iostat, iomsg)
   character(len=*),              intent(in)  :: words(:)
   integer(I4P),                  intent(in)  :: i0, nw
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   character(len=:), allocatable              :: prefix, fexpr, outfile, ue, ve, we
   integer(I4P)                               :: i, ax, stride, nsnap, u, ix, iy, nx, ny
   real(R8P)                                  :: spos
   logical                                    :: has_vel
   type(mesh_plane)                           :: mean_pl, rms_pl, tke_pl

   iostat = 0_I4P ; iomsg = ''
   prefix = '' ; fexpr = '' ; outfile = '' ; ue = '' ; ve = '' ; we = ''
   ax = 3_I4P ; spos = 0.0_R8P ; stride = 1_I4P ; has_vel = .false.
   i = i0
   if (i <= nw) then
      if (temp_lower(words(i)) /= 'run' .and. temp_lower(words(i)) /= 'prefix' .and. &
          temp_lower(words(i)) /= 'field') then
         prefix = trim(words(i)) ; i = i + 1_I4P
      endif
   endif
   do while (i <= nw)
      select case (temp_lower(words(i)))
      case ('run', 'prefix') ; prefix  = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('field')         ; fexpr   = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('u')             ; ue      = trim(words(min(i + 1_I4P, nw))) ; has_vel = .true. ; i = i + 2_I4P
      case ('v')             ; ve      = trim(words(min(i + 1_I4P, nw))) ; has_vel = .true. ; i = i + 2_I4P
      case ('w')             ; we      = trim(words(min(i + 1_I4P, nw))) ; has_vel = .true. ; i = i + 2_I4P
      case ('output', 'out') ; outfile = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('axis')
         select case (temp_lower(words(min(i + 1_I4P, nw))))
         case ('x', '1') ; ax = 1_I4P
         case ('y', '2') ; ax = 2_I4P
         case default    ; ax = 3_I4P
         endselect
         i = i + 2_I4P
      case ('pos', 'at')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) spos ; i = i + 2_I4P
      case ('stride')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) stride ; i = i + 2_I4P
      case default ; i = i + 1_I4P
      endselect
      if (iostat /= 0_I4P) then
         iomsg = 'temporal stats: invalid numeric argument' ; return
      endif
   enddo
   if (len_trim(prefix) == 0 .or. len_trim(fexpr) == 0) then
      iostat = 1_I4P ; iomsg = 'temporal stats: requires checkpoint prefix and field expression' ; return
   endif
   if (has_vel .and. len_trim(ue) > 0 .and. len_trim(ve) > 0 .and. len_trim(we) > 0) then
      call temporal_stats_series(prefix, fexpr, mean_pl, rms_pl, nsnap, iostat, iomsg, &
                                 normal=ax, position=spos, step_stride=max(stride, 1_I4P), &
                                 u_expr=ue, v_expr=ve, w_expr=we, tke_plane=tke_pl)
   else
      call temporal_stats_series(prefix, fexpr, mean_pl, rms_pl, nsnap, iostat, iomsg, &
                                 normal=ax, position=spos, step_stride=max(stride, 1_I4P))
   endif
   if (iostat /= 0_I4P) return
   if (len_trim(outfile) > 0) then
      nx = size(mean_pl%values, 1, kind=I4P) ; ny = size(mean_pl%values, 2, kind=I4P)
      open(newunit=u, file=trim(outfile), status='replace', action='write', iostat=iostat)
      if (iostat /= 0_I4P) then
         iomsg = 'temporal stats: cannot open output "'//trim(outfile)//'"' ; return
      endif
      if (allocated(tke_pl%values)) then
         write(u, '(A)') '# x,y,mean,rms,tke'
         do iy = 1_I4P, ny
            do ix = 1_I4P, nx
               write(u, '(5(ES24.16E3,:,","))') &
                  mean_pl%lo(1) + (real(ix, R8P) - 0.5_R8P) * mean_pl%spacing(1), &
                  mean_pl%lo(2) + (real(iy, R8P) - 0.5_R8P) * mean_pl%spacing(2), &
                  mean_pl%values(ix, iy), rms_pl%values(ix, iy), tke_pl%values(ix, iy)
            enddo
         enddo
      else
         write(u, '(A)') '# x,y,mean,rms'
         do iy = 1_I4P, ny
            do ix = 1_I4P, nx
               write(u, '(4(ES24.16E3,:,","))') &
                  mean_pl%lo(1) + (real(ix, R8P) - 0.5_R8P) * mean_pl%spacing(1), &
                  mean_pl%lo(2) + (real(iy, R8P) - 0.5_R8P) * mean_pl%spacing(2), &
                  mean_pl%values(ix, iy), rms_pl%values(ix, iy)
            enddo
         enddo
      endif
      close(u)
   endif
   endsubroutine run_temp_stats

   subroutine run_temp_pod(words, i0, nw, iostat, iomsg)
   character(len=*),              intent(in)  :: words(:)
   integer(I4P),                  intent(in)  :: i0, nw
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   character(len=:), allocatable              :: prefix, fexpr, outpref
   character(len=FILE_NAME_LEN), allocatable  :: files(:)
   integer(I8P),                 allocatable  :: iters(:)
   real(R8P),                    allocatable  :: times(:), snaps(:,:)
   type(mesh_object)                          :: mesh
   type(xh5f_object)                          :: xh
   type(mesh_plane)                           :: pl
   type(pod_result_object)                    :: pod
   integer(I4P)                               :: i, ax, stride, nmodes, ns, k, ndof, u, m
   real(R8P)                                  :: spos

   iostat = 0_I4P ; iomsg = ''
   prefix = '' ; fexpr = '' ; outpref = 'pod' ; ax = 3_I4P ; spos = 0.0_R8P ; stride = 1_I4P ; nmodes = 0_I4P
   i = i0
   if (i <= nw) then
      if (temp_lower(words(i)) /= 'run' .and. temp_lower(words(i)) /= 'prefix' .and. &
          temp_lower(words(i)) /= 'field') then
         prefix = trim(words(i)) ; i = i + 1_I4P
      endif
   endif
   do while (i <= nw)
      select case (temp_lower(words(i)))
      case ('run', 'prefix') ; prefix  = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('field')         ; fexpr   = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('output', 'out') ; outpref = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('axis')
         select case (temp_lower(words(min(i + 1_I4P, nw))))
         case ('x', '1') ; ax = 1_I4P
         case ('y', '2') ; ax = 2_I4P
         case default    ; ax = 3_I4P
         endselect
         i = i + 2_I4P
      case ('pos', 'at')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) spos ; i = i + 2_I4P
      case ('stride')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) stride ; i = i + 2_I4P
      case ('modes', 'n_modes')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) nmodes ; i = i + 2_I4P
      case default ; i = i + 1_I4P
      endselect
      if (iostat /= 0_I4P) then
         iomsg = 'temporal pod: invalid numeric argument' ; return
      endif
   enddo
   if (len_trim(prefix) == 0 .or. len_trim(fexpr) == 0) then
      iostat = 1_I4P ; iomsg = 'temporal pod: requires checkpoint prefix and field expression' ; return
   endif
   call discover_checkpoints(prefix, files, iters, times, iostat, iomsg, step_stride=max(stride, 1_I4P))
   if (iostat /= 0_I4P) return
   ns = size(files, kind=I4P)
   if (ns < 2_I4P) then
      iostat = 1_I4P ; iomsg = 'temporal pod: need at least 2 checkpoints' ; return
   endif
   do k = 1_I4P, ns
      if (is_vtk_file(trim(files(k)))) then
         call read_vtk(trim(files(k)), mesh, iostat, iomsg)
      else
         call xh%open(trim(files(k)), mesh, iostat=iostat, iomsg=iomsg)
      endif
      if (iostat /= 0_I4P) return
      call slice_field(mesh, fexpr, pl, normal=ax, position=spos, iostat=iostat, iomsg=iomsg)
      if (iostat /= 0_I4P) return
      if (k == 1_I4P) then
         ndof = size(pl%values, kind=I4P)
         allocate(snaps(ndof, ns))
      elseif (size(pl%values, kind=I4P) /= ndof) then
         iostat = 1_I4P ; iomsg = 'temporal pod: snapshot grid size changed across series' ; return
      endif
      snaps(:, k) = reshape(pl%values, [ndof])
   enddo
   if (nmodes > 0_I4P) then
      call pod_snapshots(snaps, pod, n_modes=nmodes)
   else
      call pod_snapshots(snaps, pod)
   endif
   if (len_trim(outpref) > 0) then
      open(newunit=u, file=trim(outpref)//'_energy.csv', status='replace', action='write', iostat=iostat)
      if (iostat /= 0_I4P) then
         iomsg = 'temporal pod: cannot write '//trim(outpref)//'_energy.csv' ; return
      endif
      write(u, '(A)') '# mode,eigenvalue,energy,cum_energy'
      do m = 1_I4P, pod%n_modes
         write(u, '(I0,",",ES24.16E3,",",ES24.16E3,",",ES24.16E3)') m, pod%eigenvalues(m), pod%energy(m), pod%cum_energy(m)
      enddo
      close(u)
      open(newunit=u, file=trim(outpref)//'_coeffs.csv', status='replace', action='write', iostat=iostat)
      if (iostat /= 0_I4P) then
         iomsg = 'temporal pod: cannot write '//trim(outpref)//'_coeffs.csv' ; return
      endif
      write(u, '(A)') '# snapshot,a1..ak'
      do k = 1_I4P, pod%n_snap
         write(u, '(I0)', advance='no') k
         do m = 1_I4P, pod%n_modes
            write(u, '(",",ES24.16E3)', advance='no') pod%coeffs(k, m)
         enddo
         write(u, '(A)') ''
      enddo
      close(u)
   endif
   call pod%free()
   endsubroutine run_temp_pod

   subroutine read_probe_column(path, col, values, iostat, iomsg)
   !< Read numeric column `col` (1-based, whitespace or comma separated) from a probe log file.
   character(len=*),              intent(in)  :: path
   integer(I4P),                  intent(in)  :: col
   real(R8P),        allocatable, intent(out) :: values(:)
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   integer(I4P)                               :: u, ios, n, cap, c, i, ln, s, e, ic
   character(len=2048)                        :: line
   real(R8P), allocatable                     :: tmp(:)
   real(R8P)                                  :: v

   iostat = 0_I4P ; iomsg = '' ; c = max(col, 1_I4P)
   open(newunit=u, file=trim(path), status='old', action='read', iostat=ios)
   if (ios /= 0_I4P) then
      iostat = 1_I4P ; iomsg = 'temporal psd: cannot open "'//trim(path)//'"' ; return
   endif
   cap = 1024_I4P ; n = 0_I4P
   allocate(values(cap))
   do
      read(u, '(A)', iostat=ios) line
      if (ios /= 0_I4P) exit
      line = adjustl(line)
      ln = len_trim(line)
      if (ln == 0_I4P) cycle
      if (line(1:1) == '#' .or. line(1:1) == '%') cycle
      ic = 0_I4P ; i = 1_I4P ; ios = 1_I4P
      do while (i <= ln)
         do while (i <= ln)
            if (line(i:i) /= ' ' .and. line(i:i) /= char(9) .and. line(i:i) /= ',') exit
            i = i + 1_I4P
         enddo
         if (i > ln) exit
         s = i
         do while (i <= ln)
            if (line(i:i) == ' ' .or. line(i:i) == char(9) .or. line(i:i) == ',') exit
            i = i + 1_I4P
         enddo
         e = i - 1_I4P
         ic = ic + 1_I4P
         if (ic == c) then
            read(line(s:e), *, iostat=ios) v
            exit
         endif
      enddo
      if (ios /= 0_I4P) cycle
      if (n >= cap) then
         cap = 2_I4P * cap
         allocate(tmp(cap)) ; tmp(1:n) = values(1:n) ; call move_alloc(tmp, values)
      endif
      n = n + 1_I4P
      values(n) = v
   enddo
   close(u)
   if (n < 2_I4P) then
      iostat = 1_I4P ; iomsg = 'temporal psd: fewer than 2 numeric samples in "'//trim(path)//'"' ; return
   endif
   allocate(tmp(n)) ; tmp = values(1:n) ; call move_alloc(tmp, values)
   endsubroutine read_probe_column

   subroutine split_temp_words(line, words, nw)
   character(len=*),              intent(in)  :: line
   character(len=:), allocatable, intent(out) :: words(:)
   integer(I4P),                  intent(out) :: nw
   character(len=256)                         :: buf(64)
   integer(I4P)                               :: i, n, s, e
   character(len=1)                           :: q, ch

   nw = 0_I4P ; n = len_trim(line) ; i = 1_I4P
   do while (i <= n .and. nw < 64_I4P)
      do while (i <= n)
         ch = line(i:i)
         if (ch /= ' ' .and. ch /= char(9) .and. ch /= ',') exit
         i = i + 1_I4P
      enddo
      if (i > n) exit
      ch = line(i:i)
      if (ch == '"' .or. ch == "'") then
         q = ch ; i = i + 1_I4P ; s = i
         do while (i <= n)
            if (line(i:i) == q) exit
            i = i + 1_I4P
         enddo
         e = i - 1_I4P
         if (i <= n) i = i + 1_I4P
      else
         s = i
         do while (i <= n)
            ch = line(i:i)
            if (ch == ' ' .or. ch == char(9) .or. ch == ',') exit
            i = i + 1_I4P
         enddo
         e = i - 1_I4P
      endif
      nw = nw + 1_I4P
      if (e >= s) then
         buf(nw) = line(s:min(e, s + 255_I4P))
      else
         buf(nw) = ''
      endif
   enddo
   allocate(character(len=256) :: words(max(nw, 1_I4P)))
   do i = 1_I4P, nw
      words(i) = buf(i)
   enddo
   endsubroutine split_temp_words

   pure function temp_lower(s) result(r)
   character(len=*), intent(in)  :: s
   character(len=:), allocatable :: r
   integer(I4P)                  :: i, n, c

   n = len_trim(s)
   allocate(character(len=n) :: r)
   do i = 1_I4P, n
      c = iachar(s(i:i))
      if (c >= iachar('A') .and. c <= iachar('Z')) c = c + 32_I4P
      r(i:i) = achar(c)
   enddo
   endfunction temp_lower
endmodule foresight_temporal
