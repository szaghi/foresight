!< foresight_modal, pure-Fortran Spectral POD (SPOD) and Exact/Projected DMD for unsteady CFD snapshot series.
module foresight_modal
!< foresight_modal, zero-dependency pure-Fortran frequency- and dynamics-resolved modal decomposition for CFD-HPC:
!< - Towne–Schmidt–Colonius Spectral Proper Orthogonal Decomposition (`spod_result_object`, `spod_snapshots`) using
!<   Welch overlapped windowed block FFTs (`foresight_temporal::fft_1d`), Hermitian cross-spectral density matrices,
!<   a pure-Fortran complex Hermitian cyclic Jacobi eigensolver, and complex modified Gram–Schmidt `W`-reorthogonalization.
!< - Tu et al. Exact and Projected Dynamic Mode Decomposition (`dmd_result_object`, `dmd_snapshots`) using a pure-Fortran
!<   thin SVD (cyclic Jacobi + MGS), Householder upper-Hessenberg reduction, Francis implicit double-shift QR real-Schur
!<   eigensolver, and complex MGS QR least-squares modal amplitudes.
!< - Script and CLI command runner (`run_modal_command`) supporting `temporal spod ...` and `temporal dmd ...`.
use foresight_checkpoints, only : discover_checkpoints
use foresight_io_vtk, only : is_vtk_file, read_vtk, write_vtk
use foresight_mesh, only : mesh_object
use foresight_mesh_fields, only : slice_field
use foresight_mesh_slice, only : mesh_plane
use foresight_mesh_xh5f, only : FILE_NAME_LEN, xh5f_object
use foresight_temporal, only : build_window_weights, fft_1d
use penf, only : I4P, I8P, R8P

implicit none
private
public :: dmd_result_object
public :: dmd_snapshots
public :: run_modal_command
public :: spod_result_object
public :: spod_snapshots

real(R8P), parameter :: PI_R8  = acos(-1.0_R8P)
real(R8P), parameter :: TWO_PI = 2.0_R8P * PI_R8

type :: spod_result_object
   !< Results of a Towne–Schmidt–Colonius Spectral Proper Orthogonal Decomposition.
   integer(I4P)              :: n_dof    = 0_I4P !< Spatial degree-of-freedom count.
   integer(I4P)              :: n_snap   = 0_I4P !< Total snapshot count.
   integer(I4P)              :: n_blocks = 0_I4P !< Number of Welch blocks.
   integer(I4P)              :: n_freq   = 0_I4P !< Number of one-sided frequency bins.
   integer(I4P)              :: n_modes  = 0_I4P !< Number of retained SPOD modes per frequency.
   real(R8P),    allocatable :: freq(:)          !< One-sided frequency axis `[0, fs/2]` `(n_freq)`.
   real(R8P),    allocatable :: eigenvalues(:,:) !< Modal PSD eigenvalues `(n_freq, n_modes)`, descending per bin.
   real(R8P),    allocatable :: energy_frac(:,:) !< Modal energy fraction per frequency `(n_freq, n_modes)`.
   complex(R8P), allocatable :: modes(:,:,:)     !< Complex W-orthonormal SPOD modes `(n_dof, n_freq, n_modes)`.
   contains
      procedure, pass(self) :: free           => spod_free           !< Release all allocated SPOD arrays.
      procedure, pass(self) :: mode_to_plane  => spod_mode_to_plane  !< Reshape complex SPOD mode into a `mesh_plane`.
      procedure, pass(self) :: write_mode_vtk => spod_write_mode_vtk !< Export SPOD mode on a 3D grid to `.vti`/`.vtkhdf`.
endtype spod_result_object

type :: dmd_result_object
   !< Results of an Exact or Projected Dynamic Mode Decomposition (Tu et al., 2014).
   integer(I4P)              :: n_dof  = 0_I4P   !< Spatial degree-of-freedom count.
   integer(I4P)              :: n_snap = 0_I4P   !< Total snapshot count `M`.
   integer(I4P)              :: rank   = 0_I4P   !< Retained SVD/DMD rank `r`.
   real(R8P)                 :: dt     = 1.0_R8P !< Uniform snapshot spacing `dt` [s].
   complex(R8P), allocatable :: eigenvalues(:)   !< Discrete-time Ritz eigenvalues `mu_j` `(rank)`.
   complex(R8P), allocatable :: omega(:)         !< Continuous-time eigenvalues `log(mu_j)/dt` `(rank)`.
   real(R8P),    allocatable :: growth(:)        !< Growth/decay rates `Re(omega_j)` [1/s] `(rank)`.
   real(R8P),    allocatable :: freq(:)          !< Modal frequencies `Im(omega_j)/(2*pi)` [Hz] `(rank)`.
   complex(R8P), allocatable :: amplitudes(:)    !< Optimal initial amplitudes `b = Phi^+ x_1` `(rank)`.
   complex(R8P), allocatable :: modes(:,:)       !< Unit-norm complex spatial DMD modes `Phi(n_dof, rank)`.
   real(R8P),    allocatable :: svd_energy(:)    !< Fractional singular-value energy `sigma_k^2 / sum(sigma^2)`.
   contains
      procedure, pass(self) :: free           => dmd_free           !< Release all allocated DMD arrays.
      procedure, pass(self) :: reconstruct    => dmd_reconstruct    !< Reconstruct real field `x(t)` at time `t`.
      procedure, pass(self) :: mode_to_plane  => dmd_mode_to_plane  !< Reshape complex DMD mode into a `mesh_plane`.
      procedure, pass(self) :: write_mode_vtk => dmd_write_mode_vtk !< Export DMD mode on a 3D grid to `.vti`/`.vtkhdf`.
endtype dmd_result_object

contains
   !--- Spectral Proper Orthogonal Decomposition (SPOD) ----------------------------------------------------------------

   pure subroutine spod_free(self)
   !< Release all SPOD arrays.
   class(spod_result_object), intent(inout) :: self

   self%n_dof = 0_I4P ; self%n_snap = 0_I4P ; self%n_blocks = 0_I4P ; self%n_freq = 0_I4P ; self%n_modes = 0_I4P
   if (allocated(self%freq))        deallocate(self%freq)
   if (allocated(self%eigenvalues)) deallocate(self%eigenvalues)
   if (allocated(self%energy_frac)) deallocate(self%energy_frac)
   if (allocated(self%modes))       deallocate(self%modes)
   endsubroutine spod_free

   subroutine spod_mode_to_plane(self, freq_idx, mode_idx, template_plane, out_plane, part)
   !< Reshape spatial SPOD mode `(freq_idx, mode_idx)` into a `mesh_plane` (`part='real'|'imag'|'abs'|'phase'`).
   class(spod_result_object), intent(in)           :: self
   integer(I4P),              intent(in)           :: freq_idx, mode_idx
   type(mesh_plane),          intent(in)           :: template_plane
   type(mesh_plane),          intent(out)          :: out_plane
   character(len=*),          intent(in), optional :: part
   character(len=:), allocatable                   :: pmode
   real(R8P),        allocatable                   :: vals(:)
   integer(I4P)                                    :: nx, ny

   out_plane = template_plane
   nx = template_plane%n(1) ; ny = template_plane%n(2)
   if (freq_idx < 1_I4P .or. freq_idx > self%n_freq .or. mode_idx < 1_I4P .or. mode_idx > self%n_modes) return
   if (nx * ny /= self%n_dof) return
   pmode = 'real' ; if (present(part)) pmode = modal_lower(part)
   call complex_part_array(self%modes(:, freq_idx, mode_idx), pmode, vals)
   out_plane%values = reshape(vals, [nx, ny])
   endsubroutine spod_mode_to_plane

   subroutine spod_write_mode_vtk(self, freq_idx, mode_idx, file, nx, ny, nz, lo, spacing, iostat, iomsg, part, mode_name)
   !< Export spatial SPOD mode `(freq_idx, mode_idx)` on a `(nx, ny, nz)` grid to `.vti` or `.vtkhdf`.
   class(spod_result_object),     intent(in)           :: self
   integer(I4P),                  intent(in)           :: freq_idx, mode_idx, nx, ny, nz
   character(len=*),              intent(in)           :: file
   real(R8P),                     intent(in)           :: lo(3), spacing(3)
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   character(len=*),              intent(in), optional :: part, mode_name
   type(mesh_object)                                   :: mesh
   character(len=:), allocatable                       :: pmode
   character(len=32)                                   :: fname
   real(R8P),        allocatable                       :: vals(:), f3(:,:,:)

   iostat = 0_I4P ; iomsg = ''
   if (freq_idx < 1_I4P .or. freq_idx > self%n_freq .or. mode_idx < 1_I4P .or. mode_idx > self%n_modes .or. &
       nx * ny * nz /= self%n_dof) then
      iostat = 1_I4P ; iomsg = 'spod write_mode_vtk: invalid frequency/mode index or grid dimensions' ; return
   endif
   pmode = 'real' ; if (present(part)) pmode = modal_lower(part)
   fname = 'spod_mode' ; if (present(mode_name)) fname = trim(adjustl(mode_name))
   call complex_part_array(self%modes(:, freq_idx, mode_idx), pmode, vals)
   call mesh%init(1_I4P, [trim(fname)])
   call mesh%set_block(1_I4P, 'spod', lo, spacing, [nx, ny, nz], iostat=iostat, iomsg=iomsg)
   if (iostat /= 0_I4P) return
   allocate(f3(nx, ny, nz))
   f3 = reshape(vals, [nx, ny, nz])
   call mesh%set_field(1_I4P, trim(fname), f3, iostat, iomsg)
   if (iostat == 0_I4P) call write_vtk(file, mesh, iostat, iomsg)
   endsubroutine spod_write_mode_vtk

   subroutine spod_snapshots(snapshots, fs, spod, weights, nperseg, noverlap, window, n_modes, subtract_mean)
   !< Compute Towne–Schmidt–Colonius Spectral POD of `snapshots(n_dof, n_snap)` sampled at `fs` [Hz].
   !< Guarantees `||Psi_k^H W Psi_k - I||_inf <= 1e-12` for active modes at every frequency bin and
   !< `sum_m lambda_m(f_k) = sum_p w_p S_pp(f_k)` (one-sided Welch PSD normalization).
   real(R8P),                intent(in)           :: snapshots(:,:) !< Snapshot matrix `(n_dof, n_snap)`.
   real(R8P),                intent(in)           :: fs             !< Sampling frequency [Hz] (`> 0`).
   type(spod_result_object), intent(out)          :: spod           !< SPOD result object.
   real(R8P),                intent(in), optional :: weights(:)     !< Positive spatial quadrature weights `(n_dof)`.
   integer(I4P),             intent(in), optional :: nperseg        !< Welch block length (default `min(64, n_snap/4)`).
   integer(I4P),             intent(in), optional :: noverlap       !< Welch overlap (default `nperseg / 2`).
   character(len=*),         intent(in), optional :: window         !< `'hann'` (default), `'hamming'`, `'blackman'`, `'rect'`.
   integer(I4P),             intent(in), optional :: n_modes        !< Modes retained per frequency (default `n_blocks`).
   logical,                  intent(in), optional :: subtract_mean  !< Subtract global temporal mean first (default `.true.`).
   real(R8P),    allocatable                      :: w(:), fluc(:,:), win(:), c_fac(:)
   complex(R8P), allocatable                      :: qhat(:,:,:)
   complex(R8P), allocatable                      :: seg(:), spec(:), m_csd(:,:), evec(:,:)
   real(R8P),    allocatable                      :: eval(:)
   integer(I4P), allocatable                      :: ord(:)
   character(len=16)                              :: wname
   logical                                        :: do_mean
   integer(I4P)                                   :: nd, ns, nseg, nov, step, nb, nf, nm, k_hi
   integer(I4P)                                   :: i, j, b, i0, kf, m, l, kmin, pass
   real(R8P)                                      :: u_norm, base_fac, acc_r, tot_e, lmax, lam, inv_s, nrm2
   complex(R8P)                                   :: acc_c, proj

   call spod%free()
   nd = size(snapshots, 1, kind=I4P) ; ns = size(snapshots, 2, kind=I4P)
   if (nd < 1_I4P .or. ns < 2_I4P .or. fs <= 0.0_R8P) return

   if (present(nperseg)) then
      nseg = max(2_I4P, min(nperseg, ns))
   elseif (ns >= 16_I4P) then
      nseg = min(64_I4P, max(4_I4P, ns / 4_I4P))
   elseif (ns >= 4_I4P) then
      nseg = ns / 2_I4P
   else
      nseg = ns
   endif
   nov = nseg / 2_I4P ; if (present(noverlap)) nov = max(0_I4P, min(noverlap, nseg - 1_I4P))
   step = max(1_I4P, nseg - nov)
   nb = 1_I4P + (ns - nseg) / step
   nf = nseg / 2_I4P + 1_I4P
   nm = nb ; if (present(n_modes)) nm = max(1_I4P, min(n_modes, nb))
   wname = 'hann' ; if (present(window)) wname = trim(adjustl(window))
   do_mean = .true. ; if (present(subtract_mean)) do_mean = subtract_mean

   spod%n_dof = nd ; spod%n_snap = ns ; spod%n_blocks = nb ; spod%n_freq = nf ; spod%n_modes = nm
   allocate(spod%freq(nf), spod%eigenvalues(nf, nm), spod%energy_frac(nf, nm), spod%modes(nd, nf, nm))
   allocate(w(nd), fluc(nd, ns), c_fac(nf), qhat(nd, nb, nf))
   if (present(weights)) then
      w = max(weights(1:nd), 0.0_R8P)
   else
      w = 1.0_R8P
   endif

   if (do_mean) then
      !$omp parallel do default(none) shared(nd, ns, snapshots, fluc) private(i, j, acc_r) schedule(static)
      do i = 1_I4P, nd
         acc_r = 0.0_R8P
         do j = 1_I4P, ns ; acc_r = acc_r + snapshots(i, j) ; enddo
         acc_r = acc_r / real(ns, R8P)
         do j = 1_I4P, ns ; fluc(i, j) = snapshots(i, j) - acc_r ; enddo
      enddo
      !$omp end parallel do
   else
      fluc = snapshots
   endif

   call build_window_weights(wname, nseg, win)
   u_norm = max(sum(win * win), 1.0e-30_R8P)
   base_fac = 1.0_R8P / sqrt(fs * u_norm * real(nb, R8P))
   k_hi = merge(nf - 1_I4P, nf, mod(nseg, 2_I4P) == 0_I4P)
   do kf = 1_I4P, nf
      spod%freq(kf) = real(kf - 1_I4P, R8P) * fs / real(nseg, R8P)
      if (kf >= 2_I4P .and. kf <= k_hi) then
         c_fac(kf) = base_fac * sqrt(2.0_R8P)
      else
         c_fac(kf) = base_fac
      endif
   enddo

   ! Welch block FFTs parallelized over spatial DOFs (each DOF independent -> bitwise 1T==NT parity)
   !$omp parallel default(none) shared(nd, nb, nf, nseg, step, fluc, win, c_fac, qhat) &
   !$omp private(i, b, i0, j, kf, seg, spec)
   allocate(seg(nseg), spec(nseg))
   !$omp do schedule(static)
   do i = 1_I4P, nd
      do b = 1_I4P, nb
         i0 = 1_I4P + (b - 1_I4P) * step
         do j = 1_I4P, nseg
            seg(j) = cmplx(fluc(i, i0 + j - 1_I4P) * win(j), 0.0_R8P, R8P)
         enddo
         call fft_1d(seg, spec)
         do kf = 1_I4P, nf
            qhat(i, b, kf) = spec(kf) * c_fac(kf)
         enddo
      enddo
   enddo
   !$omp end do
   deallocate(seg, spec)
   !$omp end parallel

   spod%eigenvalues = 0.0_R8P
   spod%energy_frac = 0.0_R8P
   spod%modes = cmplx(0.0_R8P, 0.0_R8P, R8P)

   ! Per-frequency Hermitian CSD eigenproblem parallelized over frequency bins (bitwise 1T==NT parity)
   !$omp parallel default(none) shared(nd, nb, nf, nm, w, qhat, spod) &
   !$omp private(kf, i, j, b, m, l, kmin, pass, m_csd, eval, evec, ord, acc_c, tot_e, lmax, lam, inv_s, proj, nrm2)
   allocate(m_csd(nb, nb), eval(nb), evec(nb, nb), ord(nb))
   !$omp do schedule(dynamic, 1)
   do kf = 1_I4P, nf
      ! Hermitian CSD matrix M(b1, b2) = sum_i w(i) * conjg(qhat(i, b1, kf)) * qhat(i, b2, kf)
      do j = 1_I4P, nb
         do b = 1_I4P, j
            acc_c = cmplx(0.0_R8P, 0.0_R8P, R8P)
            do i = 1_I4P, nd
               acc_c = acc_c + w(i) * conjg(qhat(i, b, kf)) * qhat(i, j, kf)
            enddo
            if (b == j) then
               m_csd(b, b) = cmplx(real(acc_c, R8P), 0.0_R8P, R8P)
            else
               m_csd(b, j) = acc_c
               m_csd(j, b) = conjg(acc_c)
            endif
         enddo
      enddo

      call jacobi_hermitian_eigen(m_csd, eval, evec)
      do b = 1_I4P, nb ; ord(b) = b ; enddo
      do b = 1_I4P, nb - 1_I4P
         kmin = b
         do j = b + 1_I4P, nb
            if (eval(ord(j)) > eval(ord(kmin))) kmin = j
         enddo
         if (kmin /= b) then ; l = ord(b) ; ord(b) = ord(kmin) ; ord(kmin) = l ; endif
      enddo

      tot_e = 0.0_R8P
      do b = 1_I4P, nb ; tot_e = tot_e + max(eval(ord(b)), 0.0_R8P) ; enddo
      lmax = max(eval(ord(1)), 0.0_R8P)

      do m = 1_I4P, nm
         lam = max(eval(ord(m)), 0.0_R8P)
         spod%eigenvalues(kf, m) = lam
         if (tot_e > 1.0e-30_R8P) spod%energy_frac(kf, m) = lam / tot_e
         if (lam <= 1.0e-26_R8P * max(lmax, 1.0_R8P)) cycle
         inv_s = 1.0_R8P / sqrt(lam)
         do i = 1_I4P, nd
            acc_c = cmplx(0.0_R8P, 0.0_R8P, R8P)
            do b = 1_I4P, nb
               acc_c = acc_c + qhat(i, b, kf) * evec(b, ord(m))
            enddo
            spod%modes(i, kf, m) = acc_c * inv_s
         enddo
         ! Two-pass complex modified Gram-Schmidt W-reorthogonalization for <= 1e-13 orthonormality
         do pass = 1_I4P, 2_I4P
            do l = 1_I4P, m - 1_I4P
               if (spod%eigenvalues(kf, l) <= 1.0e-26_R8P * max(lmax, 1.0_R8P)) cycle
               proj = cmplx(0.0_R8P, 0.0_R8P, R8P)
               do i = 1_I4P, nd
                  proj = proj + w(i) * conjg(spod%modes(i, kf, l)) * spod%modes(i, kf, m)
               enddo
               do i = 1_I4P, nd
                  spod%modes(i, kf, m) = spod%modes(i, kf, m) - proj * spod%modes(i, kf, l)
               enddo
            enddo
         enddo
         nrm2 = 0.0_R8P
         do i = 1_I4P, nd
            nrm2 = nrm2 + w(i) * real(spod%modes(i, kf, m) * conjg(spod%modes(i, kf, m)), R8P)
         enddo
         if (nrm2 > 1.0e-30_R8P) then
            inv_s = 1.0_R8P / sqrt(nrm2)
            do i = 1_I4P, nd
               spod%modes(i, kf, m) = spod%modes(i, kf, m) * inv_s
            enddo
         endif
      enddo
   enddo
   !$omp end do
   deallocate(m_csd, eval, evec, ord)
   !$omp end parallel
   endsubroutine spod_snapshots

   pure subroutine jacobi_hermitian_eigen(a_in, eval, evec)
   !< Pure-Fortran cyclic Jacobi eigensolver for complex Hermitian matrix `a_in(n, n)`.
   !< Converges quadratically to machine precision (`off_max <= 1e-15 * scale`) with unitary `evec`.
   complex(R8P), intent(in)  :: a_in(:,:)
   real(R8P),    intent(out) :: eval(:)
   complex(R8P), intent(out) :: evec(:,:)
   complex(R8P), allocatable :: a(:,:)
   integer(I4P)              :: n, sweep, p, q, i
   real(R8P)                 :: scale, off_max, r, app, aqq, tau, t, c, s
   complex(R8P)              :: apq, u, ubar, aip, aiq, vip, viq

   n = size(a_in, 1, kind=I4P)
   allocate(a(n, n))
   a = a_in
   evec = cmplx(0.0_R8P, 0.0_R8P, R8P)
   scale = 1.0e-30_R8P
   do i = 1_I4P, n
      evec(i, i) = cmplx(1.0_R8P, 0.0_R8P, R8P)
      a(i, i) = cmplx(real(a(i, i), R8P), 0.0_R8P, R8P)
      do p = 1_I4P, n
         scale = max(scale, abs(a(p, i)))
      enddo
   enddo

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
            r = abs(apq)
            if (r <= 1.0e-16_R8P * scale) cycle
            u = apq / r ; ubar = conjg(u)
            app = real(a(p, p), R8P) ; aqq = real(a(q, q), R8P)
            tau = (aqq - app) / (2.0_R8P * r)
            if (tau >= 0.0_R8P) then
               t = 1.0_R8P / (tau + sqrt(1.0_R8P + tau * tau))
            else
               t = -1.0_R8P / (-tau + sqrt(1.0_R8P + tau * tau))
            endif
            c = 1.0_R8P / sqrt(1.0_R8P + t * t) ; s = t * c
            a(p, p) = cmplx(app - t * r, 0.0_R8P, R8P)
            a(q, q) = cmplx(aqq + t * r, 0.0_R8P, R8P)
            a(p, q) = cmplx(0.0_R8P, 0.0_R8P, R8P)
            a(q, p) = cmplx(0.0_R8P, 0.0_R8P, R8P)
            do i = 1_I4P, n
               if (i /= p .and. i /= q) then
                  aip = a(i, p) ; aiq = a(i, q)
                  a(i, p) = c * aip - s * ubar * aiq ; a(p, i) = conjg(a(i, p))
                  a(i, q) = s * u * aip + c * aiq    ; a(q, i) = conjg(a(i, q))
               endif
               vip = evec(i, p) ; viq = evec(i, q)
               evec(i, p) = c * vip - s * ubar * viq
               evec(i, q) = s * u * vip + c * viq
            enddo
         enddo
      enddo
   enddo
   do i = 1_I4P, n ; eval(i) = real(a(i, i), R8P) ; enddo
   endsubroutine jacobi_hermitian_eigen

   !--- Exact & Projected Dynamic Mode Decomposition (DMD) -------------------------------------------------------------

   pure subroutine dmd_free(self)
   !< Release all DMD arrays.
   class(dmd_result_object), intent(inout) :: self

   self%n_dof = 0_I4P ; self%n_snap = 0_I4P ; self%rank = 0_I4P ; self%dt = 1.0_R8P
   if (allocated(self%eigenvalues)) deallocate(self%eigenvalues)
   if (allocated(self%omega))       deallocate(self%omega)
   if (allocated(self%growth))      deallocate(self%growth)
   if (allocated(self%freq))        deallocate(self%freq)
   if (allocated(self%amplitudes))  deallocate(self%amplitudes)
   if (allocated(self%modes))       deallocate(self%modes)
   if (allocated(self%svd_energy))  deallocate(self%svd_energy)
   endsubroutine dmd_free

   subroutine dmd_reconstruct(self, t, field)
   !< Reconstruct the real spatial field `x(t) = Re(sum_j b_j phi_j exp(omega_j * t))` at arbitrary time `t`.
   class(dmd_result_object), intent(in)  :: self
   real(R8P),                intent(in)  :: t
   real(R8P), allocatable,   intent(out) :: field(:)
   complex(R8P), allocatable             :: coef(:)
   complex(R8P)                          :: acc
   integer(I4P)                          :: i, j, nd, r

   nd = max(self%n_dof, 0_I4P) ; r = self%rank
   allocate(field(nd)) ; field = 0.0_R8P
   if (nd <= 0_I4P .or. r <= 0_I4P) return
   allocate(coef(r))
   do j = 1_I4P, r
      coef(j) = self%amplitudes(j) * exp(self%omega(j) * t)
   enddo
   !$omp parallel do default(none) shared(nd, r, self, coef, field) private(i, j, acc) schedule(static)
   do i = 1_I4P, nd
      acc = cmplx(0.0_R8P, 0.0_R8P, R8P)
      do j = 1_I4P, r
         acc = acc + coef(j) * self%modes(i, j)
      enddo
      field(i) = real(acc, R8P)
   enddo
   !$omp end parallel do
   endsubroutine dmd_reconstruct

   subroutine dmd_mode_to_plane(self, mode_idx, template_plane, out_plane, part)
   !< Reshape spatial DMD mode `mode_idx` into a `mesh_plane` (`part='real'|'imag'|'abs'|'phase'`).
   class(dmd_result_object), intent(in)           :: self
   integer(I4P),             intent(in)           :: mode_idx
   type(mesh_plane),         intent(in)           :: template_plane
   type(mesh_plane),         intent(out)          :: out_plane
   character(len=*),         intent(in), optional :: part
   character(len=:), allocatable                  :: pmode
   real(R8P),        allocatable                  :: vals(:)
   integer(I4P)                                   :: nx, ny

   out_plane = template_plane
   nx = template_plane%n(1) ; ny = template_plane%n(2)
   if (mode_idx < 1_I4P .or. mode_idx > self%rank .or. nx * ny /= self%n_dof) return
   pmode = 'real' ; if (present(part)) pmode = modal_lower(part)
   call complex_part_array(self%modes(:, mode_idx), pmode, vals)
   out_plane%values = reshape(vals, [nx, ny])
   endsubroutine dmd_mode_to_plane

   subroutine dmd_write_mode_vtk(self, mode_idx, file, nx, ny, nz, lo, spacing, iostat, iomsg, part, mode_name)
   !< Export spatial DMD mode `mode_idx` on a `(nx, ny, nz)` grid to `.vti` or `.vtkhdf`.
   class(dmd_result_object),      intent(in)           :: self
   integer(I4P),                  intent(in)           :: mode_idx, nx, ny, nz
   character(len=*),              intent(in)           :: file
   real(R8P),                     intent(in)           :: lo(3), spacing(3)
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   character(len=*),              intent(in), optional :: part, mode_name
   type(mesh_object)                                   :: mesh
   character(len=:), allocatable                       :: pmode
   character(len=32)                                   :: fname
   real(R8P),        allocatable                       :: vals(:), f3(:,:,:)

   iostat = 0_I4P ; iomsg = ''
   if (mode_idx < 1_I4P .or. mode_idx > self%rank .or. nx * ny * nz /= self%n_dof) then
      iostat = 1_I4P ; iomsg = 'dmd write_mode_vtk: invalid mode_idx or grid dimensions' ; return
   endif
   pmode = 'real' ; if (present(part)) pmode = modal_lower(part)
   fname = 'dmd_mode' ; if (present(mode_name)) fname = trim(adjustl(mode_name))
   call complex_part_array(self%modes(:, mode_idx), pmode, vals)
   call mesh%init(1_I4P, [trim(fname)])
   call mesh%set_block(1_I4P, 'dmd', lo, spacing, [nx, ny, nz], iostat=iostat, iomsg=iomsg)
   if (iostat /= 0_I4P) return
   allocate(f3(nx, ny, nz))
   f3 = reshape(vals, [nx, ny, nz])
   call mesh%set_field(1_I4P, trim(fname), f3, iostat, iomsg)
   if (iostat == 0_I4P) call write_vtk(file, mesh, iostat, iomsg)
   endsubroutine dmd_write_mode_vtk

   subroutine dmd_snapshots(snapshots, dt, dmd, rank, energy_tol, projected)
   !< Compute Exact (default, Tu et al. 2014) or Projected DMD of `snapshots(n_dof, n_snap)` sampled at uniform `dt`.
   !< Pure-Fortran: thin SVD via real symmetric cyclic Jacobi + two-pass MGS, reduced Koopman eigenproblem via
   !< Householder Hessenberg + Francis double-shift QR real-Schur decomposition, and complex MGS QR amplitudes.
   real(R8P),               intent(in)           :: snapshots(:,:) !< Snapshot matrix `(n_dof, n_snap)`.
   real(R8P),               intent(in)           :: dt             !< Uniform snapshot time step [s] (`> 0`).
   type(dmd_result_object), intent(out)          :: dmd            !< DMD result object.
   integer(I4P),            intent(in), optional :: rank           !< Explicit SVD truncation rank `r`.
   real(R8P),               intent(in), optional :: energy_tol     !< Cumulative singular-value energy threshold (0, 1].
   logical,                 intent(in), optional :: projected      !< `.true.` for projected DMD (`U_r W`), `.false.` exact.
   real(R8P),    allocatable                     :: gram(:,:), eval_g(:), evec_g(:,:), svals(:), ur(:,:), vr(:,:)
   real(R8P),    allocatable                     :: b_mat(:,:), atilde(:,:)
   complex(R8P), allocatable                     :: mu(:), w_eig(:,:), phi(:,:), amp(:), omg(:)
   integer(I4P), allocatable                     :: ord(:)
   logical                                       :: use_proj
   integer(I4P)                                  :: nd, ns, m, r_val, r, i, j, k, l, pass
   real(R8P)                                     :: acc, tot_e, cum_e, s_max, inv_s, proj_r, nrm2, etol
   complex(R8P)                                  :: acc_c

   call dmd%free()
   nd = size(snapshots, 1, kind=I4P) ; ns = size(snapshots, 2, kind=I4P)
   if (nd < 1_I4P .or. ns < 2_I4P .or. dt <= 0.0_R8P) return
   m = ns - 1_I4P
   use_proj = .false. ; if (present(projected)) use_proj = projected

   ! Step 1: Gram matrix G = X1^T X1 (m x m) and thin SVD of X1 = snapshots(:, 1:m)
   allocate(gram(m, m), eval_g(m), evec_g(m, m), ord(m), svals(m))
   !$omp parallel do default(none) shared(nd, m, snapshots, gram) private(i, j, k, acc) schedule(dynamic, 1)
   do j = 1_I4P, m
      do i = 1_I4P, j
         acc = 0.0_R8P
         do k = 1_I4P, nd
            acc = acc + snapshots(k, i) * snapshots(k, j)
         enddo
         gram(i, j) = acc
         gram(j, i) = acc
      enddo
   enddo
   !$omp end parallel do

   call jacobi_real_sym_eigen(gram, eval_g, evec_g)
   do i = 1_I4P, m ; ord(i) = i ; enddo
   do i = 1_I4P, m - 1_I4P
      k = i
      do j = i + 1_I4P, m
         if (eval_g(ord(j)) > eval_g(ord(k))) k = j
      enddo
      if (k /= i) then ; l = ord(i) ; ord(i) = ord(k) ; ord(k) = l ; endif
   enddo

   tot_e = 0.0_R8P
   do i = 1_I4P, m
      svals(i) = sqrt(max(eval_g(ord(i)), 0.0_R8P))
      tot_e = tot_e + max(eval_g(ord(i)), 0.0_R8P)
   enddo
   s_max = svals(1)
   if (s_max <= 1.0e-30_R8P) return

   r_val = 0_I4P
   do i = 1_I4P, min(nd, m)
      if (svals(i) > 1.0e-12_R8P * s_max) r_val = i
   enddo
   if (r_val < 1_I4P) return

   if (present(rank)) then
      r = max(1_I4P, min(rank, r_val))
   elseif (present(energy_tol)) then
      etol = min(1.0_R8P, max(0.0_R8P, energy_tol))
      cum_e = 0.0_R8P ; r = r_val
      do i = 1_I4P, r_val
         cum_e = cum_e + max(eval_g(ord(i)), 0.0_R8P) / max(tot_e, 1.0e-30_R8P)
         if (cum_e >= etol) then ; r = i ; exit ; endif
      enddo
   else
      r = r_val
   endif

   allocate(ur(nd, r), vr(m, r), b_mat(nd, r), atilde(r, r))
   do k = 1_I4P, r
      vr(:, k) = evec_g(:, ord(k))
      inv_s = 1.0_R8P / svals(k)
      !$omp parallel do default(none) shared(nd, m, k, snapshots, vr, ur, inv_s) private(i, j, acc) schedule(static)
      do i = 1_I4P, nd
         acc = 0.0_R8P
         do j = 1_I4P, m
            acc = acc + snapshots(i, j) * vr(j, k)
         enddo
         ur(i, k) = acc * inv_s
      enddo
      !$omp end parallel do
      ! Two-pass MGS reorthogonalization of U_r
      do pass = 1_I4P, 2_I4P
         do l = 1_I4P, k - 1_I4P
            proj_r = 0.0_R8P
            do i = 1_I4P, nd ; proj_r = proj_r + ur(i, l) * ur(i, k) ; enddo
            ur(:, k) = ur(:, k) - proj_r * ur(:, l)
         enddo
      enddo
      nrm2 = 0.0_R8P
      do i = 1_I4P, nd ; nrm2 = nrm2 + ur(i, k) * ur(i, k) ; enddo
      if (nrm2 > 1.0e-30_R8P) ur(:, k) = ur(:, k) / sqrt(nrm2)
   enddo

   ! Step 2: B = X2 V_r Sigma_r^-1 and reduced Koopman matrix Atilde = U_r^T B
   do k = 1_I4P, r
      inv_s = 1.0_R8P / svals(k)
      !$omp parallel do default(none) shared(nd, m, k, snapshots, vr, b_mat, inv_s) private(i, j, acc) schedule(static)
      do i = 1_I4P, nd
         acc = 0.0_R8P
         do j = 1_I4P, m
            acc = acc + snapshots(i, j + 1_I4P) * vr(j, k)
         enddo
         b_mat(i, k) = acc * inv_s
      enddo
      !$omp end parallel do
   enddo
   do j = 1_I4P, r
      do i = 1_I4P, r
         acc = 0.0_R8P
         do k = 1_I4P, nd
            acc = acc + ur(k, i) * b_mat(k, j)
         enddo
         atilde(i, j) = acc
      enddo
   enddo

   ! Step 3: Real nonsymmetric eigenproblem Atilde * W = W * diag(mu) via Householder + Francis QR Schur
   allocate(mu(r), w_eig(r, r), phi(nd, r), amp(r), omg(r))
   call real_nonsym_eigen(atilde, mu, w_eig)

   ! Step 4: Exact (B W / mu) or Projected (U_r W) DMD spatial modes, normalized to unit 2-norm
   do j = 1_I4P, r
      !$omp parallel do default(none) shared(nd, r, j, use_proj, ur, b_mat, w_eig, phi) private(i, k, acc_c) schedule(static)
      do i = 1_I4P, nd
         acc_c = cmplx(0.0_R8P, 0.0_R8P, R8P)
         if (use_proj) then
            do k = 1_I4P, r
               acc_c = acc_c + ur(i, k) * w_eig(k, j)
            enddo
         else
            do k = 1_I4P, r
               acc_c = acc_c + b_mat(i, k) * w_eig(k, j)
            enddo
         endif
         phi(i, j) = acc_c
      enddo
      !$omp end parallel do
      if (.not. use_proj .and. abs(mu(j)) > 1.0e-12_R8P) phi(:, j) = phi(:, j) / mu(j)
      nrm2 = 0.0_R8P
      do i = 1_I4P, nd
         nrm2 = nrm2 + real(phi(i, j) * conjg(phi(i, j)), R8P)
      enddo
      if (nrm2 > 1.0e-30_R8P) phi(:, j) = phi(:, j) / sqrt(nrm2)
      if (abs(mu(j)) > 1.0e-30_R8P) then
         omg(j) = log(mu(j)) / dt
      else
         omg(j) = cmplx(-70.0_R8P / dt, 0.0_R8P, R8P)
      endif
   enddo

   ! Step 5: Optimal initial modal amplitudes b = Phi^+ x_1 via thin complex MGS QR least-squares
   call complex_lsq_mgs(phi, cmplx(snapshots(:, 1), 0.0_R8P, R8P), amp)

   ! Sort DMD modes in descending order of |b_j|
   deallocate(ord) ; allocate(ord(r))
   do i = 1_I4P, r ; ord(i) = i ; enddo
   do i = 1_I4P, r - 1_I4P
      k = i
      do j = i + 1_I4P, r
         if (abs(amp(ord(j))) > abs(amp(ord(k)))) k = j
      enddo
      if (k /= i) then ; l = ord(i) ; ord(i) = ord(k) ; ord(k) = l ; endif
   enddo

   dmd%n_dof = nd ; dmd%n_snap = ns ; dmd%rank = r ; dmd%dt = dt
   allocate(dmd%eigenvalues(r), dmd%omega(r), dmd%growth(r), dmd%freq(r), dmd%amplitudes(r), dmd%modes(nd, r))
   allocate(dmd%svd_energy(m))
   do i = 1_I4P, m
      dmd%svd_energy(i) = max(eval_g(i), 0.0_R8P) ! overwritten below in sorted order
   enddo
   ! Store sorted SVD fractional energies (1..m)
   do i = 1_I4P, m
      if (tot_e > 1.0e-30_R8P) then
         dmd%svd_energy(i) = (svals(i) * svals(i)) / tot_e
      else
         dmd%svd_energy(i) = 0.0_R8P
      endif
   enddo
   do j = 1_I4P, r
      k = ord(j)
      dmd%eigenvalues(j) = mu(k)
      dmd%omega(j)       = omg(k)
      dmd%growth(j)      = real(omg(k), R8P)
      dmd%freq(j)        = aimag(omg(k)) / TWO_PI
      dmd%amplitudes(j)  = amp(k)
      dmd%modes(:, j)    = phi(:, k)
   enddo
   endsubroutine dmd_snapshots

   pure subroutine jacobi_real_sym_eigen(a_in, eval, evec)
   !< Pure-Fortran cyclic Jacobi eigensolver for real symmetric matrix `a_in(n, n)`.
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
   endsubroutine jacobi_real_sym_eigen

   pure subroutine real_nonsym_eigen(a_in, eval, evec)
   !< Pure-Fortran real nonsymmetric eigensolver (`A W = W diag(eval)`):
   !< 1. Householder reduction to upper Hessenberg `H = Q^T A Q`.
   !< 2. Francis implicit double-shift QR iteration to canonical Real Schur Form `T = Q^T A Q`.
   !< 3. Givens triangularization of any real-eigenvalue 2x2 Schur blocks.
   !< 4. Upper quasi-triangular complex back-substitution for right eigenvectors `W = Q Y`.
   real(R8P),    intent(in)  :: a_in(:,:)
   complex(R8P), intent(out) :: eval(:), evec(:,:)
   real(R8P),    allocatable :: h(:,:), q(:,:), v(:)
   complex(R8P), allocatable :: y(:)
   integer(I4P)              :: n, k, i, j, l, nn, iter, tot_iter, nr, k_hi, c0, blk_s
   real(R8P)                 :: eps, hnorm, s_tr, t_det, p, qv, rv, nrm, sg, beta, dot, w_adhoc
   real(R8P)                 :: aa, bb, cc, dd, tr, df, disc, lam1, x1, x2, cs, sn, h1, h2
   complex(R8P)              :: lam, c11, c12, c21, c22, r1, r2, det2, denom, acc
   real(R8P)                 :: v3(3)

   n = size(a_in, 1, kind=I4P)
   if (n == 1_I4P) then
      eval(1) = cmplx(a_in(1, 1), 0.0_R8P, R8P)
      evec(1, 1) = cmplx(1.0_R8P, 0.0_R8P, R8P)
      return
   endif

   allocate(h(n, n), q(n, n), v(n), y(n))
   h = a_in ; q = 0.0_R8P
   do i = 1_I4P, n ; q(i, i) = 1.0_R8P ; enddo
   eps = epsilon(1.0_R8P)
   hnorm = max(sqrt(sum(h * h)), 1.0e-30_R8P)

   ! Stage 1: Householder reduction to upper Hessenberg H = Q^T A Q
   do k = 1_I4P, n - 2_I4P
      nrm = sqrt(sum(h(k + 1_I4P:n, k)**2))
      if (nrm <= 1.0e-300_R8P) cycle
      sg = merge(1.0_R8P, -1.0_R8P, h(k + 1_I4P, k) >= 0.0_R8P)
      v(k + 1_I4P:n) = h(k + 1_I4P:n, k)
      v(k + 1_I4P) = v(k + 1_I4P) + sg * nrm
      beta = sum(v(k + 1_I4P:n)**2)
      if (beta <= 1.0e-300_R8P) cycle
      beta = 2.0_R8P / beta
      do j = k, n
         dot = sum(v(k + 1_I4P:n) * h(k + 1_I4P:n, j))
         h(k + 1_I4P:n, j) = h(k + 1_I4P:n, j) - (beta * dot) * v(k + 1_I4P:n)
      enddo
      h(k + 1_I4P, k) = -sg * nrm
      h(k + 2_I4P:n, k) = 0.0_R8P
      do i = 1_I4P, n
         dot = sum(h(i, k + 1_I4P:n) * v(k + 1_I4P:n))
         h(i, k + 1_I4P:n) = h(i, k + 1_I4P:n) - (beta * dot) * v(k + 1_I4P:n)
         dot = sum(q(i, k + 1_I4P:n) * v(k + 1_I4P:n))
         q(i, k + 1_I4P:n) = q(i, k + 1_I4P:n) - (beta * dot) * v(k + 1_I4P:n)
      enddo
   enddo

   ! Stage 2: Francis implicit double-shift QR iteration to Real Schur Form
   nn = n ; iter = 0_I4P ; tot_iter = 0_I4P
   do while (nn >= 1_I4P .and. tot_iter < 60_I4P * n + 200_I4P)
      l = 1_I4P
      do i = nn, 2_I4P, -1_I4P
         aa = abs(h(i - 1_I4P, i - 1_I4P)) + abs(h(i, i))
         if (aa <= 1.0e-30_R8P * hnorm) aa = hnorm
         if (abs(h(i, i - 1_I4P)) <= eps * aa) then
            h(i, i - 1_I4P) = 0.0_R8P
            l = i
            exit
         endif
      enddo
      if (l == nn) then
         nn = nn - 1_I4P ; iter = 0_I4P ; cycle
      elseif (l == nn - 1_I4P) then
         nn = nn - 2_I4P ; iter = 0_I4P ; cycle
      endif
      iter = iter + 1_I4P ; tot_iter = tot_iter + 1_I4P
      if (iter > 120_I4P) then
         h(nn, nn - 1_I4P) = 0.0_R8P ; nn = nn - 1_I4P ; iter = 0_I4P ; cycle
      endif

      if (mod(iter, 10_I4P) == 0_I4P) then
         w_adhoc = abs(h(nn, nn - 1_I4P)) + abs(h(nn - 1_I4P, nn - 2_I4P))
         s_tr = 1.5_R8P * w_adhoc
         t_det = w_adhoc * w_adhoc
      else
         s_tr = h(nn - 1_I4P, nn - 1_I4P) + h(nn, nn)
         t_det = h(nn - 1_I4P, nn - 1_I4P) * h(nn, nn) - h(nn - 1_I4P, nn) * h(nn, nn - 1_I4P)
      endif

      p  = h(l, l) * h(l, l) + h(l, l + 1_I4P) * h(l + 1_I4P, l) - s_tr * h(l, l) + t_det
      qv = h(l + 1_I4P, l) * (h(l, l) + h(l + 1_I4P, l + 1_I4P) - s_tr)
      rv = h(l + 1_I4P, l) * h(l + 2_I4P, l + 1_I4P)

      do k = l, nn - 1_I4P
         nr = merge(3_I4P, 2_I4P, k < nn - 1_I4P)
         if (k > l) then
            p  = h(k, k - 1_I4P)
            qv = h(k + 1_I4P, k - 1_I4P)
            if (nr == 3_I4P) then
               rv = h(k + 2_I4P, k - 1_I4P)
            else
               rv = 0.0_R8P
            endif
         endif
         nrm = sqrt(p * p + qv * qv + rv * rv)
         if (nrm <= 1.0e-300_R8P) cycle
         p = p / nrm ; qv = qv / nrm ; rv = rv / nrm
         sg = merge(1.0_R8P, -1.0_R8P, p >= 0.0_R8P)
         v3(1) = p + sg ; v3(2) = qv ; v3(3) = merge(rv, 0.0_R8P, nr == 3_I4P)
         beta = sum(v3(1:nr)**2)
         if (beta <= 1.0e-300_R8P) cycle
         beta = 2.0_R8P / beta
         c0 = max(k - 1_I4P, l)
         do j = c0, n
            dot = sum(v3(1:nr) * h(k:k + nr - 1_I4P, j))
            h(k:k + nr - 1_I4P, j) = h(k:k + nr - 1_I4P, j) - (beta * dot) * v3(1:nr)
         enddo
         k_hi = min(k + 3_I4P, nn)
         do i = 1_I4P, k_hi
            dot = sum(h(i, k:k + nr - 1_I4P) * v3(1:nr))
            h(i, k:k + nr - 1_I4P) = h(i, k:k + nr - 1_I4P) - (beta * dot) * v3(1:nr)
         enddo
         do i = 1_I4P, n
            dot = sum(q(i, k:k + nr - 1_I4P) * v3(1:nr))
            q(i, k:k + nr - 1_I4P) = q(i, k:k + nr - 1_I4P) - (beta * dot) * v3(1:nr)
         enddo
         if (k > l) then
            h(k + 1_I4P, k - 1_I4P) = 0.0_R8P
            if (nr == 3_I4P) h(k + 2_I4P, k - 1_I4P) = 0.0_R8P
         endif
      enddo
   enddo

   ! Stage 3: Standardize any 2x2 Schur block with real eigenvalues to upper triangular via Givens rotation
   i = 1_I4P
   do while (i < n)
      if (abs(h(i + 1_I4P, i)) > 0.0_R8P) then
         aa = h(i, i) ; bb = h(i, i + 1_I4P) ; cc = h(i + 1_I4P, i) ; dd = h(i + 1_I4P, i + 1_I4P)
         tr = 0.5_R8P * (aa + dd) ; df = 0.5_R8P * (aa - dd) ; disc = df * df + bb * cc
         if (disc >= 0.0_R8P) then
            lam1 = tr + merge(sqrt(disc), -sqrt(disc), df >= 0.0_R8P)
            if (abs(bb) + abs(aa - lam1) >= abs(cc) + abs(dd - lam1)) then
               x1 = -bb ; x2 = aa - lam1
            else
               x1 = dd - lam1 ; x2 = -cc
            endif
            nrm = sqrt(x1 * x1 + x2 * x2)
            if (nrm > 1.0e-300_R8P) then
               cs = x1 / nrm ; sn = x2 / nrm
               do j = i, n
                  h1 = h(i, j) ; h2 = h(i + 1_I4P, j)
                  h(i, j)         =  cs * h1 + sn * h2
                  h(i + 1_I4P, j) = -sn * h1 + cs * h2
               enddo
               do j = 1_I4P, i + 1_I4P
                  h1 = h(j, i) ; h2 = h(j, i + 1_I4P)
                  h(j, i)         =  cs * h1 + sn * h2
                  h(j, i + 1_I4P) = -sn * h1 + cs * h2
               enddo
               do j = 1_I4P, n
                  h1 = q(j, i) ; h2 = q(j, i + 1_I4P)
                  q(j, i)         =  cs * h1 + sn * h2
                  q(j, i + 1_I4P) = -sn * h1 + cs * h2
               enddo
               h(i + 1_I4P, i) = 0.0_R8P
            endif
         endif
         i = i + 2_I4P
      else
         i = i + 1_I4P
      endif
   enddo

   ! Stage 4: Extract eigenvalues and compute eigenvectors by quasi-triangular back-substitution (W = Q Y)
   i = 1_I4P
   do while (i <= n)
      if (i < n) then
         if (abs(h(i + 1_I4P, i)) > 0.0_R8P) then
            aa = h(i, i) ; bb = h(i, i + 1_I4P) ; cc = h(i + 1_I4P, i) ; dd = h(i + 1_I4P, i + 1_I4P)
            tr = 0.5_R8P * (aa + dd) ; df = 0.5_R8P * (aa - dd) ; disc = max(-(df * df + bb * cc), 0.0_R8P)
            eval(i)         = cmplx(tr,  sqrt(disc), R8P)
            eval(i + 1_I4P) = cmplx(tr, -sqrt(disc), R8P)
            i = i + 2_I4P
            cycle
         endif
      endif
      eval(i) = cmplx(h(i, i), 0.0_R8P, R8P)
      i = i + 1_I4P
   enddo

   j = 1_I4P
   do while (j <= n)
      if (j < n) then
         if (abs(h(j + 1_I4P, j)) > 0.0_R8P) then
            ! Complex conjugate pair at block (j, j+1)
            lam = eval(j)
            y = cmplx(0.0_R8P, 0.0_R8P, R8P)
            c11 = cmplx(h(j, j), 0.0_R8P, R8P) - lam ; c12 = cmplx(h(j, j + 1_I4P), 0.0_R8P, R8P)
            c21 = cmplx(h(j + 1_I4P, j), 0.0_R8P, R8P) ; c22 = cmplx(h(j + 1_I4P, j + 1_I4P), 0.0_R8P, R8P) - lam
            if (abs(c11) + abs(c12) >= abs(c21) + abs(c22)) then
               y(j) = -c12 ; y(j + 1_I4P) = c11
            else
               y(j) = c22 ; y(j + 1_I4P) = -c21
            endif
            blk_s = j - 1_I4P
            call schur_backsub(h, n, j + 1_I4P, blk_s, lam, hnorm, y)
            nrm = sqrt(sum(real(y * conjg(y), R8P)))
            if (nrm > 1.0e-300_R8P) y = y / nrm
            do i = 1_I4P, n
               acc = cmplx(0.0_R8P, 0.0_R8P, R8P)
               do k = 1_I4P, j + 1_I4P ; acc = acc + q(i, k) * y(k) ; enddo
               evec(i, j)         = acc
               evec(i, j + 1_I4P) = conjg(acc)
            enddo
            j = j + 2_I4P
            cycle
         endif
      endif
      ! Real eigenvalue at 1x1 block j
      lam = eval(j)
      y = cmplx(0.0_R8P, 0.0_R8P, R8P)
      y(j) = cmplx(1.0_R8P, 0.0_R8P, R8P)
      call schur_backsub(h, n, j, j - 1_I4P, lam, hnorm, y)
      nrm = sqrt(sum(real(y * conjg(y), R8P)))
      if (nrm > 1.0e-300_R8P) y = y / nrm
      do i = 1_I4P, n
         acc = cmplx(0.0_R8P, 0.0_R8P, R8P)
         do k = 1_I4P, j ; acc = acc + q(i, k) * y(k) ; enddo
         evec(i, j) = acc
      enddo
      j = j + 1_I4P
   enddo
   endsubroutine real_nonsym_eigen

   pure subroutine schur_backsub(h, n, k_top, i_start, lam, hnorm, y)
   !< Back-substitute `(H - lam I) y = 0` upward from row `i_start` down to `1` on quasi-upper-triangular `H`.
   real(R8P),    intent(in)    :: h(:,:)
   integer(I4P), intent(in)    :: n, k_top, i_start
   complex(R8P), intent(in)    :: lam
   real(R8P),    intent(in)    :: hnorm
   complex(R8P), intent(inout) :: y(:)
   integer(I4P)                :: i, l
   complex(R8P)                :: c11, c12, c21, c22, r1, r2, det2, denom
   real(R8P)                   :: floor_v

   floor_v = max(1.0e-15_R8P * hnorm, 1.0e-30_R8P)
   i = i_start
   do while (i >= 1_I4P)
      if (i > 1_I4P) then
         if (abs(h(i, i - 1_I4P)) > 0.0_R8P) then
            r1 = cmplx(0.0_R8P, 0.0_R8P, R8P) ; r2 = cmplx(0.0_R8P, 0.0_R8P, R8P)
            do l = i + 1_I4P, k_top
               r1 = r1 - h(i - 1_I4P, l) * y(l)
               r2 = r2 - h(i,         l) * y(l)
            enddo
            c11 = cmplx(h(i - 1_I4P, i - 1_I4P), 0.0_R8P, R8P) - lam
            c12 = cmplx(h(i - 1_I4P, i),         0.0_R8P, R8P)
            c21 = cmplx(h(i,         i - 1_I4P), 0.0_R8P, R8P)
            c22 = cmplx(h(i,         i),         0.0_R8P, R8P) - lam
            det2 = c11 * c22 - c12 * c21
            if (abs(det2) < floor_v * floor_v) det2 = cmplx(floor_v * floor_v, 0.0_R8P, R8P)
            y(i - 1_I4P) = ( c22 * r1 - c12 * r2) / det2
            y(i)         = (-c21 * r1 + c11 * r2) / det2
            i = i - 2_I4P
            cycle
         endif
      endif
      r1 = cmplx(0.0_R8P, 0.0_R8P, R8P)
      do l = i + 1_I4P, k_top
         r1 = r1 - h(i, l) * y(l)
      enddo
      denom = cmplx(h(i, i), 0.0_R8P, R8P) - lam
      if (abs(denom) < floor_v) denom = cmplx(floor_v, 0.0_R8P, R8P)
      y(i) = r1 / denom
      i = i - 1_I4P
   enddo
   if (n < 0_I4P) y(1) = cmplx(0.0_R8P, 0.0_R8P, R8P)
   endsubroutine schur_backsub

   pure subroutine complex_lsq_mgs(a, rhs, x)
   !< Solve `min_x ||A x - rhs||_2` for tall complex `A(m, r)` via two-pass modified Gram-Schmidt QR.
   complex(R8P), intent(in)  :: a(:,:), rhs(:)
   complex(R8P), intent(out) :: x(:)
   complex(R8P), allocatable :: qm(:,:), rm(:,:), qt_b(:)
   integer(I4P)              :: m, r, i, j, k, pass
   complex(R8P)              :: proj, acc
   real(R8P)                 :: nrm2, r_max

   m = size(a, 1, kind=I4P) ; r = size(a, 2, kind=I4P)
   allocate(qm(m, r), rm(r, r), qt_b(r))
   qm = a ; rm = cmplx(0.0_R8P, 0.0_R8P, R8P)
   do k = 1_I4P, r
      do pass = 1_I4P, 2_I4P
         do j = 1_I4P, k - 1_I4P
            proj = cmplx(0.0_R8P, 0.0_R8P, R8P)
            do i = 1_I4P, m
               proj = proj + conjg(qm(i, j)) * qm(i, k)
            enddo
            rm(j, k) = rm(j, k) + proj
            do i = 1_I4P, m
               qm(i, k) = qm(i, k) - proj * qm(i, j)
            enddo
         enddo
      enddo
      nrm2 = 0.0_R8P
      do i = 1_I4P, m
         nrm2 = nrm2 + real(qm(i, k) * conjg(qm(i, k)), R8P)
      enddo
      nrm2 = sqrt(max(nrm2, 0.0_R8P))
      rm(k, k) = cmplx(nrm2, 0.0_R8P, R8P)
      if (nrm2 > 1.0e-30_R8P) qm(:, k) = qm(:, k) / nrm2
   enddo

   r_max = 1.0e-30_R8P
   do k = 1_I4P, r
      r_max = max(r_max, abs(rm(k, k)))
      acc = cmplx(0.0_R8P, 0.0_R8P, R8P)
      do i = 1_I4P, m
         acc = acc + conjg(qm(i, k)) * rhs(i)
      enddo
      qt_b(k) = acc
   enddo

   x = cmplx(0.0_R8P, 0.0_R8P, R8P)
   do k = r, 1_I4P, -1_I4P
      acc = qt_b(k)
      do j = k + 1_I4P, r
         acc = acc - rm(k, j) * x(j)
      enddo
      if (abs(rm(k, k)) > 1.0e-14_R8P * r_max) then
         x(k) = acc / rm(k, k)
      else
         x(k) = cmplx(0.0_R8P, 0.0_R8P, R8P)
      endif
   enddo
   endsubroutine complex_lsq_mgs

   !--- Script & CLI Command Runner (`temporal spod|dmd ...`) ----------------------------------------------------------

   subroutine run_modal_command(statement, iostat, iomsg)
   !< Execute a `temporal spod|dmd ...` command from `.gp` scripts or the `foresight` CLI.
   character(len=*),              intent(in)  :: statement !< Full command string.
   integer(I4P),                  intent(out) :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg     !< Error diagnostic.
   character(len=:), allocatable              :: words(:), subcmd
   integer(I4P)                               :: nw, idx0

   iostat = 0_I4P ; iomsg = ''
   call split_modal_words(statement, words, nw)
   if (nw < 2_I4P) then
      iostat = 1_I4P ; iomsg = 'temporal modal: expected subcommand (spod, dmd)' ; return
   endif
   idx0 = 1_I4P
   if (modal_lower(words(1)) == 'temporal') idx0 = 2_I4P
   if (idx0 > nw) then
      iostat = 1_I4P ; iomsg = 'temporal modal: expected subcommand (spod, dmd)' ; return
   endif
   subcmd = modal_lower(words(idx0))
   select case (subcmd)
   case ('spod', 'spod_snapshots')
      call run_temp_spod(words, idx0 + 1_I4P, nw, iostat, iomsg)
   case ('dmd', 'dmd_snapshots')
      call run_temp_dmd(words, idx0 + 1_I4P, nw, iostat, iomsg)
   case default
      iostat = 1_I4P ; iomsg = 'temporal modal: unknown subcommand "'//trim(words(idx0))//'"'
   endselect
   endsubroutine run_modal_command

   subroutine run_temp_dmd(words, i0, nw, iostat, iomsg)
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
   type(dmd_result_object)                    :: dmd
   integer(I4P)                               :: i, ax, stride, r_req, ns, k, ndof, u, j
   real(R8P)                                  :: spos, dt, dt_est
   logical                                    :: has_dt, use_proj

   iostat = 0_I4P ; iomsg = ''
   prefix = '' ; fexpr = '' ; outpref = 'dmd'
   ax = 3_I4P ; spos = 0.0_R8P ; stride = 1_I4P ; r_req = 0_I4P ; dt = 1.0_R8P ; has_dt = .false. ; use_proj = .false.
   i = i0
   if (i <= nw) then
      if (modal_lower(words(i)) /= 'run' .and. modal_lower(words(i)) /= 'prefix' .and. &
          modal_lower(words(i)) /= 'field') then
         prefix = trim(words(i)) ; i = i + 1_I4P
      endif
   endif
   do while (i <= nw)
      select case (modal_lower(words(i)))
      case ('run', 'prefix') ; prefix  = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('field')         ; fexpr   = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('output', 'out') ; outpref = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('projected')     ; use_proj = .true. ; i = i + 1_I4P
      case ('axis')
         select case (modal_lower(words(min(i + 1_I4P, nw))))
         case ('x', '1') ; ax = 1_I4P
         case ('y', '2') ; ax = 2_I4P
         case default    ; ax = 3_I4P
         endselect
         i = i + 2_I4P
      case ('pos', 'at')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) spos ; i = i + 2_I4P
      case ('stride')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) stride ; i = i + 2_I4P
      case ('dt')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) dt ; has_dt = .true. ; i = i + 2_I4P
      case ('rank', 'modes')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) r_req ; i = i + 2_I4P
      case default ; i = i + 1_I4P
      endselect
      if (iostat /= 0_I4P) then
         iomsg = 'temporal dmd: invalid numeric argument' ; return
      endif
   enddo
   if (len_trim(prefix) == 0 .or. len_trim(fexpr) == 0) then
      iostat = 1_I4P ; iomsg = 'temporal dmd: requires checkpoint prefix and field expression' ; return
   endif
   call discover_checkpoints(prefix, files, iters, times, iostat, iomsg, step_stride=max(stride, 1_I4P))
   if (iostat /= 0_I4P) return
   ns = size(files, kind=I4P)
   if (ns < 3_I4P) then
      iostat = 1_I4P ; iomsg = 'temporal dmd: need at least 3 checkpoints' ; return
   endif
   if (.not. has_dt) then
      dt_est = (times(ns) - times(1)) / real(ns - 1_I4P, R8P)
      if (dt_est > 1.0e-15_R8P) dt = dt_est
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
         iostat = 1_I4P ; iomsg = 'temporal dmd: snapshot grid size changed across series' ; return
      endif
      snaps(:, k) = reshape(pl%values, [ndof])
   enddo
   if (r_req > 0_I4P) then
      call dmd_snapshots(snaps, dt, dmd, rank=r_req, projected=use_proj)
   else
      call dmd_snapshots(snaps, dt, dmd, projected=use_proj)
   endif
   if (len_trim(outpref) > 0) then
      open(newunit=u, file=trim(outpref)//'_dmd_spectrum.csv', status='replace', action='write', iostat=iostat)
      if (iostat /= 0_I4P) then
         iomsg = 'temporal dmd: cannot write '//trim(outpref)//'_dmd_spectrum.csv' ; return
      endif
      write(u, '(A)') '# mode,freq_hz,growth_rate,mu_re,mu_im,amp_abs,amp_re,amp_im'
      do j = 1_I4P, dmd%rank
         write(u, '(I0,7(",",ES24.16E3))') j, dmd%freq(j), dmd%growth(j), &
            real(dmd%eigenvalues(j), R8P), aimag(dmd%eigenvalues(j)), &
            abs(dmd%amplitudes(j)), real(dmd%amplitudes(j), R8P), aimag(dmd%amplitudes(j))
      enddo
      close(u)
   endif
   call dmd%free()
   endsubroutine run_temp_dmd

   subroutine run_temp_spod(words, i0, nw, iostat, iomsg)
   character(len=*),              intent(in)  :: words(:)
   integer(I4P),                  intent(in)  :: i0, nw
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   character(len=:), allocatable              :: prefix, fexpr, outpref, win_s
   character(len=FILE_NAME_LEN), allocatable  :: files(:)
   integer(I8P),                 allocatable  :: iters(:)
   real(R8P),                    allocatable  :: times(:), snaps(:,:)
   type(mesh_object)                          :: mesh
   type(xh5f_object)                          :: xh
   type(mesh_plane)                           :: pl
   type(spod_result_object)                   :: spod
   integer(I4P)                               :: i, ax, stride, nmodes, nperseg, noverlap, ns, k, ndof, u, kf, m
   real(R8P)                                  :: spos, fs, dt_est
   logical                                    :: has_fs, has_ov

   iostat = 0_I4P ; iomsg = ''
   prefix = '' ; fexpr = '' ; outpref = 'spod' ; win_s = 'hann'
   ax = 3_I4P ; spos = 0.0_R8P ; stride = 1_I4P ; nmodes = 0_I4P ; nperseg = 0_I4P ; noverlap = 0_I4P
   fs = 1.0_R8P ; has_fs = .false. ; has_ov = .false.
   i = i0
   if (i <= nw) then
      if (modal_lower(words(i)) /= 'run' .and. modal_lower(words(i)) /= 'prefix' .and. &
          modal_lower(words(i)) /= 'field') then
         prefix = trim(words(i)) ; i = i + 1_I4P
      endif
   endif
   do while (i <= nw)
      select case (modal_lower(words(i)))
      case ('run', 'prefix') ; prefix  = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('field')         ; fexpr   = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('output', 'out') ; outpref = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('window', 'win') ; win_s   = modal_lower(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('axis')
         select case (modal_lower(words(min(i + 1_I4P, nw))))
         case ('x', '1') ; ax = 1_I4P
         case ('y', '2') ; ax = 2_I4P
         case default    ; ax = 3_I4P
         endselect
         i = i + 2_I4P
      case ('pos', 'at')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) spos ; i = i + 2_I4P
      case ('stride')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) stride ; i = i + 2_I4P
      case ('fs', 'rate')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) fs ; has_fs = .true. ; i = i + 2_I4P
      case ('nperseg', 'seg')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) nperseg ; i = i + 2_I4P
      case ('noverlap', 'overlap')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) noverlap ; has_ov = .true. ; i = i + 2_I4P
      case ('modes', 'n_modes')
         read(words(min(i + 1_I4P, nw)), *, iostat=iostat) nmodes ; i = i + 2_I4P
      case default ; i = i + 1_I4P
      endselect
      if (iostat /= 0_I4P) then
         iomsg = 'temporal spod: invalid numeric argument' ; return
      endif
   enddo
   if (len_trim(prefix) == 0 .or. len_trim(fexpr) == 0) then
      iostat = 1_I4P ; iomsg = 'temporal spod: requires checkpoint prefix and field expression' ; return
   endif
   call discover_checkpoints(prefix, files, iters, times, iostat, iomsg, step_stride=max(stride, 1_I4P))
   if (iostat /= 0_I4P) return
   ns = size(files, kind=I4P)
   if (ns < 4_I4P) then
      iostat = 1_I4P ; iomsg = 'temporal spod: need at least 4 checkpoints' ; return
   endif
   if (.not. has_fs) then
      dt_est = (times(ns) - times(1)) / real(ns - 1_I4P, R8P)
      if (dt_est > 1.0e-15_R8P) fs = 1.0_R8P / dt_est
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
         iostat = 1_I4P ; iomsg = 'temporal spod: snapshot grid size changed across series' ; return
      endif
      snaps(:, k) = reshape(pl%values, [ndof])
   enddo

   if (nperseg > 0_I4P .and. has_ov .and. nmodes > 0_I4P) then
      call spod_snapshots(snaps, fs, spod, nperseg=nperseg, noverlap=noverlap, window=win_s, n_modes=nmodes)
   elseif (nperseg > 0_I4P .and. nmodes > 0_I4P) then
      call spod_snapshots(snaps, fs, spod, nperseg=nperseg, window=win_s, n_modes=nmodes)
   elseif (nperseg > 0_I4P) then
      call spod_snapshots(snaps, fs, spod, nperseg=nperseg, window=win_s)
   elseif (nmodes > 0_I4P) then
      call spod_snapshots(snaps, fs, spod, window=win_s, n_modes=nmodes)
   else
      call spod_snapshots(snaps, fs, spod, window=win_s)
   endif

   if (len_trim(outpref) > 0) then
      open(newunit=u, file=trim(outpref)//'_spod_eigs.csv', status='replace', action='write', iostat=iostat)
      if (iostat /= 0_I4P) then
         iomsg = 'temporal spod: cannot write '//trim(outpref)//'_spod_eigs.csv' ; return
      endif
      write(u, '(A)') '# freq,lambda_1..lambda_k'
      do kf = 1_I4P, spod%n_freq
         write(u, '(ES24.16E3)', advance='no') spod%freq(kf)
         do m = 1_I4P, spod%n_modes
            write(u, '(",",ES24.16E3)', advance='no') spod%eigenvalues(kf, m)
         enddo
         write(u, '(A)') ''
      enddo
      close(u)
      open(newunit=u, file=trim(outpref)//'_spod_energy.csv', status='replace', action='write', iostat=iostat)
      if (iostat /= 0_I4P) then
         iomsg = 'temporal spod: cannot write '//trim(outpref)//'_spod_energy.csv' ; return
      endif
      write(u, '(A)') '# freq,efrac_1..efrac_k'
      do kf = 1_I4P, spod%n_freq
         write(u, '(ES24.16E3)', advance='no') spod%freq(kf)
         do m = 1_I4P, spod%n_modes
            write(u, '(",",ES24.16E3)', advance='no') spod%energy_frac(kf, m)
         enddo
         write(u, '(A)') ''
      enddo
      close(u)
   endif
   call spod%free()
   endsubroutine run_temp_spod

   !--- Helpers --------------------------------------------------------------------------------------------------------

   pure subroutine complex_part_array(z, pmode, vals)
   !< Extract `'real'`, `'imag'`, `'abs'`, or `'phase'` scalar array from complex mode vector `z`.
   complex(R8P),           intent(in)  :: z(:)
   character(len=*),       intent(in)  :: pmode
   real(R8P), allocatable, intent(out) :: vals(:)
   integer(I4P)                        :: i, n

   n = size(z, kind=I4P)
   allocate(vals(n))
   select case (trim(pmode))
   case ('imag', 'im')
      do i = 1_I4P, n ; vals(i) = aimag(z(i)) ; enddo
   case ('abs', 'mag', 'amp')
      do i = 1_I4P, n ; vals(i) = abs(z(i)) ; enddo
   case ('phase', 'arg')
      do i = 1_I4P, n ; vals(i) = atan2(aimag(z(i)), real(z(i), R8P)) ; enddo
   case default
      do i = 1_I4P, n ; vals(i) = real(z(i), R8P) ; enddo
   endselect
   endsubroutine complex_part_array

   subroutine split_modal_words(line, words, nw)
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
   endsubroutine split_modal_words

   pure function modal_lower(s) result(r)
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
   endfunction modal_lower
endmodule foresight_modal
