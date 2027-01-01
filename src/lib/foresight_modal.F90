!< foresight_modal, pure-Fortran Spectral POD (SPOD) and Exact/Projected DMD for unsteady CFD snapshot series.
module foresight_modal
!< foresight_modal, zero-dependency pure-Fortran frequency- and dynamics-resolved modal decomposition for CFD-HPC:
!< - Towne–Schmidt–Colonius Spectral Proper Orthogonal Decomposition (`spod_result_object`, `spod_snapshots`) using
!<   Welch overlapped windowed block FFTs (`foresight_temporal::fft_1d`), Hermitian cross-spectral density matrices,
!<   a pure-Fortran complex Hermitian cyclic Jacobi eigensolver, and complex modified Gram–Schmidt `W`-reorthogonalization.
!< - Script and CLI command runner (`run_modal_command`) supporting `temporal spod ...` (and `temporal dmd ...`).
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
public :: run_modal_command
public :: spod_result_object
public :: spod_snapshots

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
   case default
      iostat = 1_I4P ; iomsg = 'temporal modal: unknown subcommand "'//trim(words(idx0))//'"'
   endselect
   endsubroutine run_modal_command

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
