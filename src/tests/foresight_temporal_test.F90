!< foresight_temporal_test, verification of Chan-Welford stats, radix-2/Bluestein FFT, Welch PSD, and Sirovich POD.
program foresight_temporal_test
!< Verifies Step 4.1 (`foresight_temporal`):
!< 1. Streaming Chan–Welford scalar mean/RMS + 3D velocity Reynolds stresses & TKE with `1e6` DC offset (`<= 1e-11`).
!< 2. `fft_1d` forward/inverse round-trip and Parseval identity for power-of-2 (`N=256`) and prime (`N=127`) (`<= 1e-12`).
!< 3. `welch_psd` multi-tone sine signal: peak frequency within `df/2` and integrated variance within `2%`.
!< 4. `pod_snapshots` weighted 3-mode wave: `||Phi^T W Phi - I||_inf <= 1e-13`, top-3 energy `> 99.9999%`,
!<    reconstruction `<= 1e-12`, plus `mode_to_plane`, `mode_to_volume`, and `write_mode_vtk` round-trip.
!< 5. `temporal_stats_series` streaming over a multi-checkpoint VTK series (`discover_checkpoints` + `mesh_plane`).
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
use foresight_io_vtk, only : read_vtk, write_vtk
use foresight_mesh, only : mesh_object
use foresight_mesh_slice, only : mesh_plane
use foresight_script, only : script_object
use foresight_temporal, only : coherence_1d, cross_psd, fft_1d, pod_result_object, pod_snapshots, &
                               run_temporal_command, temporal_stats_object, temporal_stats_series, welch_psd
use foresight_volume, only : volume_object
use penf, only : I4P, I8P, R8P

implicit none
integer(I4P) :: nfail

nfail = 0_I4P
call check_welford_dc_offset(nfail)
call check_fft_radix2_and_prime(nfail)
call check_welch_psd(nfail)
call check_pod_3mode_and_export(nfail)
call check_temporal_series_stream(nfail)
call check_temporal_script_and_cmd(nfail)
call check_cross_psd_coherence(nfail)

if (nfail /= 0_I4P) then
   print '(A,I0,A)', 'foresight_temporal_test: FAILED (', nfail, ' failures)'
   error stop 'foresight_temporal_test failed'
endif
print '(A)', 'foresight_temporal_test: all 7 checks passed.'

contains
   subroutine check_welford_dc_offset(nfail)
   !< Verify Chan–Welford online mean/RMS and symmetric Reynolds stresses + TKE under `1e6` DC offset (`<= 1e-11`).
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: ND = 16_I4P, NS = 200_I4P
   real(R8P),    parameter     :: PI = acos(-1.0_R8P), DC = 1.0e6_R8P
   type(temporal_stats_object) :: acc
   real(R8P)                   :: s(ND), u(ND), v(ND), w(ND), ph
   real(R8P)                   :: s_all(NS), u_all(NS), v_all(NS), w_all(NS)
   real(R8P)                   :: ref_m, ref_rms, ref_uu, ref_vv, ref_ww, ref_uv, ref_uw, ref_vw, ref_tke
   real(R8P)                   :: um_ref, vm_ref, wm_ref
   real(R8P), allocatable      :: m(:), r(:), um(:,:), rey(:,:), tke(:)
   real(R8P)                   :: err_m, err_r, err_rey, err_tke
   integer(I4P)                :: k, i

   call acc%init(ND, has_velocity=.true.)
   do k = 1_I4P, NS
      ph = 2.0_R8P * PI * real(k - 1_I4P, R8P) / real(NS, R8P)
      s_all(k) = DC + 1.5_R8P * sin(ph) + 0.5_R8P * cos(2.0_R8P * ph)
      u_all(k) = DC + 2.0_R8P * cos(ph)
      v_all(k) = -DC + 1.2_R8P * cos(ph) + 0.8_R8P * sin(ph)
      w_all(k) = 0.5_R8P * DC + 0.6_R8P * sin(ph)
      do i = 1_I4P, ND
         s(i) = s_all(k) ; u(i) = u_all(k) ; v(i) = v_all(k) ; w(i) = w_all(k)
      enddo
      call acc%update_scalar(s)
      call acc%update_velocity(u, v, w)
   enddo
   call acc%finalize(mean=m, rms=r, umean=um, reynolds=rey, tke=tke, unbiased=.false.)

   ! Exact two-pass reference on the same IEEE-754 1e6-offset samples (eliminates input-rounding floor)
   ref_m   = sum(s_all) / real(NS, R8P)
   ref_rms = sqrt(sum((s_all - ref_m)**2) / real(NS, R8P))
   um_ref  = sum(u_all) / real(NS, R8P)
   vm_ref  = sum(v_all) / real(NS, R8P)
   wm_ref  = sum(w_all) / real(NS, R8P)
   ref_uu  = sum((u_all - um_ref)**2) / real(NS, R8P)
   ref_vv  = sum((v_all - vm_ref)**2) / real(NS, R8P)
   ref_ww  = sum((w_all - wm_ref)**2) / real(NS, R8P)
   ref_uv  = sum((u_all - um_ref) * (v_all - vm_ref)) / real(NS, R8P)
   ref_uw  = sum((u_all - um_ref) * (w_all - wm_ref)) / real(NS, R8P)
   ref_vw  = sum((v_all - vm_ref) * (w_all - wm_ref)) / real(NS, R8P)
   ref_tke = 0.5_R8P * (ref_uu + ref_vv + ref_ww)

   err_m   = maxval(abs(m - ref_m)) / DC
   err_r   = maxval(abs(r - ref_rms)) / ref_rms
   err_rey = maxval(abs(rey(1, :) - ref_uu)) + maxval(abs(rey(2, :) - ref_vv)) + maxval(abs(rey(3, :) - ref_ww)) + &
             maxval(abs(rey(4, :) - ref_uv)) + maxval(abs(rey(5, :) - ref_uw)) + maxval(abs(rey(6, :) - ref_vw))
   err_tke = maxval(abs(tke - ref_tke)) / ref_tke

   if (max(err_m, err_r, err_rey, err_tke) > 1.0e-11_R8P) then
      print '(A,4ES12.4)', 'FAIL check_welford_dc_offset:', err_m, err_r, err_rey, err_tke
      nfail = nfail + 1_I4P
   else
      print '(A,4ES10.2)', '  ok Chan-Welford (1e6 DC): err(mean,rms,rey,tke)=', err_m, err_r, err_rey, err_tke
   endif
   endsubroutine check_welford_dc_offset

   subroutine check_fft_radix2_and_prime(nfail)
   !< Verify `fft_1d` round-trip and Parseval energy identity for `N = 256` (radix-2) and prime `N = 127` (Bluestein).
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: LENS(2) = [256_I4P, 127_I4P]
   complex(R8P), allocatable   :: x(:), y(:), z(:)
   real(R8P)                   :: e_time, e_freq, err_rt, err_par, t
   integer(I4P)                :: ic, n, k

   do ic = 1_I4P, 2_I4P
      n = LENS(ic)
      allocate(x(n))
      do k = 1_I4P, n
         t = real(k - 1_I4P, R8P) / real(n, R8P)
         x(k) = cmplx(cos(14.0_R8P * t) + 0.35_R8P * sin(31.0_R8P * t), 0.7_R8P * sin(9.0_R8P * t) - 0.2_R8P, R8P)
      enddo
      call fft_1d(x, y, inverse=.false.)
      call fft_1d(y, z, inverse=.true.)
      err_rt = maxval(abs(z - x))
      e_time = sum(real(x * conjg(x), R8P))
      e_freq = sum(real(y * conjg(y), R8P)) / real(n, R8P)
      err_par = abs(e_time - e_freq) / max(e_time, 1.0e-30_R8P)
      if (err_rt > 1.0e-12_R8P .or. err_par > 1.0e-12_R8P) then
         print '(A,I4,2ES12.4)', 'FAIL check_fft_radix2_and_prime:', n, err_rt, err_par
         nfail = nfail + 1_I4P ; deallocate(x) ; return
      endif
      deallocate(x)
   enddo
   print '(A,2ES10.2)', '  ok FFT (N=256 radix-2 & N=127 Bluestein): roundtrip & Parseval <=', err_rt, err_par
   endsubroutine check_fft_radix2_and_prime

   subroutine check_welch_psd(nfail)
   !< Verify `welch_psd` peak frequency (`<= df/2`) and integrated variance power (`<= 2%`) on a multi-tone signal.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: NS = 4096_I4P, NSEG = 512_I4P
   real(R8P),    parameter     :: PI = acos(-1.0_R8P), FS = 1024.0_R8P, F1 = 128.0_R8P, F2 = 280.0_R8P
   real(R8P)                   :: sig(NS), t, df, f_peak, p_int, var_sig, rel_var
   real(R8P), allocatable      :: freq(:), psd(:)
   integer(I4P)                :: k, ipk

   do k = 1_I4P, NS
      t = real(k - 1_I4P, R8P) / FS
      sig(k) = 5.0_R8P + 2.0_R8P * sin(2.0_R8P * PI * F1 * t) + 0.7_R8P * cos(2.0_R8P * PI * F2 * t)
   enddo
   call welch_psd(sig, FS, freq, psd, nperseg=NSEG, noverlap=NSEG / 2_I4P, window='hann')
   df = freq(2) - freq(1)
   ipk = maxloc(psd, dim=1)
   f_peak = freq(ipk)
   ! Trapezoidal integral of one-sided PSD equals signal variance
   p_int = df * (0.5_R8P * psd(1) + sum(psd(2:size(psd) - 1)) + 0.5_R8P * psd(size(psd)))
   var_sig = sum((sig - sum(sig) / real(NS, R8P))**2) / real(NS, R8P)
   rel_var = abs(p_int - var_sig) / var_sig

   if (abs(f_peak - F1) > 0.5_R8P * df + 1.0e-12_R8P .or. rel_var > 0.02_R8P) then
      print '(A,4ES12.4)', 'FAIL check_welch_psd:', f_peak, F1, df, rel_var
      nfail = nfail + 1_I4P
   else
      print '(A,F6.1,A,F6.3,A)', '  ok Welch PSD: f_peak=', f_peak, ' Hz (exact 128.0), var_rel_err=', 100.0_R8P * rel_var, '%'
   endif
   endsubroutine check_welch_psd

   subroutine check_pod_3mode_and_export(nfail)
   !< Verify weighted 3-mode Sirovich POD: `||Phi^T W Phi - I||_inf <= 1e-13`, top-3 energy > 99.9999%,
   !< rank-3 reconstruction `<= 1e-12`, and `mode_to_plane` / `mode_to_volume` / `write_mode_vtk` round-trip.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: NX = 12_I4P, NY = 8_I4P, NZ = 4_I4P, ND = NX * NY * NZ, NS = 24_I4P
   real(R8P),    parameter     :: PI = acos(-1.0_R8P)
   real(R8P)                   :: snaps(ND, NS), w(ND), phi1(ND), phi2(ND), phi3(ND), x, y, z, t
   type(pod_result_object)     :: pod
   type(mesh_plane)            :: tpl, mpl
   type(volume_object)         :: tvol, mvol
   type(mesh_object)           :: loaded
   real(R8P), allocatable      :: rec(:)
   real(R8P)                   :: g_err, rec_err, e3, dotv, vtk_err
   integer(I4P)                :: i, j, k, idx, s, a, b, ios
   character(len=:), allocatable :: msg
   character(len=*), parameter :: VTK_OUT = 'foresight_temporal_pod_mode.vti'

   idx = 0_I4P
   do k = 1_I4P, NZ
      z = real(k - 1_I4P, R8P) / real(NZ, R8P)
      do j = 1_I4P, NY
         y = real(j - 1_I4P, R8P) / real(NY, R8P)
         do i = 1_I4P, NX
            x = real(i - 1_I4P, R8P) / real(NX, R8P)
            idx = idx + 1_I4P
            w(idx) = 0.5_R8P + x + 0.3_R8P * y
            phi1(idx) = sin(2.0_R8P * PI * x) * cos(PI * y) * (1.0_R8P + 0.2_R8P * z)
            phi2(idx) = cos(2.0_R8P * PI * x) * sin(2.0_R8P * PI * y)
            phi3(idx) = sin(4.0_R8P * PI * x) * cos(2.0_R8P * PI * z)
         enddo
      enddo
   enddo
   do s = 1_I4P, NS
      t = 2.0_R8P * PI * real(s - 1_I4P, R8P) / real(NS, R8P)
      snaps(:, s) = 2.5_R8P + 3.0_R8P * cos(t) * phi1 + 1.4_R8P * sin(2.0_R8P * t) * phi2 + &
                    0.5_R8P * cos(3.0_R8P * t + 0.4_R8P) * phi3
   enddo

   call pod_snapshots(snaps, pod, weights=w, n_modes=6_I4P, subtract_mean=.true.)
   e3 = pod%cum_energy(3)
   ! Check W-orthonormality of active modes 1..3
   g_err = 0.0_R8P
   do b = 1_I4P, 3_I4P
      do a = 1_I4P, 3_I4P
         dotv = sum(w * pod%modes(:, a) * pod%modes(:, b))
         g_err = max(g_err, abs(dotv - merge(1.0_R8P, 0.0_R8P, a == b)))
      enddo
   enddo
   rec_err = 0.0_R8P
   do s = 1_I4P, NS
      call pod%reconstruct(s, rec, n_modes=3_I4P)
      rec_err = max(rec_err, maxval(abs(rec - snaps(:, s))))
   enddo

   ! Verify export helpers: volume, plane (2D slice size), and VTK .vti round-trip
   call tvol%init(NX, NY, NZ, [0.0_R8P, 0.0_R8P, 0.0_R8P], [0.1_R8P, 0.1_R8P, 0.1_R8P])
   call pod%mode_to_volume(1_I4P, tvol, mvol)
   call pod%write_mode_vtk(1_I4P, VTK_OUT, NX, NY, NZ, [0.0_R8P, 0.0_R8P, 0.0_R8P], [0.1_R8P, 0.1_R8P, 0.1_R8P], &
                           ios, msg, mode_name='phi1')
   if (ios == 0_I4P) call read_vtk(VTK_OUT, loaded, ios, msg)
   vtk_err = 1.0_R8P
   if (ios == 0_I4P) vtk_err = maxval(abs(reshape(loaded%blocks(1)%fields(1)%v, [ND]) - pod%modes(:, 1)))
   call delete_file(VTK_OUT)

   ! Also verify mode_to_plane on a 2D slice POD
   tpl%n = [NX, NY] ; tpl%lo = [0.0_R8P, 0.0_R8P] ; tpl%spacing = [0.1_R8P, 0.1_R8P]
   allocate(tpl%values(NX, NY)) ; tpl%values = 0.0_R8P
   call pod_snapshots(snaps(1:NX * NY, :), pod, n_modes=3_I4P)
   call pod%mode_to_plane(1_I4P, tpl, mpl)

   if (g_err > 1.0e-13_R8P .or. e3 <= 0.999999_R8P .or. rec_err > 1.0e-12_R8P .or. &
       ios /= 0_I4P .or. vtk_err > 1.0e-12_R8P .or. .not. all(ieee_is_finite(mpl%values)) .or. &
       .not. all(ieee_is_finite(mvol%v))) then
      print '(A,4ES12.4,I4)', 'FAIL check_pod_3mode_and_export:', g_err, 1.0_R8P - e3, rec_err, vtk_err, ios
      nfail = nfail + 1_I4P
   else
      print '(A,ES9.2,A,F10.7,A,ES9.2)', '  ok Sirovich POD: ||Phi^T W Phi-I||=', g_err, &
            ' E3=', e3, ' rec_err=', rec_err
   endif
   endsubroutine check_pod_3mode_and_export

   subroutine check_temporal_series_stream(nfail)
   !< Verify `temporal_stats_series` streaming over 4 VTK `.vti` checkpoints via `discover_checkpoints`.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: NX = 8_I4P, NY = 6_I4P, NS = 4_I4P
   type(mesh_object)           :: mesh
   type(mesh_plane)            :: mp, rp
   real(R8P)                   :: r(NX, NY, 1), vals(NS)
   character(len=64)           :: fname
   character(len=:), allocatable :: msg
   integer(I4P)                :: s, n_snap, ios
   real(R8P)                   :: m_ex, r_ex, err_m, err_r

   vals = [10.0_R8P, 12.0_R8P, 14.0_R8P, 16.0_R8P]
   do s = 1_I4P, NS
      call mesh%init(1_I4P, ['r'], null_axis=[.false., .false., .true.], time=real(s, R8P), iteration=int(s, 8))
      call mesh%set_block(1_I4P, 'b1', [0.0_R8P, 0.0_R8P, 0.0_R8P], [0.2_R8P, 0.2_R8P, 0.2_R8P], [NX, NY, 1_I4P], &
                          iostat=ios, iomsg=msg)
      r = vals(s)
      call mesh%set_field(1_I4P, 'r', r, ios, msg)
      write(fname, '(A,I4.4,A)') 'foresight_tseries_', s, '.vti'
      call write_vtk(trim(fname), mesh, ios, msg)
   enddo

   call temporal_stats_series('foresight_tseries', 'r', mp, rp, n_snap, ios, msg, &
                              null_axis=[.false., .false., .true.], unbiased=.false.)
   do s = 1_I4P, NS
      write(fname, '(A,I4.4,A)') 'foresight_tseries_', s, '.vti'
      call delete_file(trim(fname))
   enddo
   m_ex = 13.0_R8P ; r_ex = sqrt(5.0_R8P)
   if (ios /= 0_I4P .or. n_snap /= NS) then
      print '(A,2I4,1X,A)', 'FAIL check_temporal_series_stream:', ios, n_snap, trim(msg)
      nfail = nfail + 1_I4P ; return
   endif
   err_m = maxval(abs(mp%values - m_ex))
   err_r = maxval(abs(rp%values - r_ex))
   if (err_m > 1.0e-12_R8P .or. err_r > 1.0e-12_R8P) then
      print '(A,2ES12.4)', 'FAIL check_temporal_series_stream (vals):', err_m, err_r
      nfail = nfail + 1_I4P
   else
      print '(A,I0,A,2ES9.2)', '  ok Streaming checkpoint series: snaps=', n_snap, ' err(mean,rms)=', err_m, err_r
   endif
   endsubroutine check_temporal_series_stream

   subroutine check_temporal_script_and_cmd(nfail)
   !< Verify `temporal psd`, `temporal stats`, and `temporal pod` via `script_object` and `run_temporal_command`.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: NSIG = 256_I4P, NX = 6_I4P, NY = 4_I4P, NSNAP = 4_I4P
   real(R8P),    parameter     :: PI = acos(-1.0_R8P), FS = 128.0_R8P
   character(len=*), parameter :: FPROBE = 'foresight_tcmd_probe.csv'
   character(len=*), parameter :: FPSD   = 'foresight_tcmd_psd.csv'
   character(len=*), parameter :: FSTAT  = 'foresight_tcmd_stats.csv'
   character(len=*), parameter :: FPOD   = 'foresight_tcmd_pod'
   type(script_object)         :: scr
   type(mesh_object)           :: mesh
   real(R8P)                   :: sig(NSIG), f_val, p_val, err_psd, r_blk(NX, NY, 1)
   real(R8P), allocatable      :: freq_ref(:), psd_ref(:)
   character(len=64)           :: fname, hdr
   character(len=:), allocatable :: msg
   integer(I4P)                :: i, s, u, ios, k, n_psd, n_st, n_en
   real(R8P)                   :: c1, c2, c3, c4

   ! 1. Write a 1D probe signal and compare `temporal psd` CSV against direct `welch_psd`
   open(newunit=u, file=FPROBE, status='replace', action='write')
   write(u, '(A)') '# t,signal'
   do i = 1_I4P, NSIG
      sig(i) = sin(2.0_R8P * PI * 16.0_R8P * real(i - 1_I4P, R8P) / FS)
      write(u, '(ES24.16E3,",",ES24.16E3)') real(i - 1_I4P, R8P) / FS, sig(i)
   enddo
   close(u)
   call welch_psd(sig, FS, freq_ref, psd_ref, nperseg=64_I4P, window='hann')

   call scr%init('foresight_tcmd_dummy.html')
   call scr%run_text('temporal psd "'//FPROBE//'" col 2 fs 128 nperseg 64 window hann output "'//FPSD//'"', ios, msg)
   err_psd = 1.0_R8P ; n_psd = 0_I4P
   if (ios == 0_I4P) then
      err_psd = 0.0_R8P
      open(newunit=u, file=FPSD, status='old', action='read')
      read(u, '(A)') hdr
      do k = 1_I4P, size(freq_ref)
         read(u, *, iostat=ios) f_val, p_val
         if (ios /= 0_I4P) exit
         n_psd = n_psd + 1_I4P
         err_psd = max(err_psd, abs(f_val - freq_ref(k)), abs(p_val - psd_ref(k)))
      enddo
      close(u)
   endif

   ! 2. Write 4 checkpoints and run `temporal stats` + `temporal pod`
   do s = 1_I4P, NSNAP
      call mesh%init(1_I4P, ['r'], time=real(s, R8P), iteration=int(s, 8))
      call mesh%set_block(1_I4P, 'b1', [0.0_R8P, 0.0_R8P, -0.1_R8P], [0.2_R8P, 0.2_R8P, 0.2_R8P], [NX, NY, 1_I4P], &
                          iostat=ios, iomsg=msg)
      do i = 1_I4P, NX
         r_blk(i, :, 1) = real(s, R8P) + 0.5_R8P * sin(real(i + s, R8P))
      enddo
      call mesh%set_field(1_I4P, 'r', r_blk, ios, msg)
      write(fname, '(A,I4.4,A)') 'foresight_tcmd_ck_', s, '.vti'
      call write_vtk(trim(fname), mesh, ios, msg)
   enddo

   call run_temporal_command('temporal stats "foresight_tcmd_ck" field "r" axis z pos 0.0 output "'//FSTAT//'"', ios, msg)
   n_st = 0_I4P
   if (ios == 0_I4P) then
      open(newunit=u, file=FSTAT, status='old', action='read')
      read(u, '(A)') hdr
      do
         read(u, *, iostat=ios) c1, c2, c3, c4
         if (ios /= 0_I4P) exit
         n_st = n_st + 1_I4P
      enddo
      close(u)
      ios = 0_I4P
   endif

   if (ios == 0_I4P) then
      call run_temporal_command('temporal pod "foresight_tcmd_ck" field "r" axis z pos 0.0 modes 3 output "'//FPOD//'"', ios, msg)
   endif
   n_en = 0_I4P
   if (ios == 0_I4P) then
      open(newunit=u, file=FPOD//'_energy.csv', status='old', action='read')
      read(u, '(A)') hdr
      do
         read(u, *, iostat=ios) k, c1, c2, c3
         if (ios /= 0_I4P) exit
         n_en = n_en + 1_I4P
      enddo
      close(u)
      ios = 0_I4P
   endif

   call delete_file(FPROBE) ; call delete_file(FPSD) ; call delete_file(FSTAT)
   call delete_file(FPOD//'_energy.csv') ; call delete_file(FPOD//'_coeffs.csv')
   do s = 1_I4P, NSNAP
      write(fname, '(A,I4.4,A)') 'foresight_tcmd_ck_', s, '.vti'
      call delete_file(trim(fname))
   enddo

   if (ios /= 0_I4P .or. n_psd /= size(freq_ref) .or. err_psd > 1.0e-12_R8P .or. n_st /= NX * NY .or. n_en /= 3_I4P) then
      print '(A,4I6,ES12.4)', 'FAIL check_temporal_script_and_cmd: ', ios, n_psd, n_st, n_en, err_psd
      nfail = nfail + 1_I4P
   else
      print '(A,3I5,ES9.2)', '  ok temporal script/CLI (psd+stats+pod): n_psd,n_st,n_modes,err=', n_psd, n_st, n_en, err_psd
   endif
   endsubroutine check_temporal_script_and_cmd

   subroutine check_cross_psd_coherence(nfail)
   !< Verify `cross_psd`, `coherence_1d` (exact delay phase <= 1e-12, coherent tones >= 0.999, uncorrelated noise <= 0.08)
   !< and `temporal coherence` CLI/script runner.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: N = 4096_I4P, NSEG = 128_I4P
   real(R8P),    parameter     :: PI = acos(-1.0_R8P), FS = 128.0_R8P, F1 = 16.0_R8P, F2 = 40.0_R8P
   real(R8P),    parameter     :: TAU = 1.0_R8P / 128.0_R8P, PHI2 = PI / 3.0_R8P
   real(R8P)                   :: sx(N), sy(N), nx(N), ny(N), t, ph_ex1, ph_err1, c1, c2, noise_coh
   real(R8P), allocatable      :: freq(:), coh(:), phase(:), freq_n(:), coh_n(:)
   complex(R8P), allocatable   :: pxy(:)
   integer(I4P)                :: k, k1, k2, u, ios, n_rows
   integer(I8P)                :: s1, s2
   character(len=:), allocatable :: msg
   character(len=128)          :: hdr
   real(R8P)                   :: fv, cv, pv, cr, ci
   character(len=*), parameter :: FDAT = 'foresight_coh_probe.dat', FOUT = 'foresight_coh_out.csv'

   ! Pure two-tone coherent signal with exact 1-sample delay at F1 and fixed phase lag at F2
   do k = 1_I4P, N
      t = real(k - 1_I4P, R8P) / FS
      sx(k) = 1.2_R8P * sin(2.0_R8P * PI * F1 * t) + 0.7_R8P * cos(2.0_R8P * PI * F2 * t)
      sy(k) = 0.9_R8P * sin(2.0_R8P * PI * F1 * (t - TAU)) + 0.5_R8P * cos(2.0_R8P * PI * F2 * t - PHI2)
   enddo
   call coherence_1d(sx, sy, FS, freq, coh, phase=phase, pxy=pxy, nperseg=NSEG, noverlap=NSEG/2_I4P, window='rect')
   k1 = nint(F1 * real(NSEG, R8P) / FS, I4P) + 1_I4P
   k2 = nint(F2 * real(NSEG, R8P) / FS, I4P) + 1_I4P
   c1 = coh(k1) ; c2 = coh(k2)
   ph_ex1 = -2.0_R8P * PI * F1 * TAU
   ph_err1 = abs(atan2(sin(phase(k1) - ph_ex1), cos(phase(k1) - ph_ex1)))

   ! Uncorrelated pseudo-noise pair -> low average coherence across bins
   s1 = 1357911_I8P ; s2 = 2468013_I8P
   do k = 1_I4P, N
      s1 = mod(s1 * 1103515245_I8P + 12345_I8P, 2147483648_I8P)
      s2 = mod(s2 * 1103515245_I8P + 12345_I8P, 2147483648_I8P)
      nx(k) = 2.0_R8P * (real(s1, R8P) / 2147483648.0_R8P) - 1.0_R8P
      ny(k) = 2.0_R8P * (real(s2, R8P) / 2147483648.0_R8P) - 1.0_R8P
   enddo
   call coherence_1d(nx, ny, FS, freq_n, coh_n, nperseg=NSEG, noverlap=NSEG/2_I4P, window='hann')
   noise_coh = sum(coh_n(2:size(coh_n) - 1)) / real(size(coh_n) - 2_I4P, R8P)

   ! Script/CLI command test: two columns in one file
   open(newunit=u, file=FDAT, status='replace', action='write')
   do k = 1_I4P, 512_I4P
      t = real(k - 1_I4P, R8P) / FS
      write(u, '(3ES22.14)') t, sx(k), sy(k)
   enddo
   close(u)
   call run_temporal_command('temporal coherence "'//FDAT//'" col 2 col2 3 fs 128 nperseg 128 window hann output "'//FOUT//'"', &
                             ios, msg)
   n_rows = 0_I4P
   if (ios == 0_I4P) then
      open(newunit=u, file=FOUT, status='old', action='read')
      read(u, '(A)') hdr
      do
         read(u, *, iostat=ios) fv, cv, pv, cr, ci
         if (ios /= 0_I4P) exit
         n_rows = n_rows + 1_I4P
      enddo
      close(u) ; ios = 0_I4P
   endif
   call delete_file(FDAT) ; call delete_file(FOUT)

   if (ios /= 0_I4P .or. c1 < 0.999_R8P .or. c2 < 0.999_R8P .or. ph_err1 > 1.0e-12_R8P .or. &
       noise_coh > 0.08_R8P .or. n_rows /= size(freq)) then
      print '(A,4ES12.4,2I6)', 'FAIL check_cross_psd_coherence:', c1, c2, ph_err1, noise_coh, n_rows, ios
      nfail = nfail + 1_I4P
   else
      print '(A,2F8.5,A,ES9.2,A,F7.4)', '  ok Cross-PSD & coherence: c1,c2=', c1, c2, &
            ' ph_err=', ph_err1, ' noise_coh=', noise_coh
   endif
   endsubroutine check_cross_psd_coherence

   subroutine delete_file(path)
   character(len=*), intent(in) :: path
   integer(I4P)                 :: u, ios
   open(newunit=u, file=path, status='old', iostat=ios)
   if (ios == 0_I4P) close(u, status='delete')
   endsubroutine delete_file
endprogram foresight_temporal_test
