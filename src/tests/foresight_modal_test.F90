!< Tests for foresight_modal: Towne-Schmidt-Colonius SPOD (and Exact/Projected DMD).
program foresight_modal_test
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use foresight, only : I4P, I8P, R8P, dmd_result_object, dmd_snapshots, mesh_object, mesh_plane, run_modal_command, &
                      script_object, spod_result_object, spod_snapshots, welch_psd, write_vtk
implicit none

integer(I4P) :: n_pass, n_fail

n_pass = 0_I4P ; n_fail = 0_I4P

call check_spod_traveling_waves()
call check_spod_plane_and_vtk()
call check_spod_command_series()
call check_dmd_three_mode_system()
call check_dmd_command_series()

write(output_unit, '(A,I0,A,I0,A)') 'foresight_modal_test: ', n_pass, ' passed, ', n_fail, ' failed'
if (n_fail /= 0_I4P) error stop 'foresight_modal_test failed'

contains
   subroutine assert_ok(cond, label)
   logical,          intent(in) :: cond
   character(len=*), intent(in) :: label
   if (cond) then
      n_pass = n_pass + 1_I4P
      write(output_unit, '(A)') '  PASS: '//label
   else
      n_fail = n_fail + 1_I4P
      write(error_unit, '(A)') '  FAIL: '//label
   endif
   endsubroutine assert_ok

   subroutine check_spod_traveling_waves()
   !< Synthetic 2-frequency traveling-wave wake (f1=10 Hz, f2=25 Hz) + broadband floor with non-uniform weights.
   integer(I4P), parameter :: NX = 16_I4P, NY = 8_I4P, ND = NX * NY, NS = 256_I4P, NSEG = 64_I4P
   real(R8P),    parameter :: PI = acos(-1.0_R8P), FS = 64.0_R8P, F1 = 10.0_R8P, F2 = 25.0_R8P
   real(R8P)               :: snaps(ND, NS), w(ND), x, y, t, ph1, ph2, noise
   real(R8P), allocatable  :: freq_w(:), psd_w(:), psd_tot(:)
   type(spod_result_object):: spod
   integer(I4P)            :: ix, iy, id, it, kf, k1, k2, m1, m2, nm_act, u_sum
   integer(I8P)            :: st
   real(R8P)               :: ortho_err, psd_err, e1, e2, lsum, cksum
   complex(R8P)            :: gij, target_ij
   character(len=128)      :: env_file

   st = 424242_I8P
   do iy = 1_I4P, NY
      y = -1.0_R8P + 2.0_R8P * real(iy - 1_I4P, R8P) / real(NY - 1_I4P, R8P)
      do ix = 1_I4P, NX
         x = real(ix - 1_I4P, R8P) / real(NX - 1_I4P, R8P)
         id = ix + (iy - 1_I4P) * NX
         w(id) = 0.5_R8P + 0.5_R8P * x + 0.25_R8P * (1.0_R8P - y * y)
         do it = 1_I4P, NS
            t = real(it - 1_I4P, R8P) / FS
            ph1 = 2.0_R8P * PI * (F1 * t - 1.5_R8P * x)
            ph2 = 2.0_R8P * PI * (F2 * t - 2.2_R8P * x)
            st = mod(st * 1103515245_I8P + 12345_I8P, 2147483648_I8P)
            noise = 1.0e-3_R8P * (2.0_R8P * (real(st, R8P) / 2147483648.0_R8P) - 1.0_R8P)
            snaps(id, it) = 1.5_R8P * exp(-1.5_R8P * y * y) * cos(ph1) + &
                            0.9_R8P * y * exp(-2.0_R8P * y * y) * sin(ph2) + noise
         enddo
      enddo
   enddo

   call spod_snapshots(snaps, FS, spod, weights=w, nperseg=NSEG, noverlap=NSEG / 2_I4P, window='hann')

   k1 = nint(F1 * real(NSEG, R8P) / FS, I4P) + 1_I4P
   k2 = nint(F2 * real(NSEG, R8P) / FS, I4P) + 1_I4P
   e1 = spod%energy_frac(k1, 1)
   e2 = spod%energy_frac(k2, 1)
   call assert_ok(spod%n_freq == NSEG / 2_I4P + 1_I4P .and. spod%n_blocks == 7_I4P, &
                  'spod dimensions match Welch blocks & one-sided bins')
   call assert_ok(e1 > 0.99_R8P .and. e2 > 0.99_R8P, &
                  'spod rank-1 mode captures >99% energy at traveling-wave peaks f1=10 Hz, f2=25 Hz')

   ! Verify weighted Hermitian orthonormality ||Psi_k^H W Psi_k - I||_inf <= 1e-12 across active modes
   ortho_err = 0.0_R8P
   do kf = 1_I4P, spod%n_freq
      nm_act = 0_I4P
      do m1 = 1_I4P, spod%n_modes
         if (spod%eigenvalues(kf, m1) > 1.0e-20_R8P * max(spod%eigenvalues(kf, 1), 1.0_R8P)) nm_act = m1
      enddo
      do m1 = 1_I4P, nm_act
         do m2 = 1_I4P, nm_act
            gij = cmplx(0.0_R8P, 0.0_R8P, R8P)
            do id = 1_I4P, ND
               gij = gij + w(id) * conjg(spod%modes(id, kf, m1)) * spod%modes(id, kf, m2)
            enddo
            target_ij = merge(cmplx(1.0_R8P, 0.0_R8P, R8P), cmplx(0.0_R8P, 0.0_R8P, R8P), m1 == m2)
            ortho_err = max(ortho_err, abs(gij - target_ij))
         enddo
      enddo
   enddo
   call assert_ok(ortho_err <= 1.0e-12_R8P, 'spod W-Hermitian orthonormality ||Psi^H W Psi - I||_inf <= 1e-12')

   ! Verify trace(M_k) = sum_m lambda_m(f_k) matches weighted one-sided Welch PSD sum (detrend='none' on zero-mean snaps)
   allocate(psd_tot(spod%n_freq))
   psd_tot = 0.0_R8P
   do id = 1_I4P, ND
      call welch_psd(snaps(id, :) - sum(snaps(id, :)) / real(NS, R8P), FS, freq_w, psd_w, &
                     nperseg=NSEG, noverlap=NSEG / 2_I4P, window='hann', detrend='none')
      psd_tot = psd_tot + w(id) * psd_w
   enddo
   psd_err = 0.0_R8P
   do kf = 1_I4P, spod%n_freq
      lsum = sum(spod%eigenvalues(kf, :))
      psd_err = max(psd_err, abs(lsum - psd_tot(kf)) / max(psd_tot(kf), 1.0_R8P))
   enddo
   call assert_ok(psd_err <= 1.0e-12_R8P, 'spod eigenvalue sum matches weighted one-sided Welch PSD <= 1e-12')

   ! Optional checksum dump for 1T vs 4T OpenMP parity comparison
   call get_environment_variable('FORESIGHT_MODAL_CKSUM', env_file)
   if (len_trim(env_file) > 0) then
      cksum = sum(spod%eigenvalues) + sum(abs(spod%modes))
      open(newunit=u_sum, file=trim(env_file), status='replace', action='write')
      write(u_sum, '(3ES25.16E3)') e1, e2, cksum
      close(u_sum)
   endif

   write(output_unit, '(A,F8.5,A,F8.5,A,ES10.2,A,ES10.2)') &
      '    spod: e1=', e1, ' e2=', e2, ' ortho_err=', ortho_err, ' psd_err=', psd_err
   call spod%free()
   endsubroutine check_spod_traveling_waves

   subroutine check_spod_plane_and_vtk()
   !< Verify spod_result_object%mode_to_plane (real/imag/abs/phase) and write_mode_vtk (.vti).
   integer(I4P), parameter       :: NX = 4_I4P, NY = 4_I4P, NZ = 2_I4P, ND = NX * NY * NZ, NS = 32_I4P
   real(R8P),    parameter       :: PI = acos(-1.0_R8P), FS = 16.0_R8P
   real(R8P)                     :: snaps(ND, NS), t, x
   type(spod_result_object)      :: spod
   type(mesh_plane)              :: tpl, pr, pi_p, pa, pp
   integer(I4P)                  :: i, it, ios, sz
   character(len=:), allocatable :: msg
   logical                       :: ex

   do i = 1_I4P, ND
      x = real(i - 1_I4P, R8P) / real(ND, R8P)
      do it = 1_I4P, NS
         t = real(it - 1_I4P, R8P) / FS
         snaps(i, it) = cos(2.0_R8P * PI * (4.0_R8P * t - x))
      enddo
   enddo
   call spod_snapshots(snaps, FS, spod, nperseg=16_I4P, noverlap=8_I4P, window='hann')

   tpl%n = [NX * NZ, NY] ; tpl%lo = [0.0_R8P, 0.0_R8P] ; tpl%spacing = [0.25_R8P, 0.25_R8P]
   allocate(tpl%values(NX * NZ, NY)) ; tpl%values = 0.0_R8P
   call spod%mode_to_plane(5_I4P, 1_I4P, tpl, pr, part='real')
   call spod%mode_to_plane(5_I4P, 1_I4P, tpl, pi_p, part='imag')
   call spod%mode_to_plane(5_I4P, 1_I4P, tpl, pa, part='abs')
   call spod%mode_to_plane(5_I4P, 1_I4P, tpl, pp, part='phase')
   call assert_ok(maxval(abs(sqrt(pr%values**2 + pi_p%values**2) - pa%values)) <= 1.0e-14_R8P .and. &
                  maxval(abs(pp%values)) <= PI + 1.0e-12_R8P, &
                  'spod mode_to_plane real/imag/abs/phase consistency')

   call spod%write_mode_vtk(5_I4P, 1_I4P, '/tmp/foresight_spod_mode_test.vti', NX, NY, NZ, &
                            [0.0_R8P, 0.0_R8P, 0.0_R8P], [0.25_R8P, 0.25_R8P, 0.25_R8P], ios, msg, part='real')
   inquire(file='/tmp/foresight_spod_mode_test.vti', exist=ex, size=sz)
   call assert_ok(ios == 0_I4P .and. ex .and. sz > 200_I4P, 'spod write_mode_vtk produces valid .vti file')
   call spod%free()
   endsubroutine check_spod_plane_and_vtk

   subroutine check_spod_command_series()
   !< Verify `temporal spod` script & command runner on a synthetic .vti checkpoint series.
   integer(I4P), parameter       :: NX = 6_I4P, NY = 6_I4P, NZ = 2_I4P, NS = 16_I4P
   real(R8P),    parameter       :: PI = acos(-1.0_R8P), FS = 16.0_R8P
   type(mesh_object)             :: mesh
   type(script_object)           :: sc
   real(R8P)                     :: f3(NX, NY, NZ), x, y, t
   integer(I4P)                  :: ix, iy, iz, it, ios, sz1, sz2
   character(len=128)            :: fname
   character(len=:), allocatable :: msg
   logical                       :: ex1, ex2

   do it = 1_I4P, NS
      t = real(it - 1_I4P, R8P) / FS
      call mesh%init(1_I4P, ['p'])
      call mesh%set_block(1_I4P, 'b0', [0.0_R8P, 0.0_R8P, 0.0_R8P], [0.2_R8P, 0.2_R8P, 0.2_R8P], [NX, NY, NZ], &
                          iostat=ios, iomsg=msg)
      do iz = 1_I4P, NZ
         do iy = 1_I4P, NY
            y = real(iy - 1_I4P, R8P) * 0.2_R8P
            do ix = 1_I4P, NX
               x = real(ix - 1_I4P, R8P) * 0.2_R8P
               f3(ix, iy, iz) = cos(2.0_R8P * PI * (4.0_R8P * t - x)) * exp(-y)
            enddo
         enddo
      enddo
      call mesh%set_field(1_I4P, 'p', f3, ios, msg)
      write(fname, '(A,I4.4,A)') '/tmp/fs_spod_ser_', it, '.vti'
      call write_vtk(trim(fname), mesh, ios, msg)
   enddo

   call sc%init('/tmp/fs_spod_script.html')
   call sc%run_text('temporal spod "/tmp/fs_spod_ser_" field "p" axis z pos 0.1 fs 16.0 nperseg 8 modes 3 '// &
                    'output "/tmp/fs_spod_out"', ios, msg)
   inquire(file='/tmp/fs_spod_out_spod_eigs.csv', exist=ex1, size=sz1)
   inquire(file='/tmp/fs_spod_out_spod_energy.csv', exist=ex2, size=sz2)
   call assert_ok(ios == 0_I4P .and. ex1 .and. ex2 .and. sz1 > 100_I4P .and. sz2 > 100_I4P, &
                  'temporal spod script directive writes _spod_eigs.csv and _spod_energy.csv')
   endsubroutine check_spod_command_series

   subroutine check_dmd_three_mode_system()
   !< Synthetic 3-mode damped/growing/oscillating dynamical system:
   !< Mode 1: f1=5 Hz, sigma1=-0.20 (complex conjugate pair)
   !< Mode 2: f2=17 Hz, sigma2=+0.05 (complex conjugate pair)
   !< Mode 3: f3=0 Hz, sigma3=-0.10 (pure real decaying exponential)
   !< Verify frequency & growth-rate error <= 1e-10 and multi-step reconstruct rel L2 error <= 1e-11.
   integer(I4P), parameter       :: NX = 12_I4P, NY = 8_I4P, ND = NX * NY, NS = 60_I4P
   real(R8P),    parameter       :: PI = acos(-1.0_R8P), DT = 0.01_R8P
   real(R8P),    parameter       :: F1 = 5.0_R8P, S1 = -0.20_R8P
   real(R8P),    parameter       :: F2 = 17.0_R8P, S2 = 0.05_R8P
   real(R8P),    parameter       :: F3 = 0.0_R8P, S3 = -0.10_R8P
   real(R8P)                     :: snaps(ND, NS), x, y, t, ph1, ph2
   real(R8P), allocatable        :: rec(:)
   type(dmd_result_object)       :: dmd, dmd_p
   type(mesh_plane)              :: tpl, pl_r
   integer(I4P)                  :: ix, iy, id, it, j, ios, sz
   real(R8P)                     :: err_f1, err_s1, err_f2, err_s2, err_s3, rec_err, rel, nrm
   character(len=:), allocatable :: msg
   logical                       :: ex

   do iy = 1_I4P, NY
      y = -1.0_R8P + 2.0_R8P * real(iy - 1_I4P, R8P) / real(NY - 1_I4P, R8P)
      do ix = 1_I4P, NX
         x = real(ix - 1_I4P, R8P) / real(NX - 1_I4P, R8P)
         id = ix + (iy - 1_I4P) * NX
         do it = 1_I4P, NS
            t = real(it - 1_I4P, R8P) * DT
            ph1 = 2.0_R8P * PI * (F1 * t - 0.8_R8P * x)
            ph2 = 2.0_R8P * PI * (F2 * t + 1.3_R8P * x)
            snaps(id, it) = 1.4_R8P * exp(S1 * t) * exp(-y * y) * cos(ph1) + &
                            0.7_R8P * exp(S2 * t) * y * exp(-1.5_R8P * y * y) * sin(ph2) + &
                            0.9_R8P * exp(S3 * t) * cos(PI * x) * cos(0.5_R8P * PI * y)
         enddo
      enddo
   enddo

   call dmd_snapshots(snaps, DT, dmd, rank=5_I4P)
   call assert_ok(dmd%rank == 5_I4P, 'exact DMD recovers exact rank=5 for 2 complex pairs + 1 real mode')

   err_f1 = 1.0e9_R8P ; err_s1 = 1.0e9_R8P
   err_f2 = 1.0e9_R8P ; err_s2 = 1.0e9_R8P
   err_s3 = 1.0e9_R8P
   do j = 1_I4P, dmd%rank
      if (abs(dmd%freq(j) - F1) < err_f1) then
         err_f1 = abs(dmd%freq(j) - F1) ; err_s1 = abs(dmd%growth(j) - S1)
      endif
      if (abs(dmd%freq(j) - F2) < err_f2) then
         err_f2 = abs(dmd%freq(j) - F2) ; err_s2 = abs(dmd%growth(j) - S2)
      endif
      if (abs(dmd%freq(j) - F3) < 1.0e-6_R8P) then
         err_s3 = min(err_s3, abs(dmd%growth(j) - S3))
      endif
   enddo
   call assert_ok(max(err_f1, err_s1, err_f2, err_s2, err_s3) <= 1.0e-10_R8P, &
                  'exact DMD eigenvalue frequency & growth-rate error <= 1e-10 across all 3 modes')

   rec_err = 0.0_R8P
   do it = 1_I4P, NS
      t = real(it - 1_I4P, R8P) * DT
      call dmd%reconstruct(t, rec)
      nrm = sqrt(sum(snaps(:, it)**2))
      rel = sqrt(sum((rec - snaps(:, it))**2)) / max(nrm, 1.0e-30_R8P)
      rec_err = max(rec_err, rel)
   enddo
   call assert_ok(rec_err <= 1.0e-11_R8P, 'exact DMD multi-step reconstruct rel L2 error <= 1e-11')

   ! Projected DMD parity + mode_to_plane + write_mode_vtk
   call dmd_snapshots(snaps, DT, dmd_p, rank=5_I4P, projected=.true.)
   call dmd_p%reconstruct(real(NS - 1_I4P, R8P) * DT, rec)
   rel = sqrt(sum((rec - snaps(:, NS))**2)) / max(sqrt(sum(snaps(:, NS)**2)), 1.0e-30_R8P)
   call assert_ok(rel <= 1.0e-11_R8P, 'projected DMD reconstruct matches exact DMD <= 1e-11')

   tpl%n = [NX, NY] ; tpl%lo = [0.0_R8P, -1.0_R8P] ; tpl%spacing = [0.1_R8P, 0.25_R8P]
   allocate(tpl%values(NX, NY)) ; tpl%values = 0.0_R8P
   call dmd%mode_to_plane(1_I4P, tpl, pl_r, part='real')
   call dmd%write_mode_vtk(1_I4P, '/tmp/foresight_dmd_mode_test.vti', NX, NY, 1_I4P, &
                           [0.0_R8P, -1.0_R8P, 0.0_R8P], [0.1_R8P, 0.25_R8P, 0.1_R8P], ios, msg)
   inquire(file='/tmp/foresight_dmd_mode_test.vti', exist=ex, size=sz)
   call assert_ok(ios == 0_I4P .and. ex .and. sz > 200_I4P .and. maxval(abs(pl_r%values)) > 0.0_R8P, &
                  'dmd mode_to_plane and write_mode_vtk produce valid outputs')

   write(output_unit, '(A,ES10.2,A,ES10.2)') &
      '    dmd: max_eig_err=', max(err_f1, err_s1, err_f2, err_s2, err_s3), ' max_rec_rel_L2=', rec_err
   call dmd%free() ; call dmd_p%free()
   endsubroutine check_dmd_three_mode_system

   subroutine check_dmd_command_series()
   !< Verify `temporal dmd` script directive writes valid _dmd_spectrum.csv on checkpoint series.
   type(script_object)           :: sc
   integer(I4P)                  :: ios, sz
   character(len=:), allocatable :: msg
   logical                       :: ex

   call sc%init('/tmp/fs_dmd_script.html')
   call sc%run_text('temporal dmd "/tmp/fs_spod_ser_" field "p" axis z pos 0.1 dt 0.0625 rank 4 '// &
                    'output "/tmp/fs_dmd_out"', ios, msg)
   inquire(file='/tmp/fs_dmd_out_dmd_spectrum.csv', exist=ex, size=sz)
   call assert_ok(ios == 0_I4P .and. ex .and. sz > 100_I4P, &
                  'temporal dmd script directive writes _dmd_spectrum.csv')
   endsubroutine check_dmd_command_series
endprogram foresight_modal_test
