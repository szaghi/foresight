!< Tutorial 9.5: streaming Chan-Welford stats, pure-Fortran Welch PSD, and Sirovich snapshot POD.
!run tut9_05_temporal tut9_05_temporal
program tut9_05_temporal
use foresight, only : I4P, R8P, figure_object, pod_result_object, pod_snapshots, &
                      temporal_stats_object, welch_psd
implicit none

integer(I4P), parameter       :: NSIG = 512_I4P, NX = 40_I4P, NY = 24_I4P, M = 32_I4P
real(R8P),    parameter       :: PI = acos(-1.0_R8P), FS = 100.0_R8P
real(R8P)                     :: sig(NSIG), t, x, y, snaps(NX * NY, M), u_s(NX * NY), v_s(NX * NY), w_s(NX * NY)
real(R8P)                     :: mode1(NX, NY), xax(NX), yax(NY), m_idx(6), cum_e(6)
real(R8P), allocatable        :: freq(:), psd(:), tke(:)
integer(I4P)                  :: i, j, k, n, u_f, ios
character(len=:), allocatable :: msg
type(temporal_stats_object)   :: st
type(pod_result_object)       :: pod
type(figure_object)           :: fig

! 1. Synthesize a 2-tone shedding signal (12 Hz + 28 Hz) and write tut9_signal.dat for CLI/script demo
open(newunit=u_f, file='tut9_signal.dat', action='write', status='replace', iostat=ios)
if (ios /= 0_I4P) error stop 'cannot open tut9_signal.dat'
do n = 1_I4P, NSIG
   t = real(n - 1_I4P, R8P) / FS
   sig(n) = 1.0_R8P + 0.8_R8P * sin(2.0_R8P * PI * 12.0_R8P * t) + &
            0.35_R8P * cos(2.0_R8P * PI * 28.0_R8P * t)
   write(u_f, '(2ES16.7)') t, sig(n)
enddo
close(u_f)

! 2. Pure-Fortran Welch PSD (Hann window, 50% overlap, zero FFTW)
call welch_psd(sig, FS, freq, psd, nperseg=128_I4P, noverlap=64_I4P, window='hann')

! 3. Build 32 unsteady 2D wake snapshots -> streaming Chan-Welford stats + Sirovich POD
do i = 1_I4P, NX ; xax(i) = real(i - 1_I4P, R8P) / real(NX - 1_I4P, R8P) * 4.0_R8P ; enddo
do j = 1_I4P, NY ; yax(j) = -1.2_R8P + real(j - 1_I4P, R8P) / real(NY - 1_I4P, R8P) * 2.4_R8P ; enddo

call st%init(NX * NY, has_velocity=.true.)
do k = 1_I4P, M
   t = 2.0_R8P * PI * real(k - 1_I4P, R8P) / real(M, R8P)
   n = 0_I4P
   do j = 1_I4P, NY
      y = yax(j)
      do i = 1_I4P, NX
         x = xax(i) ; n = n + 1_I4P
         u_s(n) = 1.0_R8P + 0.7_R8P * sin(2.0_R8P * x - t) * exp(-y * y) + &
                  0.3_R8P * sin(4.0_R8P * x - 2.0_R8P * t) * y * exp(-y * y)
         v_s(n) = 0.5_R8P * cos(2.0_R8P * x - t) * exp(-y * y)
         w_s(n) = 0.0_R8P
         snaps(n, k) = u_s(n)
      enddo
   enddo
   call st%update_velocity(u_s, v_s, w_s)
enddo
call st%finalize(tke=tke)
call pod_snapshots(snaps, pod, n_modes=6_I4P, subtract_mean=.true.)

mode1 = reshape(pod%modes(:, 1), [NX, NY])
do k = 1_I4P, 6_I4P
   m_idx(k) = real(k, R8P)
   cum_e(k) = 100.0_R8P * pod%cum_energy(k)
enddo

! 4. Plot POD Mode 1, Cumulative Modal Energy, and Welch PSD
call fig%init(width=1080_I4P, height=380_I4P)
call fig%set_multiplot(1_I4P, 3_I4P, title='Temporal Diagnostics: Sirovich Snapshot POD & Welch PSD')

call fig%set_title('POD Spatial Mode 1')
call fig%set_xlabel('x') ; call fig%set_ylabel('y')
call fig%set_palette('vik') ; call fig%set_size(ratio=-1.0_R8P)
call fig%image(mode1, xax, yax)

call fig%next_panel()
call fig%set_size(ratio=0.0_R8P)
call fig%set_title('POD Cumulative Energy [%]')
call fig%set_xlabel('Mode') ; call fig%set_ylabel('Energy [%]')
call fig%set_yrange(0.0_R8P, 105.0_R8P) ; call fig%set_grid(.true.)
call fig%plot(m_idx, cum_e, with='linespoints', lw=2.0_R8P)

call fig%next_panel()
call fig%set_title('Welch PSD (12 Hz & 28 Hz peaks)')
call fig%set_xlabel('f [Hz]') ; call fig%set_ylabel('PSD')
call fig%set_logscale('y') ; call fig%set_yrange(1.0e-7_R8P, 1.0_R8P) ; call fig%set_grid(.true.)
call fig%plot(freq(2:), max(psd(2:), 1.0e-8_R8P), lw=2.0_R8P)

call fig%save('tut9_05_temporal.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
print '(A,F7.3,A,F6.2)', 'tut9_05_temporal: mean_tke=', sum(tke)/real(size(tke), R8P), &
      ' mode1_pct=', 100.0_R8P * pod%energy(1)
endprogram tut9_05_temporal
