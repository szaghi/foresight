!< Cookbook example: Cross-Spectral Density, magnitude-squared coherence, and cross-phase of two wake probes.
!run cb_temporal_coherence cb_temporal_coherence
program cb_temporal_coherence
use foresight, only : I4P, I8P, R8P, coherence_1d, figure_object, welch_psd
implicit none

integer(I4P), parameter       :: N = 2048_I4P
real(R8P),    parameter       :: PI = acos(-1.0_R8P), FS = 256.0_R8P, F1 = 16.0_R8P, F2 = 42.0_R8P
real(R8P),    parameter       :: TAU = 0.01171875_R8P !< Exact 3-sample convective delay (3 / 256 s).
real(R8P)                     :: x(N), y(N), t, n1, n2
real(R8P), allocatable        :: freq(:), pxx(:), pyy(:), coh(:), phase(:)
integer(I4P)                  :: k, ios
integer(I8P)                  :: s1, s2
character(len=:), allocatable :: msg
type(figure_object)           :: fig

! Two streamwise wake pressure probes: coherent shedding tones (16 Hz & 42 Hz) with convective lag TAU + local noise
s1 = 1234567_I8P ; s2 = 89101112_I8P
do k = 1_I4P, N
   t = real(k - 1_I4P, R8P) / FS
   n1 = next_rand(s1) ; n2 = next_rand(s2)
   x(k) = 1.0_R8P * sin(2.0_R8P * PI * F1 * t) + 0.45_R8P * cos(2.0_R8P * PI * F2 * t) + 0.18_R8P * n1
   y(k) = 0.85_R8P * sin(2.0_R8P * PI * F1 * (t - TAU)) + 0.40_R8P * cos(2.0_R8P * PI * F2 * (t - TAU)) + 0.18_R8P * n2
enddo

!region coherence
call welch_psd(x, FS, freq, pxx, nperseg=256_I4P, noverlap=128_I4P, window='hann')
call welch_psd(y, FS, freq, pyy, nperseg=256_I4P, noverlap=128_I4P, window='hann')
call coherence_1d(x, y, FS, freq, coh, phase=phase, nperseg=256_I4P, noverlap=128_I4P, window='hann')
!endregion coherence

call fig%init(width=1020_I4P, height=400_I4P)
call fig%set_multiplot(1_I4P, 3_I4P, title='Two-Probe Wake Diagnostics: Auto-PSD, Coherence & Convective Phase')

call fig%set_title('Auto-PSD S_{xx}(f) & S_{yy}(f)')
call fig%set_xlabel('Frequency [Hz]') ; call fig%set_ylabel('PSD')
call fig%set_xrange(0.0_R8P, 80.0_R8P) ; call fig%set_yrange(1.0e-5_R8P, 1.0_R8P)
call fig%set_logscale('y') ; call fig%set_grid(.true.)
call fig%plot(freq, max(pxx, 1.0e-6_R8P), title='Probe 1', lw=1.8_R8P)
call fig%plot(freq, max(pyy, 1.0e-6_R8P), title='Probe 2', lw=1.4_R8P, dt=2_I4P)

call fig%next_panel()
call fig%unset_logscale('y')
call fig%set_title('Magnitude-Squared Coherence')
call fig%set_xlabel('Frequency [Hz]') ; call fig%set_ylabel('gamma^2(f)')
call fig%set_xrange(0.0_R8P, 80.0_R8P) ; call fig%set_yrange(0.0_R8P, 1.05_R8P) ; call fig%set_grid(.true.)
call fig%plot(freq, coh, title='gamma^2_{xy}', lw=2.0_R8P)

call fig%next_panel()
call fig%set_title('Cross-Spectral Phase [deg]')
call fig%set_xlabel('Frequency [Hz]') ; call fig%set_ylabel('Phase [deg]')
call fig%set_xrange(0.0_R8P, 80.0_R8P) ; call fig%set_yrange(-185.0_R8P, 185.0_R8P) ; call fig%set_grid(.true.)
call fig%plot(freq, phase * (180.0_R8P / PI), with='points', pt=7_I4P, ps=0.6_R8P, title='phi_{xy}')

call fig%save('cb_temporal_coherence.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg

contains
   real(R8P) function next_rand(st)
   integer(I8P), intent(inout) :: st
   st = mod(st * 1103515245_I8P + 12345_I8P, 2147483648_I8P)
   next_rand = 2.0_R8P * (real(st, R8P) / 2147483648.0_R8P) - 1.0_R8P
   endfunction next_rand
endprogram cb_temporal_coherence
