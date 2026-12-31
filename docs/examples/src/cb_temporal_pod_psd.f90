!< Cookbook example: Sirovich snapshot POD & Welch PSD analysis of a synthetic von Karman vortex-shedding wake.
!run cb_temporal_pod_psd cb_temporal_pod_psd
program cb_temporal_pod_psd
use foresight, only : I4P, R8P, figure_object, pod_result_object, pod_snapshots, welch_psd

implicit none
integer(I4P), parameter :: NX = 120_I4P, NY = 64_I4P, ND = NX * NY, NS = 96_I4P, NTS = 1024_I4P
real(R8P),    parameter :: PI = acos(-1.0_R8P), FS = 100.0_R8P, F_ST = 12.5_R8P
real(R8P)               :: xax(NX), yax(NY), snaps(ND, NS), m1(NX, NY), m2(NX, NY)
real(R8P)               :: mode_idx(12), sig(NTS), t, x, y, env, kx, ph1, ph2
real(R8P), allocatable  :: freq(:), psd(:)
type(pod_result_object) :: pod
type(figure_object)     :: fig
integer(I4P)            :: i, j, s, idx, ios
character(len=:), allocatable :: msg

do i = 1_I4P, NX ; xax(i) = 0.5_R8P + 7.5_R8P * real(i - 1_I4P, R8P) / real(NX - 1_I4P, R8P) ; enddo
do j = 1_I4P, NY ; yax(j) = -2.2_R8P + 4.4_R8P * real(j - 1_I4P, R8P) / real(NY - 1_I4P, R8P) ; enddo

! Synthetic unsteady von Karman wake: fundamental Strouhal shedding pair + 2nd harmonic + weak broadband mode
kx = 2.0_R8P * PI / 2.2_R8P
do s = 1_I4P, NS
   t = real(s - 1_I4P, R8P) / FS
   ph1 = 2.0_R8P * PI * F_ST * t
   ph2 = 2.0_R8P * PI * (2.0_R8P * F_ST) * t
   idx = 0_I4P
   do j = 1_I4P, NY
      y = yax(j)
      do i = 1_I4P, NX
         x = xax(i) ; idx = idx + 1_I4P
         env = exp(-0.18_R8P * (x - 0.5_R8P)) * exp(-(y / (0.65_R8P + 0.08_R8P * x))**2)
         snaps(idx, s) = 1.0_R8P - 0.35_R8P * env + &
                         0.85_R8P * env * cos(kx * x - ph1) * cos(0.7_R8P * y) + &
                         0.28_R8P * env * sin(2.0_R8P * kx * x - ph2) * sin(1.3_R8P * y) + &
                         0.09_R8P * env * cos(3.0_R8P * kx * x - 1.5_R8P * ph2)
      enddo
   enddo
enddo

! Long probe time-series at wake point (x=2.5, y=0.35) for sharp Welch PSD
do s = 1_I4P, NTS
   t = real(s - 1_I4P, R8P) / FS
   sig(s) = 0.85_R8P * cos(2.0_R8P * PI * F_ST * t) + 0.28_R8P * sin(4.0_R8P * PI * F_ST * t) + &
            0.09_R8P * cos(6.0_R8P * PI * F_ST * t) + 0.04_R8P * sin(2.0_R8P * PI * 3.1_R8P * t)
enddo

!region temporal
call pod_snapshots(snaps, pod, n_modes=12_I4P, subtract_mean=.true.)
call welch_psd(sig, FS, freq, psd, nperseg=256_I4P, noverlap=128_I4P, window='hann')
!endregion temporal

m1 = reshape(pod%modes(:, 1), [NX, NY])
m2 = reshape(pod%modes(:, 2), [NX, NY])
do i = 1_I4P, 12_I4P ; mode_idx(i) = real(i, R8P) ; enddo

call fig%init(width=1080_I4P, height=680_I4P)
call fig%set_multiplot(2_I4P, 2_I4P, title='Sirovich Snapshot POD and Welch PSD (von Karman wake)')

call fig%set_title('POD Mode 1 (primary shedding)')
call fig%set_xlabel('x / D') ; call fig%set_ylabel('y / D')
call fig%set_palette('vik') ; call fig%set_colorbox(.false.)
call fig%image(m1, xax, yax)

call fig%next_panel()
call fig%set_title('POD Mode 2 (quadrature shedding)')
call fig%set_xlabel('x / D') ; call fig%set_ylabel('y / D')
call fig%set_palette('vik') ; call fig%set_colorbox(.false.)
call fig%image(m2, xax, yax)

call fig%next_panel()
call fig%set_title('Cumulative Modal Energy')
call fig%set_xlabel('Mode index k') ; call fig%set_ylabel('Cumulative energy')
call fig%set_yrange(0.0_R8P, 1.05_R8P) ; call fig%set_grid()
call fig%plot(mode_idx, pod%cum_energy, with='linespoints', title='sum E_k', lw=2.2_R8P, pt=7_I4P)

call fig%next_panel()
call fig%set_title('Welch PSD (f_St = 12.5 Hz + harmonics)')
call fig%set_xlabel('Frequency [Hz]') ; call fig%set_ylabel('PSD [units^2 / Hz]')
call fig%set_logscale('y') ; call fig%set_grid() ; call fig%set_xrange(0.0_R8P, 45.0_R8P) ; call fig%set_yrange(1.0e-7_R8P, 1.0_R8P)
call fig%plot(freq, max(psd, 1.0e-8_R8P), with='lines', title='S_xx(f)', lw=2.0_R8P)

call fig%save('cb_temporal_pod_psd.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
endprogram cb_temporal_pod_psd
