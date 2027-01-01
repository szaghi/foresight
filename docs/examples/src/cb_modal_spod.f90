!< Cookbook example: Spectral Proper Orthogonal Decomposition (SPOD) of a 2D traveling-wave wake.
!run cb_modal_spod cb_modal_spod
program cb_modal_spod
use foresight, only : I4P, I8P, R8P, figure_object, mesh_plane, spod_result_object, spod_snapshots
implicit none

integer(I4P), parameter       :: NX = 48_I4P, NY = 24_I4P, ND = NX * NY, NS = 256_I4P, NSEG = 64_I4P
real(R8P),    parameter       :: PI = acos(-1.0_R8P), FS = 64.0_R8P, F1 = 10.0_R8P, F2 = 22.0_R8P
real(R8P)                     :: snaps(ND, NS), x, y, t, ph1, ph2, noise
real(R8P)                     :: xg(NX), yg(NY), m1_2d(NX, NY), m2_2d(NX, NY)
type(spod_result_object)      :: spod
type(mesh_plane)              :: tpl, pl1, pl2
type(figure_object)           :: fig
integer(I4P)                  :: ix, iy, id, it, k1, k2, ios
integer(I8P)                  :: st
character(len=:), allocatable :: msg

st = 987654_I8P
do ix = 1_I4P, NX
   xg(ix) = 4.0_R8P * real(ix - 1_I4P, R8P) / real(NX - 1_I4P, R8P)
enddo
do iy = 1_I4P, NY
   yg(iy) = -1.5_R8P + 3.0_R8P * real(iy - 1_I4P, R8P) / real(NY - 1_I4P, R8P)
enddo

! Synthetic 2D shear-wake series: symmetric Kelvin-Helmholtz wave at 10 Hz + antisymmetric harmonic at 22 Hz + floor
do iy = 1_I4P, NY
   y = yg(iy)
   do ix = 1_I4P, NX
      x = xg(ix)
      id = ix + (iy - 1_I4P) * NX
      do it = 1_I4P, NS
         t = real(it - 1_I4P, R8P) / FS
         ph1 = 2.0_R8P * PI * (F1 * t - 0.65_R8P * x)
         ph2 = 2.0_R8P * PI * (F2 * t - 1.15_R8P * x)
         st = mod(st * 1103515245_I8P + 12345_I8P, 2147483648_I8P)
         noise = 0.08_R8P * (2.0_R8P * (real(st, R8P) / 2147483648.0_R8P) - 1.0_R8P)
         snaps(id, it) = 1.2_R8P * exp(-0.9_R8P * y * y) * cos(ph1) + &
                         0.75_R8P * y * exp(-1.2_R8P * y * y) * sin(ph2) + noise
      enddo
   enddo
enddo

!region spod
call spod_snapshots(snaps, FS, spod, nperseg=NSEG, noverlap=NSEG / 2_I4P, window='hann', n_modes=4_I4P)
!endregion spod

k1 = nint(F1 * real(NSEG, R8P) / FS, I4P) + 1_I4P
k2 = nint(F2 * real(NSEG, R8P) / FS, I4P) + 1_I4P
tpl%n = [NX, NY] ; tpl%lo = [0.0_R8P, -1.5_R8P]
tpl%spacing = [4.0_R8P / real(NX - 1_I4P, R8P), 3.0_R8P / real(NY - 1_I4P, R8P)]
allocate(tpl%values(NX, NY)) ; tpl%values = 0.0_R8P
call spod%mode_to_plane(k1, 1_I4P, tpl, pl1, part='real')
call spod%mode_to_plane(k2, 1_I4P, tpl, pl2, part='real')
m1_2d = pl1%values ; m2_2d = pl2%values

call fig%init(width=1080_I4P, height=380_I4P)
call fig%set_multiplot(1_I4P, 3_I4P, title='Spectral POD (SPOD): Rank-1 Modal Separation & Coherent Traveling Waves')

call fig%set_title('SPOD Eigenvalue Spectrum')
call fig%set_xlabel('Frequency [Hz]') ; call fig%set_ylabel('lambda_m(f)')
call fig%set_xrange(0.0_R8P, 32.0_R8P) ; call fig%set_yrange(1.0e-3_R8P, 1.0e3_R8P)
call fig%set_logscale('y') ; call fig%set_grid(.true.)
call fig%plot(spod%freq, max(spod%eigenvalues(:, 1), 1.0e-4_R8P), title='Mode 1', lw=2.2_R8P)
call fig%plot(spod%freq, max(spod%eigenvalues(:, 2), 1.0e-4_R8P), title='Mode 2', lw=1.5_R8P)
call fig%plot(spod%freq, max(spod%eigenvalues(:, 3), 1.0e-4_R8P), title='Mode 3', lw=1.2_R8P, dt=2_I4P)

call fig%next_panel()
call fig%unset_logscale('y') ; call fig%set_grid(.false.)
call fig%set_xrange(0.0_R8P, 4.0_R8P) ; call fig%set_yrange(-1.5_R8P, 1.5_R8P)
call fig%set_title('Re(psi_1) at f_1 = 10 Hz')
call fig%set_xlabel('x / D') ; call fig%set_ylabel('y / D')
call fig%set_palette('vik') ; call fig%set_colorbox(.false.)
call fig%image(m1_2d, xg, yg)

call fig%next_panel()
call fig%set_xrange(0.0_R8P, 4.0_R8P) ; call fig%set_yrange(-1.5_R8P, 1.5_R8P)
call fig%set_title('Re(psi_1) at f_2 = 22 Hz')
call fig%set_xlabel('x / D') ; call fig%set_ylabel('y / D')
call fig%set_palette('vik') ; call fig%set_colorbox(.false.)
call fig%image(m2_2d, xg, yg)

call fig%save('cb_modal_spod.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call spod%free()
endprogram cb_modal_spod
