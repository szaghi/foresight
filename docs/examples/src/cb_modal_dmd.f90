!< Cookbook example: Exact Dynamic Mode Decomposition (DMD) Ritz spectrum, growth rates, and spatial modes.
!run cb_modal_dmd cb_modal_dmd
program cb_modal_dmd
use foresight, only : I4P, R8P, dmd_result_object, dmd_snapshots, figure_object, mesh_plane
implicit none

integer(I4P), parameter       :: NX = 48_I4P, NY = 24_I4P, ND = NX * NY, NS = 80_I4P, NC = 180_I4P
real(R8P),    parameter       :: PI = acos(-1.0_R8P), DT = 0.01_R8P
real(R8P),    parameter       :: F1 = 6.0_R8P, S1 = -0.35_R8P, F2 = 15.0_R8P, S2 = 0.12_R8P, S3 = -0.20_R8P
real(R8P)                     :: snaps(ND, NS), xg(NX), yg(NY), m1(NX, NY), m2(NX, NY), x, y, t
real(R8P)                     :: cx(NC), cy(NC), mu_re(5), mu_im(5)
type(dmd_result_object)       :: dmd
type(mesh_plane)              :: tpl, pl1, pl2
type(figure_object)           :: fig
integer(I4P)                  :: ix, iy, id, it, k, k_f1, k_f2, ios
character(len=:), allocatable :: msg

do ix = 1_I4P, NX ; xg(ix) = 4.0_R8P * real(ix - 1_I4P, R8P) / real(NX - 1_I4P, R8P) ; enddo
do iy = 1_I4P, NY ; yg(iy) = -1.5_R8P + 3.0_R8P * real(iy - 1_I4P, R8P) / real(NY - 1_I4P, R8P) ; enddo
do k = 1_I4P, NC
   t = 2.0_R8P * PI * real(k - 1_I4P, R8P) / real(NC - 1_I4P, R8P)
   cx(k) = cos(t) ; cy(k) = sin(t)
enddo

! Three-mode transient wake: damped 6 Hz mode, weakly growing 15 Hz harmonic, and decaying mean-drift mode
do iy = 1_I4P, NY
   y = yg(iy)
   do ix = 1_I4P, NX
      x = xg(ix) ; id = ix + (iy - 1_I4P) * NX
      do it = 1_I4P, NS
         t = real(it - 1_I4P, R8P) * DT
         snaps(id, it) = 1.2_R8P * exp(S1 * t) * exp(-0.9_R8P * y * y) * cos(2.0_R8P * PI * (F1 * t - 0.6_R8P * x)) + &
                         0.6_R8P * exp(S2 * t) * y * exp(-1.1_R8P * y * y) * sin(2.0_R8P * PI * (F2 * t - 1.1_R8P * x)) + &
                         0.5_R8P * exp(S3 * t) * exp(-0.5_R8P * y * y) * cos(0.5_R8P * PI * x)
      enddo
   enddo
enddo

!region dmd
call dmd_snapshots(snaps, DT, dmd, rank=5_I4P)
!endregion dmd

k_f1 = 1_I4P ; k_f2 = 1_I4P
do k = 1_I4P, dmd%rank
   mu_re(k) = real(dmd%eigenvalues(k), R8P) ; mu_im(k) = aimag(dmd%eigenvalues(k))
   if (abs(dmd%freq(k) - F1) < abs(dmd%freq(k_f1) - F1)) k_f1 = k
   if (abs(dmd%freq(k) - F2) < abs(dmd%freq(k_f2) - F2)) k_f2 = k
enddo

tpl%n = [NX, NY] ; tpl%lo = [0.0_R8P, -1.5_R8P]
tpl%spacing = [4.0_R8P / real(NX - 1_I4P, R8P), 3.0_R8P / real(NY - 1_I4P, R8P)]
allocate(tpl%values(NX, NY)) ; tpl%values = 0.0_R8P
call dmd%mode_to_plane(k_f1, tpl, pl1, part='real')
call dmd%mode_to_plane(k_f2, tpl, pl2, part='real')
m1 = pl1%values ; m2 = pl2%values

call fig%init(width=1080_I4P, height=380_I4P)
call fig%set_multiplot(1_I4P, 3_I4P, title='Exact Dynamic Mode Decomposition (DMD): Ritz Spectrum & Spatial Modes')

call fig%set_title('Discrete Ritz Eigenvalues (Unit Circle)')
call fig%set_xlabel('Re(mu)') ; call fig%set_ylabel('Im(mu)')
call fig%set_xrange(-1.25_R8P, 1.25_R8P) ; call fig%set_yrange(-1.25_R8P, 1.25_R8P) ; call fig%set_grid(.true.)
call fig%set_key(position='top left')
call fig%plot(cx, cy, title='|mu| = 1', lw=1.2_R8P, dt=2_I4P)
call fig%plot(mu_re(1:dmd%rank), mu_im(1:dmd%rank), with='points', pt=7_I4P, ps=1.3_R8P, title='Ritz mu_j')

call fig%next_panel()
call fig%set_grid(.false.)
call fig%set_xrange(0.0_R8P, 4.0_R8P) ; call fig%set_yrange(-1.5_R8P, 1.5_R8P)
call fig%set_title('Damped Mode (f = 6 Hz, sigma = -0.35)')
call fig%set_xlabel('x / D') ; call fig%set_ylabel('y / D')
call fig%set_palette('vik') ; call fig%set_colorbox(.false.)
call fig%image(m1, xg, yg)

call fig%next_panel()
call fig%set_xrange(0.0_R8P, 4.0_R8P) ; call fig%set_yrange(-1.5_R8P, 1.5_R8P)
call fig%set_title('Growing Mode (f = 15 Hz, sigma = +0.12)')
call fig%set_xlabel('x / D') ; call fig%set_ylabel('y / D')
call fig%set_palette('vik') ; call fig%set_colorbox(.false.)
call fig%image(m2, xg, yg)

call fig%save('cb_modal_dmd.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call dmd%free()
endprogram cb_modal_dmd
