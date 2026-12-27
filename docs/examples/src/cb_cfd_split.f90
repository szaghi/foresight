program cb_cfd_split
!run cb_cfd_split cb_cfd_split
use foresight, only : figure_object, mesh_block_outlines, mesh_object, plate_begin, plate_body_overlay, &
                      plate_colorbar_pill, plate_split, schlieren_filter, surface_object, I4P, R8P
implicit none
integer(I4P), parameter :: NX = 280_I4P, NY = 110_I4P
type(figure_object)     :: fig
type(mesh_object)       :: mesh
type(surface_object)    :: body
real(R8P)               :: xs(NX), ys(NY), mach(NX, NY), grad(NX, NY), poly(2, 4), x, y, xs_sh, d, xp, yp
real(R8P), allocatable  :: sch(:,:), bx(:), by(:)
integer(I4P)            :: i, j, ios, g(2, 3)
character(len=:), allocatable :: msg

do i = 1_I4P, NX
   xs(i) = -0.8_R8P + (real(i, R8P) - 0.5_R8P) * 7.8_R8P / real(NX, R8P)
enddo
do j = 1_I4P, NY
   ys(j) = (real(j, R8P) - 0.5_R8P) * 3.0_R8P / real(NY, R8P)
enddo
poly(:, 1) = [0.0_R8P, 0.0_R8P]
poly(:, 2) = [5.0_R8P, 0.0_R8P]
poly(:, 3) = [5.0_R8P, 0.5_R8P]
poly(:, 4) = [2.25_R8P, 0.5_R8P]
call body%set_loop(poly, ios, msg)

! 2-level AMR block layout for the outline overlay
g = 0_I4P
call mesh%init(6_I4P, ['rho'], null_axis=[.false., .false., .true.])
call mesh%set_block(1_I4P, 'c0', [-0.8_R8P, 0.0_R8P, 0.0_R8P], [0.25_R8P, 0.25_R8P, 1.0_R8P], [16_I4P, 12_I4P, 1_I4P], &
                    g, iostat=ios, iomsg=msg)
call mesh%set_block(2_I4P, 'c1', [3.2_R8P, 0.0_R8P, 0.0_R8P], [0.25_R8P, 0.25_R8P, 1.0_R8P], [16_I4P, 12_I4P, 1_I4P], &
                    g, iostat=ios, iomsg=msg)
call mesh%set_block(3_I4P, 'f0', [-0.2_R8P, 0.0_R8P, 0.0_R8P], [0.125_R8P, 0.125_R8P, 1.0_R8P], [16_I4P, 10_I4P, 1_I4P], &
                    g, iostat=ios, iomsg=msg)
call mesh%set_block(4_I4P, 'f1', [1.8_R8P, 0.0_R8P, 0.0_R8P], [0.125_R8P, 0.125_R8P, 1.0_R8P], [16_I4P, 10_I4P, 1_I4P], &
                    g, iostat=ios, iomsg=msg)
call mesh%set_block(5_I4P, 'f2', [3.8_R8P, 0.0_R8P, 0.0_R8P], [0.125_R8P, 0.125_R8P, 1.0_R8P], [16_I4P, 10_I4P, 1_I4P], &
                    g, iostat=ios, iomsg=msg)
call mesh%set_block(6_I4P, 'f3', [0.0_R8P, 0.0_R8P, 0.0_R8P], [0.0625_R8P, 0.0625_R8P, 1.0_R8P], [24_I4P, 12_I4P, 1_I4P], &
                    g, iostat=ios, iomsg=msg)

do j = 1_I4P, NY
   y = ys(j)
   xs_sh = y / tan(31.2_R8P * acos(-1.0_R8P) / 180.0_R8P)
   do i = 1_I4P, NX
      x = xs(i)
      d = (x - xs_sh) / 0.08_R8P
      xp = (x - (2.25_R8P + 1.65_R8P * max(y - 0.5_R8P, 0.0_R8P))) / 0.22_R8P
      yp = (x - (5.0_R8P + 1.9_R8P * max(y - 0.5_R8P, 0.0_R8P))) / 0.16_R8P
      mach(i, j) = 2.08_R8P - 0.42_R8P * 0.5_R8P * (1.0_R8P + tanh(d)) + &
                   0.28_R8P * 0.5_R8P * (1.0_R8P + tanh(xp)) * exp(-0.18_R8P * y) - &
                   0.95_R8P * exp(-((x - 5.9_R8P) / 0.9_R8P)**2 - (y / 0.45_R8P)**2) * &
                   0.5_R8P * (1.0_R8P + tanh((x - 5.0_R8P) / 0.08_R8P))
      grad(i, j) = 1.0_R8P / (cosh(d)**2) + 0.35_R8P / (cosh(xp)**2) + 0.45_R8P / (cosh(yp)**2) + &
                   0.55_R8P * exp(-((x - (6.1_R8P + 1.5_R8P * max(y - 0.3_R8P, 0.0_R8P))) / 0.12_R8P)**2)
   enddo
enddo
call schlieren_filter(grad, sch, exp_map=.true., gain=6.0_R8P)
call mesh_block_outlines(mesh, bx, by, mirror_y=.true., xmin=-0.8_R8P, xmax=7.0_R8P, ymin=-3.0_R8P, ymax=3.0_R8P)

!region split
call plate_begin(fig, 900_I4P, 420_I4P, background='#000000', multiplot=.true.)
call plate_split(fig, mach, sch, xs, ys, top_palette='magma', bot_palette='gray', &
                 top_range=[0.8_R8P, 2.2_R8P], bot_range=[0.0_R8P, 1.0_R8P])
call fig%plot(bx, by, with='lines', lc='#cccccc', lw=0.45_R8P)
call plate_body_overlay(fig, body, color='#9aa0a6', mirror_y=.true.)
call plate_colorbar_pill(fig, 0.02_R8P, 0.77_R8P, 0.30_R8P, 0.20_R8P, 'magma', 0.8_R8P, 2.2_R8P, 'Mach number')
call fig%save('cb_cfd_split.png')
!endregion split
endprogram cb_cfd_split
