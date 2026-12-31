!< Cookbook example: 2D Fast-LIC and Color-LIC of a twin-vortex shear flow around an immersed cylinder.
!run cb_optical_lic cb_optical_lic
program cb_optical_lic
use foresight, only : I4P, R8P, color_lic, figure_object, lic_2d

implicit none
integer(I4P), parameter :: NX = 280_I4P, NY = 180_I4P
real(R8P)               :: u(NX, NY), v(NX, NY), speed(NX, NY), xax(NX), yax(NY)
real(R8P), allocatable  :: lic(:,:), rgb(:,:,:)
logical                 :: mask(NX, NY)
real(R8P)               :: x, y, dx, dy, r2, a2, vx1, vy1, vx2, vy2, d1, d2, g1, g2
integer(I4P)            :: i, j, ios
character(len=:), allocatable :: msg
type(figure_object)     :: fig

dx = 4.2_R8P / real(NX, R8P)
dy = 2.7_R8P / real(NY, R8P)
do i = 1_I4P, NX
   xax(i) = -1.3_R8P + (real(i, R8P) - 0.5_R8P) * dx
enddo
do j = 1_I4P, NY
   yax(j) = -1.35_R8P + (real(j, R8P) - 0.5_R8P) * dy
enddo

! Potential cylinder flow + counter-rotating Lamb-Oseen wake vortex pair
a2 = 0.36_R8P**2
do j = 1_I4P, NY
   y = yax(j)
   do i = 1_I4P, NX
      x = xax(i)
      r2 = x * x + y * y
      mask(i, j) = (r2 <= a2)
      if (mask(i, j)) then
         u(i, j) = 0.0_R8P ; v(i, j) = 0.0_R8P ; speed(i, j) = 0.0_R8P
      else
         u(i, j) = 1.0_R8P - a2 * (x * x - y * y) / (r2 * r2)
         v(i, j) = -2.0_R8P * a2 * x * y / (r2 * r2)
         ! Counter-rotating wake vortices at (1.15, +-0.42)
         d1 = (x - 1.15_R8P)**2 + (y - 0.42_R8P)**2 + 0.045_R8P
         d2 = (x - 1.15_R8P)**2 + (y + 0.42_R8P)**2 + 0.045_R8P
         g1 = 0.65_R8P * (1.0_R8P - exp(-d1 / 0.14_R8P)) / d1
         g2 = 0.65_R8P * (1.0_R8P - exp(-d2 / 0.14_R8P)) / d2
         vx1 = -g1 * (y - 0.42_R8P) ; vy1 = g1 * (x - 1.15_R8P)
         vx2 =  g2 * (y + 0.42_R8P) ; vy2 = -g2 * (x - 1.15_R8P)
         u(i, j) = u(i, j) + vx1 + vx2
         v(i, j) = v(i, j) + vy1 + vy2
         speed(i, j) = hypot(u(i, j), v(i, j))
      endif
   enddo
enddo

!region lic
call lic_2d(u, v, lic, length=16_I4P, step=0.5_R8P, contrast=1.15_R8P, dx=dx, dy=dy)
call color_lic(lic, speed, rgb, palette='inferno', clim=[0.0_R8P, 2.2_R8P], blend=0.72_R8P)
!endregion lic

where (mask)
   lic = 0.10_R8P
   rgb(1, :, :) = 0.14_R8P ; rgb(2, :, :) = 0.16_R8P ; rgb(3, :, :) = 0.19_R8P
endwhere

call fig%init(width=1040_I4P, height=440_I4P)
call fig%set_multiplot(1_I4P, 2_I4P, title='2D Line Integral Convolution (cylinder + wake vortex pair)')

call fig%set_title('Grayscale Fast-LIC (Hann L = 16 px)')
call fig%set_palette('gray') ; call fig%set_cbrange(0.0_R8P, 1.0_R8P) ; call fig%set_colorbox(.false.)
call fig%set_size(ratio=-1.0_R8P)
call fig%image(lic, xax, yax)

call fig%next_panel()
call fig%set_title('Color-LIC (velocity magnitude, inferno)')
call fig%set_size(ratio=-1.0_R8P)
call fig%rgbimage(255.0_R8P * rgb(1, :, :), 255.0_R8P * rgb(2, :, :), 255.0_R8P * rgb(3, :, :), xax, yax)

call fig%save('cb_optical_lic.png', iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
endprogram cb_optical_lic
