program cb_adam_amr_split
! Inspired by ADAM's z-slice-sch-rho-grid: inverted grayscale pseudo-schlieren on top, density + multi-level
! color-coded AMR grid (cyan / magenta / royal blue by refinement level) on bottom, with sphere body overlay.
!run cb_adam_amr_split cb_adam_amr_split
use foresight, only : figure_object, plate_begin, plate_colorbar_pill, plate_split, schlieren_filter, I4P, R8P
implicit none
integer(I4P), parameter :: NX = 460_I4P, NY = 190_I4P, NC = 73_I4P
real(R8P),    parameter :: PI = acos(-1.0_R8P), R_SPH = 0.28_R8P
type(figure_object)     :: fig
real(R8P)               :: xs(NX), ys(NY), rho(NX, NY), grad(NX, NY), cx(NC), cy(NC)
real(R8P), allocatable  :: sch(:,:), sch_inv(:,:)
real(R8P), allocatable  :: lx0(:), ly0(:), lx1(:), ly1(:), lx2(:), ly2(:), lx3(:), ly3(:)
real(R8P)               :: x, y, r_bow, r_int, r_vort, th
integer(I4P)            :: i, j, ios
character(len=:), allocatable :: msg

do i = 1_I4P, NX
   xs(i) = -2.0_R8P + (real(i, R8P) - 0.5_R8P) * 4.6_R8P / real(NX, R8P)
enddo
do j = 1_I4P, NY
   ys(j) = (real(j, R8P) - 0.5_R8P) * 1.9_R8P / real(NY, R8P)
enddo

! Synthetic shock-sphere interaction: incident shock at x = 1.85, detached bow shock, Mach stem, slip line & wake
do j = 1_I4P, NY
   y = ys(j)
   do i = 1_I4P, NX
      x = xs(i)
      r_bow = sqrt(max(1.85_R8P * (x + 0.52_R8P), 0.0_R8P))
      r_int = sqrt(max(0.85_R8P * (x + 0.08_R8P), 0.0_R8P))
      r_vort = hypot(x - 1.55_R8P, y - 0.14_R8P)
      if (x > 1.85_R8P) then
         rho(i, j) = 1.4_R8P
      elseif (x >= -0.54_R8P .and. y < r_bow) then
         rho(i, j) = 4.6_R8P + 3.2_R8P * exp(-((x + 0.10_R8P)**2 + y * y) / 0.28_R8P) + &
                     1.4_R8P * exp(-((y - r_int) / 0.12_R8P)**2) * merge(1.0_R8P, 0.0_R8P, x > 0.05_R8P) - &
                     1.6_R8P * exp(-(r_vort / 0.14_R8P)**2)
      else
         rho(i, j) = 3.8_R8P
      endif
      grad(i, j) = 0.0_R8P
      if (x >= -0.56_R8P .and. x <= 1.87_R8P) then
         grad(i, j) = 1.0_R8P * exp(-((y - r_bow) / 0.018_R8P)**2) + &
                      0.50_R8P * exp(-((y - r_int) / 0.028_R8P)**2) * merge(1.0_R8P, 0.0_R8P, x > 0.02_R8P) + &
                      0.40_R8P * exp(-((y - 0.18_R8P * (1.0_R8P + 0.18_R8P * sin(5.5_R8P * x))) / 0.024_R8P)**2) * &
                      merge(1.0_R8P, 0.0_R8P, x > 0.25_R8P .and. x < 1.80_R8P) + &
                      0.55_R8P * exp(-((r_vort - 0.085_R8P) / 0.016_R8P)**2)
      endif
      if (abs(x - 1.85_R8P) < 0.06_R8P) grad(i, j) = max(grad(i, j), 0.95_R8P * exp(-((x - 1.85_R8P) / 0.014_R8P)**2))
      if (x * x + y * y <= R_SPH * R_SPH) then
         grad(i, j) = 0.0_R8P ; rho(i, j) = 4.2_R8P
      endif
   enddo
enddo
call schlieren_filter(grad, sch, exp_map=.true., gain=5.5_R8P)
sch_inv = 1.0_R8P - sch

! Build 4-level adaptive quadtree grid lines in the lower half-plane (y <= 0) matching ADAM's color-coded AMR
call build_quadtree_lines(lx0, ly0, lx1, ly1, lx2, ly2, lx3, ly3)

do i = 1_I4P, NC
   th = 2.0_R8P * PI * real(i - 1_I4P, R8P) / real(NC - 1_I4P, R8P)
   cx(i) = R_SPH * cos(th) ; cy(i) = R_SPH * sin(th)
enddo

!region plate
call plate_begin(fig, 920_I4P, 760_I4P, background='#f0f0f2', multiplot=.true.)
call plate_split(fig, sch_inv, rho, xs, ys, top_palette='gray', bot_palette='inferno', &
                 top_range=[0.0_R8P, 1.0_R8P], bot_range=[1.4_R8P, 9.2_R8P])
call fig%plot(lx0, ly0, with='lines', lc='#d8d8d8', lw=0.55_R8P)
call fig%plot(lx1, ly1, with='lines', lc='#00c8d8', lw=0.65_R8P)
call fig%plot(lx2, ly2, with='lines', lc='#e040fb', lw=0.70_R8P)
call fig%plot(lx3, ly3, with='lines', lc='#2962ff', lw=0.75_R8P)
call fig%plot(cx, cy, with='filledcurves', lc='#e2c822', fs='solid 1')
call fig%plot(cx, cy, with='lines', lc='#4a4210', lw=1.2_R8P)
call plate_colorbar_pill(fig, 0.02_R8P, 0.81_R8P, 0.28_R8P, 0.16_R8P, 'gray',    0.0_R8P, 1.0_R8P, 'Pseudo-schlieren')
call plate_colorbar_pill(fig, 0.02_R8P, 0.03_R8P, 0.28_R8P, 0.16_R8P, 'inferno', 1.4_R8P, 9.2_R8P, 'Density + AMR grid')
call fig%save('cb_adam_amr_split.png', iostat=ios, iomsg=msg)
!endregion plate
if (ios /= 0_I4P) error stop msg

contains
   subroutine build_quadtree_lines(x0, y0, x1, y1, x2, y2, x3, y3)
   real(R8P), allocatable, intent(out) :: x0(:), y0(:), x1(:), y1(:), x2(:), y2(:), x3(:), y3(:)
   real(R8P), allocatable              :: bx(:), by(:)
   integer(I4P)                        :: n0, n1, n2, n3, ix, iy, max_pts
   real(R8P)                           :: dx, xa, xb, ya, yb

   max_pts = 40000_I4P
   allocate(x0(max_pts), y0(max_pts), x1(max_pts), y1(max_pts), x2(max_pts), y2(max_pts), x3(max_pts), y3(max_pts))
   n0 = 0_I4P ; n1 = 0_I4P ; n2 = 0_I4P ; n3 = 0_I4P
   dx = 0.64_R8P
   do iy = 0_I4P, 2_I4P
      yb = -real(iy, R8P) * dx ; ya = max(yb - dx, -1.9_R8P)
      do ix = 0_I4P, 7_I4P
         xa = -2.0_R8P + real(ix, R8P) * dx ; xb = min(xa + dx, 2.6_R8P)
         if (xa >= 2.6_R8P) cycle
         call refine_cell(xa, xb, ya, yb, 0_I4P, x0, y0, n0, x1, y1, n1, x2, y2, n2, x3, y3, n3)
      enddo
   enddo
   x0 = x0(1:n0) ; y0 = y0(1:n0)
   x1 = x1(1:n1) ; y1 = y1(1:n1)
   x2 = x2(1:n2) ; y2 = y2(1:n2)
   x3 = x3(1:n3) ; y3 = y3(1:n3)
   if (allocated(bx)) deallocate(bx, by)
   endsubroutine build_quadtree_lines

   recursive subroutine refine_cell(xa, xb, ya, yb, lev, x0, y0, n0, x1, y1, n1, x2, y2, n2, x3, y3, n3)
   real(R8P),    intent(in)    :: xa, xb, ya, yb
   integer(I4P), intent(in)    :: lev
   real(R8P),    intent(inout) :: x0(:), y0(:), x1(:), y1(:), x2(:), y2(:), x3(:), y3(:)
   integer(I4P), intent(inout) :: n0, n1, n2, n3
   real(R8P)                   :: xm, ym, rc, r_bow, d_sh, d_sph, d_inc, h
   logical                     :: need_sub

   xm = 0.5_R8P * (xa + xb) ; ym = 0.5_R8P * (ya + yb) ; h = max(xb - xa, yb - ya)
   rc = abs(ym)
   r_bow = sqrt(max(1.85_R8P * (xm + 0.52_R8P), 0.0_R8P))
   d_sh = merge(abs(rc - r_bow), 9.0_R8P, xm > -0.65_R8P .and. xm < 1.95_R8P)
   d_sph = abs(hypot(xm, ym) - R_SPH)
   d_inc = abs(xm - 1.85_R8P)
   need_sub = .false.
   if (lev < 3_I4P) then
      if (d_sh < 1.25_R8P * h .or. d_sph < 1.15_R8P * h .or. d_inc < 0.85_R8P * h) need_sub = .true.
      if (lev < 2_I4P .and. xm > -0.2_R8P .and. xm < 1.85_R8P .and. rc < r_bow + 0.2_R8P) need_sub = .true.
   endif
   if (need_sub) then
      call refine_cell(xa, xm, ya, ym, lev + 1_I4P, x0, y0, n0, x1, y1, n1, x2, y2, n2, x3, y3, n3)
      call refine_cell(xm, xb, ya, ym, lev + 1_I4P, x0, y0, n0, x1, y1, n1, x2, y2, n2, x3, y3, n3)
      call refine_cell(xa, xm, ym, yb, lev + 1_I4P, x0, y0, n0, x1, y1, n1, x2, y2, n2, x3, y3, n3)
      call refine_cell(xm, xb, ym, yb, lev + 1_I4P, x0, y0, n0, x1, y1, n1, x2, y2, n2, x3, y3, n3)
   else
      select case (lev)
      case (0_I4P) ; call push_box(x0, y0, n0, xa, xb, ya, yb)
      case (1_I4P) ; call push_box(x1, y1, n1, xa, xb, ya, yb)
      case (2_I4P) ; call push_box(x2, y2, n2, xa, xb, ya, yb)
      case default ; call push_box(x3, y3, n3, xa, xb, ya, yb)
      endselect
   endif
   endsubroutine refine_cell

   subroutine push_box(bx, by, n, xa, xb, ya, yb)
   use, intrinsic :: ieee_arithmetic, only : ieee_quiet_nan, ieee_value
   real(R8P),    intent(inout) :: bx(:), by(:)
   integer(I4P), intent(inout) :: n
   real(R8P),    intent(in)    :: xa, xb, ya, yb
   real(R8P)                   :: nan_v

   if (n + 6_I4P > size(bx, kind=I4P)) return
   nan_v = ieee_value(1.0_R8P, ieee_quiet_nan)
   bx(n+1) = xa ; by(n+1) = ya
   bx(n+2) = xb ; by(n+2) = ya
   bx(n+3) = xb ; by(n+3) = yb
   bx(n+4) = xa ; by(n+4) = yb
   bx(n+5) = xa ; by(n+5) = ya
   bx(n+6) = nan_v ; by(n+6) = nan_v
   n = n + 6_I4P
   endsubroutine push_box
endprogram cb_adam_amr_split
