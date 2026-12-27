!< foresight_streamlines_test: verify 2D RK4 streamlines (Rankine half-body, potential cylinder, body mask,
!< Jobard-Lefer wake seeding, AMR mesh_streamlines, and script `streamlines` keyword).
program foresight_streamlines_test
use, intrinsic :: ieee_arithmetic, only : ieee_is_nan
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight, only : figure_object, mesh_object, mesh_streamlines, script_object, seed_inflow_rake, streamline_set, &
                      surface_object, trace_streamlines, trace_streamlines_even, write_vtk, I4P, R8P
use foresight_png, only : png_read

implicit none
real(R8P), parameter          :: PI = acos(-1.0_R8P)
logical                       :: passed(5)
integer(I4P)                  :: i

passed = .false.
passed(1) = check_rankine()
passed(2) = check_cylinder_and_mask()
passed(3) = check_jobard_lefer_wake()
passed(4) = check_amr_mesh_and_figure()
passed(5) = check_script_streamlines()

do i = 1_I4P, size(passed, kind=I4P)
   if (.not. passed(i)) write(output_unit, '(A,I0,A)') 'streamlines check ', i, ' FAILED'
enddo
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(passed)
if (.not. all(passed)) error stop 'foresight_streamlines_test failed'

contains

   logical function check_rankine()
   !< Rankine half-body: psi(x,y) = U*y + (m/(2*pi))*atan2(y, x). Verify |dpsi| <= 1e-4 over 12 radii.
   integer(I4P), parameter :: NX = 240_I4P, NY = 120_I4P
   real(R8P), parameter    :: U0 = 1.0_R8P, Q = 1.0_R8P ! m/(2*pi) = Q, nose at x = -Q/U0 = -1
   real(R8P)               :: ext(4), dx, dy, x, y, r2, psi0, psi, err, max_err, span_x
   real(R8P)               :: u(NX, NY), v(NX, NY)
   real(R8P), allocatable  :: seeds(:,:)
   type(streamline_set)    :: sl
   integer(I4P)            :: i, j, k, p0, p1, m

   ext = [-6.0_R8P, 6.0_R8P, 0.25_R8P, 6.25_R8P]
   dx = (ext(2) - ext(1)) / real(NX, R8P)
   dy = (ext(4) - ext(3)) / real(NY, R8P)
   do j = 1_I4P, NY
      y = ext(3) + (real(j, R8P) - 0.5_R8P) * dy
      do i = 1_I4P, NX
         x = ext(1) + (real(i, R8P) - 0.5_R8P) * dx
         r2 = x * x + y * y
         u(i, j) = U0 + Q * x / r2
         v(i, j) = Q * y / r2
      enddo
   enddo

   call seed_inflow_rake(-5.8_R8P, 0.45_R8P, 4.8_R8P, 12_I4P, seeds, cluster=1.4_R8P)
   call trace_streamlines(u, v, ext, seeds, sl, direction='forward')

   max_err = 0.0_R8P
   span_x = 1.0e9_R8P
   do k = 1_I4P, sl%count
      p0 = sl%starts(k)
      p1 = p0 + sl%lengths(k) - 1_I4P
      psi0 = U0 * sl%y(p0) + Q * atan2(sl%y(p0), sl%x(p0))
      span_x = min(span_x, sl%x(p1) - sl%x(p0))
      do m = p0, p1
         psi = U0 * sl%y(m) + Q * atan2(sl%y(m), sl%x(m))
         err = abs(psi - psi0)
         if (err > max_err) max_err = err
      enddo
   enddo
   write(output_unit, '(A,ES10.3,A,F6.2,A,I0)') 'rankine max|dpsi|=', max_err, ' min_span=', span_x, ' lines=', sl%count
   check_rankine = sl%count == 12_I4P .and. span_x > 10.5_R8P .and. max_err <= 1.0e-4_R8P
   endfunction check_rankine

   logical function check_cylinder_and_mask()
   !< Potential cylinder R=1: psi = U*y*(1 - R^2/r^2). Verify |dpsi| <= 1e-4 over 10+ radii and 0 points inside mask.
   integer(I4P), parameter :: NX = 240_I4P, NY = 120_I4P
   real(R8P), parameter    :: R = 1.0_R8P, U0 = 1.0_R8P
   real(R8P)               :: ext(4), dx, dy, x, y, r2, r4, psi0, psi, err, max_err, span_x
   real(R8P)               :: u(NX, NY), v(NX, NY)
   logical                 :: mask(NX, NY)
   real(R8P), allocatable  :: seeds(:,:)
   type(streamline_set)    :: sl
   integer(I4P)            :: i, j, k, p0, p1, m, ic, jc, in_mask, long_lines

   ext = [-6.0_R8P, 6.0_R8P, 0.0_R8P, 6.0_R8P]
   dx = (ext(2) - ext(1)) / real(NX, R8P)
   dy = (ext(4) - ext(3)) / real(NY, R8P)
   do j = 1_I4P, NY
      y = ext(3) + (real(j, R8P) - 0.5_R8P) * dy
      do i = 1_I4P, NX
         x = ext(1) + (real(i, R8P) - 0.5_R8P) * dx
         r2 = x * x + y * y
         mask(i, j) = r2 <= (1.02_R8P * R)**2
         if (r2 < 0.04_R8P) then
            u(i, j) = 0.0_R8P ; v(i, j) = 0.0_R8P
         else
            r4 = r2 * r2
            u(i, j) = U0 * (1.0_R8P - R * R * (x * x - y * y) / r4)
            v(i, j) = -2.0_R8P * U0 * R * R * x * y / r4
         endif
      enddo
   enddo

   ! Include seeds right near the stagnation line (y=0.05) to test body-mask stopping too
   call seed_inflow_rake(-5.8_R8P, 0.05_R8P, 4.5_R8P, 16_I4P, seeds, cluster=1.5_R8P)
   call trace_streamlines(u, v, ext, seeds, sl, direction='forward', mask=mask)

   max_err = 0.0_R8P
   in_mask = 0_I4P
   long_lines = 0_I4P
   do k = 1_I4P, sl%count
      p0 = sl%starts(k)
      p1 = p0 + sl%lengths(k) - 1_I4P
      span_x = sl%x(p1) - sl%x(p0)
      if (span_x > 10.5_R8P) long_lines = long_lines + 1_I4P
      r2 = sl%x(p0)**2 + sl%y(p0)**2
      psi0 = U0 * sl%y(p0) * (1.0_R8P - R * R / r2)
      do m = p0, p1
         ic = min(max(int(floor((sl%x(m) - ext(1)) / dx), I4P) + 1_I4P, 1_I4P), NX)
         jc = min(max(int(floor((sl%y(m) - ext(3)) / dy), I4P) + 1_I4P, 1_I4P), NY)
         if (mask(ic, jc)) in_mask = in_mask + 1_I4P
         r2 = sl%x(m)**2 + sl%y(m)**2
         psi = U0 * sl%y(m) * (1.0_R8P - R * R / r2)
         if (span_x > 10.5_R8P) then
            err = abs(psi - psi0)
            if (err > max_err) max_err = err
         endif
      enddo
   enddo
   write(output_unit, '(A,ES10.3,A,I0,A,I0)') 'cylinder max|dpsi|=', max_err, ' long=', long_lines, ' in_mask=', in_mask
   check_cylinder_and_mask = in_mask == 0_I4P .and. long_lines >= 12_I4P .and. max_err <= 1.0e-4_R8P
   endfunction check_cylinder_and_mask

   logical function check_jobard_lefer_wake()
   !< Recirculating wake vortex behind x > 0: verify Jobard-Lefer spacing, active_mask, and 0 points in solid.
   integer(I4P), parameter :: NX = 120_I4P, NY = 80_I4P
   real(R8P), parameter    :: DSEP = 0.25_R8P, DTEST = 0.125_R8P
   real(R8P)               :: ext(4), dx, dy, x, y, xr, yr, r2, d, min_cross_d
   real(R8P)               :: u(NX, NY), v(NX, NY)
   logical                 :: solid(NX, NY), wake(NX, NY)
   type(streamline_set)    :: sl
   integer(I4P)            :: i, j, k1, k2, m1, m2, ic, jc, bad_solid, bad_wake

   ext = [-1.0_R8P, 3.0_R8P, 0.0_R8P, 2.0_R8P]
   dx = (ext(2) - ext(1)) / real(NX, R8P)
   dy = (ext(4) - ext(3)) / real(NY, R8P)
   do j = 1_I4P, NY
      y = ext(3) + (real(j, R8P) - 0.5_R8P) * dy
      do i = 1_I4P, NX
         x = ext(1) + (real(i, R8P) - 0.5_R8P) * dx
         solid(i, j) = x < 0.0_R8P .and. y < 0.6_R8P
         wake(i, j) = x >= 0.0_R8P .and. x <= 2.6_R8P .and. y <= 1.4_R8P
         xr = x - 1.2_R8P
         yr = y - 0.65_R8P
         r2 = xr * xr + yr * yr
         ! Counter-clockwise recirculation vortex + weak shear
         u(i, j) = -yr * exp(-1.5_R8P * r2) + 0.12_R8P * (y - 0.5_R8P)
         v(i, j) = xr * exp(-1.5_R8P * r2)
      enddo
   enddo

   call trace_streamlines_even(u, v, ext, DSEP, sl, d_test=DTEST, mask=solid, active_mask=wake)

   bad_solid = 0_I4P ; bad_wake = 0_I4P
   min_cross_d = 1.0e9_R8P
   do k1 = 1_I4P, sl%count
      do m1 = sl%starts(k1), sl%starts(k1) + sl%lengths(k1) - 1_I4P
         ic = min(max(int(floor((sl%x(m1) - ext(1)) / dx), I4P) + 1_I4P, 1_I4P), NX)
         jc = min(max(int(floor((sl%y(m1) - ext(3)) / dy), I4P) + 1_I4P, 1_I4P), NY)
         if (solid(ic, jc)) bad_solid = bad_solid + 1_I4P
         if (.not. wake(ic, jc)) bad_wake = bad_wake + 1_I4P
      enddo
      do k2 = k1 + 1_I4P, sl%count
         do m1 = sl%starts(k1), sl%starts(k1) + sl%lengths(k1) - 1_I4P, 3_I4P
            do m2 = sl%starts(k2), sl%starts(k2) + sl%lengths(k2) - 1_I4P, 3_I4P
               d = hypot(sl%x(m1) - sl%x(m2), sl%y(m1) - sl%y(m2))
               if (d < min_cross_d) min_cross_d = d
            enddo
         enddo
      enddo
   enddo
   write(output_unit, '(A,I0,A,ES10.3,A,I0,A,I0)') 'wake lines=', sl%count, ' min_d=', min_cross_d, &
      ' bad_solid=', bad_solid, ' bad_wake=', bad_wake
   check_jobard_lefer_wake = sl%count >= 6_I4P .and. bad_solid == 0_I4P .and. bad_wake == 0_I4P .and. &
                             min_cross_d >= 0.90_R8P * DTEST
   endfunction check_jobard_lefer_wake

   logical function check_amr_mesh_and_figure()
   !< 2-level AMR mesh_object + surface_object circular .loop mask -> fig%mesh_streamlines -> PNG.
   integer(I4P), parameter       :: NC = 32_I4P, NF = 32_I4P, NLOOP = 64_I4P
   type(mesh_object)             :: mesh
   type(surface_object)          :: surf
   type(figure_object)           :: fig
   type(streamline_set)          :: sl
   real(R8P)                     :: uc(NC, NC, 1), vc(NC, NC, 1), uf(NF, NF, 1), vf(NF, NF, 1)
   real(R8P)                     :: x, y, r2, r4, th
   integer(I4P), allocatable     :: rgba(:,:,:)
   integer(I4P)                  :: i, j, ios, u_f, g(2, 3), inside_body
   character(len=:), allocatable :: msg

   g = 0_I4P
   call mesh%init(2_I4P, ['u', 'v'], null_axis=[.false., .false., .true.])
   ! Coarse background [-4, 4] x [-3, 3]
   call mesh%set_block(1_I4P, 'coarse', [-4.0_R8P, -3.0_R8P, 0.0_R8P], [8.0_R8P/NC, 6.0_R8P/NC, 1.0_R8P], &
                       [NC, NC, 1_I4P], g, iostat=ios, iomsg=msg)
   ! Fine refined patch [-2, 2] x [-2, 2] around cylinder R=0.8
   call mesh%set_block(2_I4P, 'fine', [-2.0_R8P, -2.0_R8P, 0.0_R8P], [4.0_R8P/NF, 4.0_R8P/NF, 1.0_R8P], &
                       [NF, NF, 1_I4P], g, iostat=ios, iomsg=msg)
   do j = 1_I4P, NC
      y = mesh%blocks(1)%center(2_I4P, j)
      do i = 1_I4P, NC
         x = mesh%blocks(1)%center(1_I4P, i)
         r2 = max(x * x + y * y, 0.04_R8P) ; r4 = r2 * r2
         uc(i, j, 1) = 1.0_R8P - 0.64_R8P * (x * x - y * y) / r4
         vc(i, j, 1) = -2.0_R8P * 0.64_R8P * x * y / r4
      enddo
   enddo
   do j = 1_I4P, NF
      y = mesh%blocks(2)%center(2_I4P, j)
      do i = 1_I4P, NF
         x = mesh%blocks(2)%center(1_I4P, i)
         r2 = max(x * x + y * y, 0.04_R8P) ; r4 = r2 * r2
         uf(i, j, 1) = 1.0_R8P - 0.64_R8P * (x * x - y * y) / r4
         vf(i, j, 1) = -2.0_R8P * 0.64_R8P * x * y / r4
      enddo
   enddo
   call mesh%set_field(1_I4P, 'u', uc, ios, msg)
   call mesh%set_field(1_I4P, 'v', vc, ios, msg)
   call mesh%set_field(2_I4P, 'u', uf, ios, msg)
   call mesh%set_field(2_I4P, 'v', vf, ios, msg)

   open(newunit=u_f, file='foresight_streamlines_cyl.loop', status='replace', action='write')
   do i = 0_I4P, NLOOP - 1_I4P
      th = 2.0_R8P * PI * real(i, R8P) / real(NLOOP, R8P)
      write(u_f, '(2ES20.12)') 0.8_R8P * cos(th), 0.8_R8P * sin(th)
   enddo
   close(u_f)
   call surf%load_loop('foresight_streamlines_cyl.loop', ios, msg)

   call mesh_streamlines(mesh, 'u', 'v', sl, points=128_I4P, n_inflow=14_I4P, cluster=1.2_R8P, surface=surf, &
                         iostat=ios, iomsg=msg)
   inside_body = 0_I4P
   do i = 1_I4P, sl%npts
      if (ieee_is_nan(sl%x(i))) cycle
      if (hypot(sl%x(i), sl%y(i)) < 0.72_R8P) inside_body = inside_body + 1_I4P
   enddo

   call fig%init(width=360_I4P, height=270_I4P)
   call fig%mesh_slice(mesh, 'sqrt(u*u + v*v)', points=128_I4P, iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call fig%mesh_streamlines(mesh, 'u', 'v', points=128_I4P, n_inflow=12_I4P, cluster=1.2_R8P, &
                                               surface=surf, lc='white', lw=1.0_R8P, iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call fig%save('foresight_streamlines_amr.png', iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call png_read('foresight_streamlines_amr.png', rgba, ios, msg)
   if (ios /= 0_I4P .and. allocated(msg)) write(output_unit, '(A)') 'amr streamlines err: '//trim(msg)

   call delete_file('foresight_streamlines_cyl.loop')
   call delete_file('foresight_streamlines_amr.png')
   check_amr_mesh_and_figure = .false.
   if (ios == 0_I4P .and. sl%count >= 12_I4P .and. inside_body == 0_I4P .and. allocated(rgba)) then
      check_amr_mesh_and_figure = size(rgba, 2) == 360_I4P
   endif
   endfunction check_amr_mesh_and_figure

   logical function check_script_streamlines()
   !< Script `plot 'FILE' mesh field 'u,v' streamlines n 10 cluster 1.3` on a VTK .vti file.
   integer(I4P), parameter       :: N = 24_I4P
   type(mesh_object)             :: mesh
   type(script_object)           :: scr
   real(R8P)                     :: u(N, N, 1), v(N, N, 1), x, y
   integer(I4P), allocatable     :: rgba(:,:,:)
   integer(I4P)                  :: i, j, ios, g(2, 3)
   character(len=:), allocatable :: msg

   g = 0_I4P
   call mesh%init(1_I4P, ['u', 'v'], null_axis=[.false., .false., .true.])
   call mesh%set_block(1_I4P, 'b0', [0.0_R8P, 0.0_R8P, 0.0_R8P], [2.0_R8P/N, 1.0_R8P/N, 1.0_R8P], &
                       [N, N, 1_I4P], g, iostat=ios, iomsg=msg)
   do j = 1_I4P, N
      y = mesh%blocks(1)%center(2_I4P, j)
      do i = 1_I4P, N
         x = mesh%blocks(1)%center(1_I4P, i)
         u(i, j, 1) = 1.0_R8P
         v(i, j, 1) = 0.25_R8P * sin(PI * x) * sin(PI * y)
      enddo
   enddo
   call mesh%set_field(1_I4P, 'u', u, ios, msg)
   call mesh%set_field(1_I4P, 'v', v, ios, msg)
   call write_vtk('foresight_streamlines_scr.vti', mesh, iostat=ios, iomsg=msg)
   if (ios == 0_I4P) then
      call scr%init('foresight_streamlines_scr.png')
      call scr%run_text('set terminal png size 320,200; set output "foresight_streamlines_scr.png"; '// &
                        'plot "foresight_streamlines_scr.vti" mesh null z field "u,v" streamlines n 10 cluster 1.3 '// &
                        'lw 1.2 lc rgb "#1f3a60" notitle', ios, msg)
   endif
   if (ios == 0_I4P) call png_read('foresight_streamlines_scr.png', rgba, ios, msg)
   if (ios /= 0_I4P .and. allocated(msg)) write(output_unit, '(A)') 'script streamlines err: '//trim(msg)
   call delete_file('foresight_streamlines_scr.vti')
   call delete_file('foresight_streamlines_scr.png')
   check_script_streamlines = .false.
   if (ios == 0_I4P .and. allocated(rgba)) check_script_streamlines = size(rgba, 2) == 320_I4P
   endfunction check_script_streamlines

   subroutine delete_file(path)
   character(len=*), intent(in) :: path
   integer(I4P)                 :: u, st
   open(newunit=u, file=path, status='old', iostat=st)
   if (st == 0_I4P) close(u, status='delete', iostat=st)
   endsubroutine delete_file
endprogram foresight_streamlines_test
