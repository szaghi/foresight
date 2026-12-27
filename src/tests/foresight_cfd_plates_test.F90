!< foresight_cfd_plates_test: verify publication 2D CFD plate composition (split Mach/schlieren + AMR outlines
!< + translucent colorbar pill, zoomed apex inset with callout connectors + sonic line, shadowgraph + RK4
!< streamlines + body silhouette, and 2x2 panels with AMR level map) to both SVG and standalone PNG.
program foresight_cfd_plates_test
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight, only : figure_object, mesh_block_outlines, mesh_object, plate_amr_levels, plate_begin, &
                      plate_body_overlay, plate_colorbar_pill, plate_inset, plate_scalar_rgb, plate_split, &
                      schlieren_filter, seed_inflow_rake, shadowgraph_filter, streamline_set, surface_object, &
                      trace_streamlines, trace_streamlines_even, I4P, R8P
use foresight_png, only : png_read

implicit none
logical      :: passed(5)
integer(I4P) :: i

passed = .false.
passed(1) = check_split_and_pill()
passed(2) = check_zoomed_inset()
passed(3) = check_shadowgraph_streamlines()
passed(4) = check_panels_amr_levels()
passed(5) = check_stl_plane_cut_body()

do i = 1_I4P, size(passed, kind=I4P)
   if (.not. passed(i)) write(output_unit, '(A,I0,A)') 'cfd_plates check ', i, ' FAILED'
enddo
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(passed)
if (.not. all(passed)) error stop 'foresight_cfd_plates_test failed'

contains

   subroutine build_synthetic_amr(mesh)
   !< Build a 2-level 2D AMR mesh (y >= 0 symmetry half) with a conical shock + wake.
   type(mesh_object), intent(out) :: mesh
   integer(I4P), parameter        :: N = 16_I4P
   real(R8P)                      :: r0(N, N, 1), r1(N, N, 1), x, y, xs
   integer(I4P)                   :: g(2, 3), i, j, ios
   character(len=:), allocatable  :: msg

   g = 0_I4P
   call mesh%init(3_I4P, ['rho'], null_axis=[.false., .false., .true.])
   call mesh%set_block(1_I4P, 'c0', [-1.0_R8P, 0.0_R8P, 0.0_R8P], [3.0_R8P/N, 2.5_R8P/N, 1.0_R8P], [N, N, 1_I4P], &
                       g, iostat=ios, iomsg=msg)
   call mesh%set_block(2_I4P, 'c1', [2.0_R8P, 0.0_R8P, 0.0_R8P], [3.0_R8P/N, 2.5_R8P/N, 1.0_R8P], [N, N, 1_I4P], &
                       g, iostat=ios, iomsg=msg)
   call mesh%set_block(3_I4P, 'f0', [0.0_R8P, 0.0_R8P, 0.0_R8P], [1.5_R8P/N, 1.25_R8P/N, 1.0_R8P], [N, N, 1_I4P], &
                       g, iostat=ios, iomsg=msg)
   do j = 1_I4P, N
      do i = 1_I4P, N
         x = mesh%blocks(1)%center(1_I4P, i) ; y = mesh%blocks(1)%center(2_I4P, j)
         xs = 1.4_R8P * y
         r0(i, j, 1) = 1.4_R8P + 0.8_R8P * 0.5_R8P * (1.0_R8P + tanh((x - xs) / 0.12_R8P))
         x = mesh%blocks(3)%center(1_I4P, i) ; y = mesh%blocks(3)%center(2_I4P, j)
         xs = 1.4_R8P * y
         r1(i, j, 1) = 1.4_R8P + 0.8_R8P * 0.5_R8P * (1.0_R8P + tanh((x - xs) / 0.12_R8P))
      enddo
   enddo
   call mesh%set_field(1_I4P, 'rho', r0, ios, msg)
   call mesh%set_field(2_I4P, 'rho', r0, ios, msg)
   call mesh%set_field(3_I4P, 'rho', r1, ios, msg)
   endsubroutine build_synthetic_amr

   logical function check_split_and_pill()
   !< Split top Mach (magma) / bottom mirrored schlieren (gray) + AMR outlines + translucent colorbar pill -> SVG & PNG.
   integer(I4P), parameter       :: NX = 160_I4P, NY = 64_I4P
   type(figure_object)           :: fig
   type(mesh_object)             :: mesh
   real(R8P)                     :: xs(NX), ys(NY), mach(NX, NY), grad(NX, NY), x, y, xs_shock, d
   real(R8P), allocatable        :: sch(:,:), bx(:), by(:)
   integer(I4P), allocatable     :: rgba(:,:,:)
   integer(I4P)                  :: i, j, ios, top_color, bot_gray
   character(len=:), allocatable :: msg

   do i = 1_I4P, NX
      xs(i) = -1.0_R8P + (real(i, R8P) - 0.5_R8P) * 6.0_R8P / real(NX, R8P)
   enddo
   do j = 1_I4P, NY
      ys(j) = (real(j, R8P) - 0.5_R8P) * 2.5_R8P / real(NY, R8P)
   enddo
   do j = 1_I4P, NY
      y = ys(j)
      xs_shock = 1.35_R8P * y
      do i = 1_I4P, NX
         x = xs(i)
         d = (x - xs_shock) / 0.10_R8P
         mach(i, j) = 2.08_R8P - 0.65_R8P * 0.5_R8P * (1.0_R8P + tanh(d))
         grad(i, j) = 1.0_R8P / (cosh(d)**2)
      enddo
   enddo
   call schlieren_filter(grad, sch, exp_map=.true., gain=6.0_R8P)
   call build_synthetic_amr(mesh)
   call mesh_block_outlines(mesh, bx, by, mirror_y=.true.)

   call plate_begin(fig, 640_I4P, 320_I4P, background='#000000', multiplot=.true.)
   call plate_split(fig, mach, sch, xs, ys, top_palette='magma', bot_palette='gray', &
                    top_range=[1.2_R8P, 2.2_R8P], bot_range=[0.0_R8P, 1.0_R8P])
   call fig%plot(bx, by, with='lines', lc='#cccccc', lw=0.4_R8P)
   call plate_colorbar_pill(fig, 0.02_R8P, 0.76_R8P, 0.34_R8P, 0.21_R8P, 'magma', 1.2_R8P, 2.2_R8P, 'Mach number')

   call fig%save('foresight_plate_split.svg', iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call fig%save('foresight_plate_split.png', iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call png_read('foresight_plate_split.png', rgba, ios, msg)

   check_split_and_pill = .false.
   if (ios == 0_I4P .and. allocated(rgba)) then
      top_color = 0_I4P ; bot_gray = 0_I4P
      do j = 10_I4P, 140_I4P ! top half of image (rows 1..160 in PNG top-down)
         do i = 260_I4P, 620_I4P
            if (abs(rgba(1, i, j) - rgba(3, i, j)) > 15_I4P) top_color = top_color + 1_I4P
         enddo
      enddo
      do j = 180_I4P, 310_I4P ! bottom half of image
         do i = 20_I4P, 620_I4P
            if (abs(rgba(1, i, j) - rgba(2, i, j)) <= 2_I4P .and. abs(rgba(2, i, j) - rgba(3, i, j)) <= 2_I4P) &
               bot_gray = bot_gray + 1_I4P
         enddo
      enddo
      check_split_and_pill = size(rgba, 2) == 640_I4P .and. size(rgba, 3) == 320_I4P .and. &
                             top_color > 10000_I4P .and. bot_gray > 50000_I4P .and. &
                             svg_is_valid('foresight_plate_split.svg')
   endif
   call delete_file('foresight_plate_split.svg')
   call delete_file('foresight_plate_split.png')
   endfunction check_split_and_pill

   logical function check_zoomed_inset()
   !< Magma schlieren plate + dashed sonic line + zoomed apex inset with callout connectors -> SVG & PNG.
   integer(I4P), parameter       :: NX = 140_I4P, NY = 80_I4P
   type(figure_object)           :: fig
   real(R8P)                     :: xs(NX), ys(NY), grad(NX, NY), x, y, d, s_x(20), s_y(20)
   real(R8P), allocatable        :: sch(:,:), r(:,:), g(:,:), b(:,:)
   real(R8P)                     :: parent_ext(4), inset_box(4), zoom_ext(4)
   integer(I4P), allocatable     :: rgba(:,:,:)
   integer(I4P)                  :: i, j, ios
   character(len=:), allocatable :: msg

   parent_ext = [-2.0_R8P, 8.0_R8P, 0.0_R8P, 5.0_R8P]
   zoom_ext = [-0.5_R8P, 1.3_R8P, 0.0_R8P, 1.0_R8P]
   inset_box = [0.60_R8P, 0.48_R8P, 0.36_R8P, 0.44_R8P]
   do i = 1_I4P, NX
      xs(i) = parent_ext(1) + (real(i, R8P) - 0.5_R8P) * (parent_ext(2) - parent_ext(1)) / real(NX, R8P)
   enddo
   do j = 1_I4P, NY
      ys(j) = parent_ext(3) + (real(j, R8P) - 0.5_R8P) * (parent_ext(4) - parent_ext(3)) / real(NY, R8P)
   enddo
   do j = 1_I4P, NY
      y = ys(j)
      do i = 1_I4P, NX
         x = xs(i)
         d = (x - (-0.25_R8P + 0.35_R8P * y * y)) / 0.14_R8P
         grad(i, j) = 1.0_R8P / (cosh(d)**2)
      enddo
   enddo
   call schlieren_filter(grad, sch, exp_map=.true., gain=6.0_R8P)
   call plate_scalar_rgb(sch, 'magma', r, g, b, vmin=0.0_R8P, vmax=1.0_R8P)
   do i = 1_I4P, 20_I4P
      s_y(i) = 0.05_R8P * real(i - 1_I4P, R8P)
      s_x(i) = 0.15_R8P + 0.5_R8P * s_y(i)
   enddo

   call plate_begin(fig, 640_I4P, 340_I4P, background='#000000', multiplot=.true.)
   call fig%rgbimage(r, g, b, xs, ys)
   call fig%plot(s_x, s_y, with='lines', lc='#7fb3e6', lw=1.2_R8P, dt=2_I4P)
   call fig%set_xrange(parent_ext(1), parent_ext(2))
   call fig%set_yrange(parent_ext(3), parent_ext(4))
   call fig%set_label('detached bow wave', 1.2_R8P, 3.6_R8P, color='#f3efe4', front=.true.)
   call fig%set_arrow(1.1_R8P, 3.5_R8P, 0.45_R8P, 1.5_R8P, lc='#f3efe4', lw=0.9_R8P, front=.true.)

   call plate_inset(fig, parent_ext, inset_box, zoom_ext, border_lc='#f3efe4', border_lw=1.2_R8P)
   call fig%rgbimage(r, g, b, xs, ys)
   call fig%plot(s_x, s_y, with='lines', lc='#7fb3e6', lw=1.2_R8P, dt=2_I4P)
   call fig%set_label('apex standoff', 0.35_R8P, 0.72_R8P, color='#f3efe4', front=.true.)

   call fig%save('foresight_plate_inset.svg', iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call fig%save('foresight_plate_inset.png', iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call png_read('foresight_plate_inset.png', rgba, ios, msg)

   check_zoomed_inset = .false.
   if (ios == 0_I4P .and. allocated(rgba)) then
      check_zoomed_inset = size(rgba, 2) == 640_I4P .and. size(rgba, 3) == 340_I4P .and. &
                           svg_is_valid('foresight_plate_inset.svg')
   endif
   call delete_file('foresight_plate_inset.svg')
   call delete_file('foresight_plate_inset.png')
   endfunction check_zoomed_inset

   logical function check_shadowgraph_streamlines()
   !< Shadowgraph + inflow rake & wake Jobard-Lefer streamlines + body silhouette -> SVG & PNG.
   integer(I4P), parameter       :: NX = 120_I4P, NY = 60_I4P
   type(figure_object)           :: fig
   type(surface_object)          :: body
   type(streamline_set)          :: sl_in, sl_w
   real(R8P)                     :: ext(4), xs(NX), ys(NY), u(NX, NY), v(NX, NY), lap(NX, NY)
   real(R8P), allocatable        :: sh(:,:), r(:,:), g(:,:), b(:,:), seeds(:,:)
   real(R8P)                     :: poly(2, 4), x, y, xr, yr, r2
   logical                       :: solid(NX, NY), wake(NX, NY)
   integer(I4P), allocatable     :: rgba(:,:,:)
   integer(I4P)                  :: i, j, ios
   character(len=:), allocatable :: msg

   ext = [-1.0_R8P, 5.0_R8P, 0.0_R8P, 2.5_R8P]
   do i = 1_I4P, NX
      xs(i) = ext(1) + (real(i, R8P) - 0.5_R8P) * (ext(2) - ext(1)) / real(NX, R8P)
   enddo
   do j = 1_I4P, NY
      ys(j) = ext(3) + (real(j, R8P) - 0.5_R8P) * (ext(4) - ext(3)) / real(NY, R8P)
   enddo
   poly(:, 1) = [0.0_R8P, 0.0_R8P]
   poly(:, 2) = [2.2_R8P, 0.0_R8P]
   poly(:, 3) = [2.2_R8P, 0.5_R8P]
   poly(:, 4) = [1.0_R8P, 0.5_R8P]
   call body%set_loop(poly, ios, msg)
   call body%mask_grid(xs, ys, 3_I4P, 0.0_R8P, 0.0_R8P, solid)

   do j = 1_I4P, NY
      y = ys(j)
      do i = 1_I4P, NX
         x = xs(i)
         lap(i, j) = -sin((x - 1.3_R8P * y) * 3.0_R8P) * exp(-2.0_R8P * (x - 1.3_R8P * y)**2)
         wake(i, j) = x > 2.25_R8P .and. x < 4.4_R8P .and. y < 0.75_R8P .and. (.not. solid(i, j))
         if (solid(i, j)) then
            u(i, j) = 0.0_R8P ; v(i, j) = 0.0_R8P
         else
            xr = x - 3.0_R8P ; yr = y - 0.35_R8P ; r2 = xr * xr + yr * yr
            u(i, j) = 1.0_R8P - 0.85_R8P * yr * exp(-2.5_R8P * r2)
            v(i, j) = 0.15_R8P * exp(-((x - 0.5_R8P)**2 + y**2)) + 0.85_R8P * xr * exp(-2.5_R8P * r2)
         endif
      enddo
   enddo
   call shadowgraph_filter(lap, sh, tanh_map=.true., gain=1.6_R8P, blur_sigma=1.0_R8P)
   call plate_scalar_rgb(sh, 'gray', r, g, b, vmin=0.0_R8P, vmax=1.0_R8P)
   call seed_inflow_rake(-0.9_R8P, 0.08_R8P, 2.35_R8P, 16_I4P, seeds, cluster=1.5_R8P)
   call trace_streamlines(u, v, ext, seeds, sl_in, direction='forward', mask=solid)
   call trace_streamlines_even(u, v, ext, spacing=0.22_R8P, lines=sl_w, mask=solid, active_mask=wake, existing=sl_in)

   call plate_begin(fig, 640_I4P, 260_I4P, background='#000000', multiplot=.false.)
   call fig%rgbimage(r, g, b, xs, ys)
   call fig%plot(sl_in%x, sl_in%y, with='lines', lc='#183059', lw=0.8_R8P)
   if (sl_w%npts > 0_I4P) call fig%plot(sl_w%x, sl_w%y, with='lines', lc='#183059', lw=0.8_R8P)
   call plate_body_overlay(fig, body, color='#0f0f0f')
   call fig%set_xrange(ext(1), ext(2))
   call fig%set_yrange(ext(3), ext(4))

   call fig%save('foresight_plate_stream.svg', iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call fig%save('foresight_plate_stream.png', iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call png_read('foresight_plate_stream.png', rgba, ios, msg)

   check_shadowgraph_streamlines = .false.
   if (ios == 0_I4P .and. allocated(rgba)) then
      check_shadowgraph_streamlines = size(rgba, 2) == 640_I4P .and. size(rgba, 3) == 260_I4P .and. &
                                      svg_is_valid('foresight_plate_stream.svg')
   endif
   call delete_file('foresight_plate_stream.svg')
   call delete_file('foresight_plate_stream.png')
   endfunction check_shadowgraph_streamlines

   logical function check_panels_amr_levels()
   !< 2x2 diagnostic panels with AMR level map in panel 4 -> SVG & PNG.
   type(figure_object)           :: fig
   type(mesh_object)             :: mesh
   integer(I4P), allocatable     :: rgba(:,:,:)
   integer(I4P)                  :: ios
   character(len=:), allocatable :: msg

   call build_synthetic_amr(mesh)
   call fig%init(width=640_I4P, height=440_I4P)
   call fig%set_multiplot(2_I4P, 2_I4P, title='2x2 CFD Panels + AMR Levels')
   call fig%set_palette('viridis') ; call fig%set_title('density')
   call fig%mesh_slice(mesh, 'rho', iostat=ios, iomsg=msg)
   call fig%next_panel() ; call fig%set_palette('magma') ; call fig%set_title('grad(rho)')
   if (ios == 0_I4P) call fig%mesh_slice(mesh, 'grad(rho)', iostat=ios, iomsg=msg)
   call fig%next_panel() ; call fig%set_palette('inferno') ; call fig%set_title('laplacian(rho)')
   if (ios == 0_I4P) call fig%mesh_slice(mesh, 'laplacian(rho)', iostat=ios, iomsg=msg)
   call fig%next_panel() ; call fig%set_title('AMR refinement levels') ; call fig%set_size(ratio=-1.0_R8P)
   call plate_amr_levels(fig, mesh, mirror_y=.true.)

   if (ios == 0_I4P) call fig%save('foresight_plate_panels.svg', iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call fig%save('foresight_plate_panels.png', iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call png_read('foresight_plate_panels.png', rgba, ios, msg)

   check_panels_amr_levels = .false.
   if (ios == 0_I4P .and. allocated(rgba)) then
      check_panels_amr_levels = size(rgba, 2) == 640_I4P .and. size(rgba, 3) == 440_I4P .and. &
                                svg_is_valid('foresight_plate_panels.svg')
   endif
   call delete_file('foresight_plate_panels.svg')
   call delete_file('foresight_plate_panels.png')
   endfunction check_panels_amr_levels

   logical function check_stl_plane_cut_body()
   !< 3D triangulated box surface rendered via `plate_body_overlay` meridian plane_cut -> PNG.
   type(figure_object)           :: fig
   type(surface_object)          :: box
   real(R8P)                     :: tris(3, 3, 12)
   integer(I4P), allocatable     :: rgba(:,:,:)
   integer(I4P)                  :: ios, dark_px, i, j
   character(len=:), allocatable :: msg

   ! Unit cube [0,1]x[0,1]x[-0.5,0.5] (12 triangles)
   tris(:, :, 1)  = reshape([0.0_R8P,0.0_R8P,-0.5_R8P, 1.0_R8P,0.0_R8P,-0.5_R8P, 1.0_R8P,1.0_R8P,-0.5_R8P], [3,3])
   tris(:, :, 2)  = reshape([0.0_R8P,0.0_R8P,-0.5_R8P, 1.0_R8P,1.0_R8P,-0.5_R8P, 0.0_R8P,1.0_R8P,-0.5_R8P], [3,3])
   tris(:, :, 3)  = reshape([0.0_R8P,0.0_R8P, 0.5_R8P, 1.0_R8P,1.0_R8P, 0.5_R8P, 1.0_R8P,0.0_R8P, 0.5_R8P], [3,3])
   tris(:, :, 4)  = reshape([0.0_R8P,0.0_R8P, 0.5_R8P, 0.0_R8P,1.0_R8P, 0.5_R8P, 1.0_R8P,1.0_R8P, 0.5_R8P], [3,3])
   tris(:, :, 5)  = reshape([0.0_R8P,0.0_R8P,-0.5_R8P, 0.0_R8P,0.0_R8P, 0.5_R8P, 1.0_R8P,0.0_R8P, 0.5_R8P], [3,3])
   tris(:, :, 6)  = reshape([0.0_R8P,0.0_R8P,-0.5_R8P, 1.0_R8P,0.0_R8P, 0.5_R8P, 1.0_R8P,0.0_R8P,-0.5_R8P], [3,3])
   tris(:, :, 7)  = reshape([0.0_R8P,1.0_R8P,-0.5_R8P, 1.0_R8P,1.0_R8P, 0.5_R8P, 0.0_R8P,1.0_R8P, 0.5_R8P], [3,3])
   tris(:, :, 8)  = reshape([0.0_R8P,1.0_R8P,-0.5_R8P, 1.0_R8P,1.0_R8P,-0.5_R8P, 1.0_R8P,1.0_R8P, 0.5_R8P], [3,3])
   tris(:, :, 9)  = reshape([0.0_R8P,0.0_R8P,-0.5_R8P, 0.0_R8P,1.0_R8P, 0.5_R8P, 0.0_R8P,0.0_R8P, 0.5_R8P], [3,3])
   tris(:, :, 10) = reshape([0.0_R8P,0.0_R8P,-0.5_R8P, 0.0_R8P,1.0_R8P,-0.5_R8P, 0.0_R8P,1.0_R8P, 0.5_R8P], [3,3])
   tris(:, :, 11) = reshape([1.0_R8P,0.0_R8P,-0.5_R8P, 1.0_R8P,0.0_R8P, 0.5_R8P, 1.0_R8P,1.0_R8P, 0.5_R8P], [3,3])
   tris(:, :, 12) = reshape([1.0_R8P,0.0_R8P,-0.5_R8P, 1.0_R8P,1.0_R8P, 0.5_R8P, 1.0_R8P,1.0_R8P,-0.5_R8P], [3,3])
   call box%set_triangles(tris, ios, msg)

   call plate_begin(fig, 240_I4P, 240_I4P, background='#ffffff', multiplot=.false.)
   call plate_body_overlay(fig, box, normal=3_I4P, position=0.0_R8P, color='#202020', mirror_y=.true.)
   call fig%set_xrange(-0.5_R8P, 1.5_R8P)
   call fig%set_yrange(-1.5_R8P, 1.5_R8P)
   call fig%save('foresight_plate_stl.png', iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call png_read('foresight_plate_stl.png', rgba, ios, msg)

   check_stl_plane_cut_body = .false.
   if (ios == 0_I4P .and. allocated(rgba)) then
      dark_px = 0_I4P
      do j = 1_I4P, size(rgba, 3, kind=I4P)
         do i = 1_I4P, size(rgba, 2, kind=I4P)
            if (rgba(1, i, j) < 60_I4P) dark_px = dark_px + 1_I4P
         enddo
      enddo
      check_stl_plane_cut_body = dark_px > 5000_I4P
   endif
   call delete_file('foresight_plate_stl.png')
   endfunction check_stl_plane_cut_body

   logical function svg_is_valid(path)
   character(len=*), intent(in) :: path
   integer(I4P)                 :: u, st, sz
   character(len=256)           :: line
   logical                      :: has_open, has_close

   has_open = .false. ; has_close = .false. ; sz = 0_I4P
   open(newunit=u, file=path, status='old', action='read', iostat=st)
   if (st /= 0_I4P) then
      svg_is_valid = .false. ; return
   endif
   do
      read(u, '(A)', iostat=st) line
      if (st /= 0_I4P) exit
      sz = sz + len_trim(line)
      if (index(line, '<svg') > 0) has_open = .true.
      if (index(line, '</svg>') > 0) has_close = .true.
   enddo
   close(u)
   svg_is_valid = has_open .and. has_close .and. sz > 200_I4P
   endfunction svg_is_valid

   subroutine delete_file(path)
   character(len=*), intent(in) :: path
   integer(I4P)                 :: u, st
   open(newunit=u, file=path, status='old', iostat=st)
   if (st == 0_I4P) close(u, status='delete', iostat=st)
   endsubroutine delete_file
endprogram foresight_cfd_plates_test
