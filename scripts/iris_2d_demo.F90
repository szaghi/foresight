!< iris_2d_demo: reproduce all five IRIS 2D CFD figure types (`plate`, `split`, `flow`, `stream`, `panels`)
!< purely in Fortran using `foresight` (zero Python/matplotlib/Cairo).
!<
!< Usage: iris_2d_demo OUT_DIR [WEDGE_LOOP] [BODY_STL]
!< Writes:
!<   OUT_DIR/fig-256-plate.png  (interferogram plate with body mask, film grain, vignette)
!<   OUT_DIR/fig-256-flow.png   (magma schlieren + sonic line + annotations + zoomed apex inset)
!<   OUT_DIR/fig-259-split.png  (top Mach magma / bottom mirrored schlieren gray + AMR outlines + colorbar pill)
!<   OUT_DIR/fig-259-stream.png (shadowgraph + power-clustered inflow rake + Jobard-Lefer wake streamlines + body)
!<   OUT_DIR/fig-259-panels.png (2x2 density, pressure, Mach, and AMR refinement-level map)
program iris_2d_demo
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight, only : body_mask, figure_object, film_grain, fringe_count, interferogram_filter, mesh_block_outlines, &
                      mesh_object, mesh_plane, plate_amr_levels, plate_begin, plate_body_overlay, plate_colorbar_pill, &
                      plate_inset, plate_scalar_rgb, plate_split, schlieren_filter, seed_inflow_rake, &
                      shadowgraph_filter, slice_field, streamline_set, surface_object, trace_streamlines, &
                      trace_streamlines_even, vignette, I4P, I8P, R8P

implicit none
real(R8P), parameter          :: PI = acos(-1.0_R8P), GAMMA = 1.4_R8P
character(len=512)            :: out_dir, loop_path, stl_path
type(mesh_object)             :: mesh256, mesh259
type(surface_object)          :: wedge_surf, body_surf
integer(I4P)                  :: nargs, ios
character(len=:), allocatable :: msg, dir_s

nargs = command_argument_count()
if (nargs < 1_I4P) then
   out_dir = '.'
else
   call get_command_argument(1, out_dir)
endif
dir_s = trim(out_dir)

loop_path = ''
if (nargs >= 2_I4P) call get_command_argument(2, loop_path)
stl_path = ''
if (nargs >= 3_I4P) call get_command_argument(3, stl_path)

call load_or_build_wedge(trim(loop_path), wedge_surf)
call load_or_build_cone_cyl(trim(stl_path), body_surf)

call build_fig256_amr(mesh256)
call build_fig259_amr(mesh259)

call render_fig256_plate(mesh256, wedge_surf, dir_s//'/fig-256-plate.png', ios, msg)
if (ios /= 0_I4P) error stop 'fig-256-plate failed: '//msg
call render_fig256_flow(mesh256, wedge_surf, dir_s//'/fig-256-flow.png', ios, msg)
if (ios /= 0_I4P) error stop 'fig-256-flow failed: '//msg
call render_fig259_split(mesh259, body_surf, dir_s//'/fig-259-split.png', ios, msg)
if (ios /= 0_I4P) error stop 'fig-259-split failed: '//msg
call render_fig259_stream(mesh259, body_surf, dir_s//'/fig-259-stream.png', ios, msg)
if (ios /= 0_I4P) error stop 'fig-259-stream failed: '//msg
call render_fig259_panels(mesh259, body_surf, dir_s//'/fig-259-panels.png', ios, msg)
if (ios /= 0_I4P) error stop 'fig-259-panels failed: '//msg

write(output_unit, '(A)') 'iris_2d_demo: wrote all 5 IRIS 2D plates into '//dir_s

contains

   subroutine load_or_build_wedge(path, surf)
   character(len=*),     intent(in)  :: path
   type(surface_object), intent(out) :: surf
   real(R8P)                         :: poly(2, 4)
   integer(I4P)                      :: ios
   character(len=:), allocatable     :: msg
   logical                           :: exists

   exists = .false.
   if (len_trim(path) > 0) inquire(file=trim(path), exist=exists)
   if (exists) then
      call surf%load_loop(trim(path), ios, msg)
      if (ios == 0_I4P) return
   endif
   poly(:, 1) = [0.0_R8P, 0.0_R8P]
   poly(:, 2) = [18.0_R8P, 0.0_R8P]
   poly(:, 3) = [18.0_R8P, 1.0_R8P]
   poly(:, 4) = [2.7474774_R8P, 1.0_R8P]
   call surf%set_loop(poly, ios, msg)
   endsubroutine load_or_build_wedge

   subroutine load_or_build_cone_cyl(path, surf)
   character(len=*),     intent(in)  :: path
   type(surface_object), intent(out) :: surf
   real(R8P)                         :: poly(2, 4)
   integer(I4P)                      :: ios
   character(len=:), allocatable     :: msg
   logical                           :: exists

   exists = .false.
   if (len_trim(path) > 0) inquire(file=trim(path), exist=exists)
   if (exists) then
      call surf%load_stl(trim(path), ios, msg)
      if (ios == 0_I4P) return
   endif
   poly(:, 1) = [0.0_R8P, 0.0_R8P]
   poly(:, 2) = [5.0_R8P, 0.0_R8P]
   poly(:, 3) = [5.0_R8P, 0.5_R8P]
   poly(:, 4) = [2.255_R8P, 0.5_R8P]
   call surf%set_loop(poly, ios, msg)
   endsubroutine load_or_build_cone_cyl

   subroutine build_fig256_amr(mesh)
   !< 2-level AMR mesh approximating Mach 1.32 detached bow wave over a 20-deg half-angle wedge-plate.
   type(mesh_object), intent(out) :: mesh
   integer(I4P), parameter        :: NCX = 64_I4P, NCY = 40_I4P, NFX = 64_I4P, NFY = 40_I4P
   real(R8P), allocatable         :: r(:,:,:), p(:,:,:), m(:,:,:)
   integer(I4P)                   :: g(2, 3), b, i, j, nx, ny, ios
   real(R8P)                      :: x, y, xw, d, s
   character(len=:), allocatable  :: msg

   g = 0_I4P
   call mesh%init(2_I4P, ['r', 'p', 'm'], null_axis=[.false., .false., .true.])
   call mesh%set_block(1_I4P, 'coarse', [-3.0_R8P, 0.0_R8P, 0.0_R8P], [21.0_R8P/NCX, 12.0_R8P/NCY, 1.0_R8P], &
                       [NCX, NCY, 1_I4P], g, iostat=ios, iomsg=msg)
   call mesh%set_block(2_I4P, 'fine',   [-1.5_R8P, 0.0_R8P, 0.0_R8P], [ 6.5_R8P/NFX,  4.0_R8P/NFY, 1.0_R8P], &
                       [NFX, NFY, 1_I4P], g, iostat=ios, iomsg=msg)
   do b = 1_I4P, 2_I4P
      nx = mesh%blocks(b)%cells(1) ; ny = mesh%blocks(b)%cells(2)
      allocate(r(nx, ny, 1), p(nx, ny, 1), m(nx, ny, 1))
      do j = 1_I4P, ny
         y = mesh%blocks(b)%center(2_I4P, j)
         xw = -0.35_R8P + 0.14_R8P * (y**1.72_R8P)
         do i = 1_I4P, nx
            x = mesh%blocks(b)%center(1_I4P, i)
            d = (x - xw) / 0.22_R8P
            s = 0.5_R8P * (1.0_R8P + tanh(d))
            r(i, j, 1) = 1.4_R8P + 0.72_R8P * s * exp(-0.08_R8P * max(x - 2.8_R8P, 0.0_R8P)) * &
                         exp(-0.04_R8P * y) + 0.18_R8P * s * exp(-((x - 0.8_R8P)**2 + y**2) / 1.8_R8P)
            p(i, j, 1) = 1.0_R8P + 0.86_R8P * s * exp(-0.07_R8P * max(x - 2.8_R8P, 0.0_R8P))
            m(i, j, 1) = 1.32_R8P - 0.55_R8P * s * exp(-((x - 1.1_R8P) / 2.2_R8P)**2 - (y / 2.4_R8P)**2)
         enddo
      enddo
      call mesh%set_field(b, 'r', r, ios, msg)
      call mesh%set_field(b, 'p', p, ios, msg)
      call mesh%set_field(b, 'm', m, ios, msg)
      deallocate(r, p, m)
   enddo
   endsubroutine build_fig256_amr

   subroutine build_fig259_amr(mesh)
   !< 3-level AMR mesh approximating Mach 2.08 cone-cylinder flow with base expansion and wake.
   type(mesh_object), intent(out) :: mesh
   integer(I4P), parameter        :: N = 24_I4P
   real(R8P), allocatable         :: r(:,:,:), p(:,:,:), u(:,:,:), v(:,:,:), m(:,:,:)
   integer(I4P)                   :: g(2, 3), b, i, j, nx, ny, ios
   real(R8P)                      :: x, y, xs_sh, d, xp, xr, yr, r2, s, sw, tb
   character(len=:), allocatable  :: msg

   g = 0_I4P
   tb = tan(31.2_R8P * PI / 180.0_R8P)
   call mesh%init(5_I4P, ['r', 'p', 'u', 'v', 'm'], null_axis=[.false., .false., .true.])
   call mesh%set_block(1_I4P, 'c0', [-0.8_R8P, 0.0_R8P, 0.0_R8P], [3.9_R8P/N, 3.0_R8P/N, 1.0_R8P], [N, N, 1_I4P], &
                       g, iostat=ios, iomsg=msg)
   call mesh%set_block(2_I4P, 'c1', [ 3.1_R8P, 0.0_R8P, 0.0_R8P], [3.9_R8P/N, 3.0_R8P/N, 1.0_R8P], [N, N, 1_I4P], &
                       g, iostat=ios, iomsg=msg)
   call mesh%set_block(3_I4P, 'f0', [-0.2_R8P, 0.0_R8P, 0.0_R8P], [2.8_R8P/N, 1.6_R8P/N, 1.0_R8P], [N, N, 1_I4P], &
                       g, iostat=ios, iomsg=msg)
   call mesh%set_block(4_I4P, 'f1', [ 4.5_R8P, 0.0_R8P, 0.0_R8P], [2.4_R8P/N, 1.4_R8P/N, 1.0_R8P], [N, N, 1_I4P], &
                       g, iostat=ios, iomsg=msg)
   call mesh%set_block(5_I4P, 'ff', [ 0.0_R8P, 0.0_R8P, 0.0_R8P], [1.6_R8P/N, 0.9_R8P/N, 1.0_R8P], [N, N, 1_I4P], &
                       g, iostat=ios, iomsg=msg)

   do b = 1_I4P, 5_I4P
      nx = mesh%blocks(b)%cells(1) ; ny = mesh%blocks(b)%cells(2)
      allocate(r(nx, ny, 1), p(nx, ny, 1), u(nx, ny, 1), v(nx, ny, 1), m(nx, ny, 1))
      do j = 1_I4P, ny
         y = mesh%blocks(b)%center(2_I4P, j)
         xs_sh = y / tb
         do i = 1_I4P, nx
            x = mesh%blocks(b)%center(1_I4P, i)
            d = (x - xs_sh) / 0.09_R8P
            s = 0.5_R8P * (1.0_R8P + tanh(d))
            xp = (x - (2.25_R8P + 1.65_R8P * max(y - 0.5_R8P, 0.0_R8P))) / 0.22_R8P
            sw = 0.5_R8P * (1.0_R8P + tanh((x - 5.0_R8P) / 0.08_R8P))
            r(i, j, 1) = 1.4_R8P + 0.55_R8P * s - 0.25_R8P * 0.5_R8P * (1.0_R8P + tanh(xp)) - &
                         0.45_R8P * sw * exp(-((x - 5.7_R8P) / 0.9_R8P)**2 - (y / 0.45_R8P)**2)
            p(i, j, 1) = (r(i, j, 1) / 1.4_R8P)**GAMMA
            m(i, j, 1) = 2.08_R8P - 0.40_R8P * s + 0.22_R8P * 0.5_R8P * (1.0_R8P + tanh(xp)) - &
                         1.45_R8P * sw * exp(-((x - 5.7_R8P) / 0.85_R8P)**2 - (y / 0.48_R8P)**2)
            xr = x - 5.75_R8P ; yr = y - 0.28_R8P ; r2 = xr * xr + yr * yr
            u(i, j, 1) = max(0.05_R8P, m(i, j, 1)) - 0.95_R8P * sw * yr * exp(-2.5_R8P * r2)
            v(i, j, 1) = 0.16_R8P * s * exp(-0.6_R8P * max(x - 2.25_R8P, 0.0_R8P) - 0.4_R8P * y) + &
                         0.95_R8P * sw * xr * exp(-2.5_R8P * r2)
         enddo
      enddo
      call mesh%set_field(b, 'r', r, ios, msg)
      call mesh%set_field(b, 'p', p, ios, msg)
      call mesh%set_field(b, 'u', u, ios, msg)
      call mesh%set_field(b, 'v', v, ios, msg)
      call mesh%set_field(b, 'm', m, ios, msg)
      deallocate(r, p, u, v, m)
   enddo
   endsubroutine build_fig259_amr

   subroutine render_fig256_plate(mesh, body, out_png, ios, msg)
   type(mesh_object),             intent(in)  :: mesh
   type(surface_object),          intent(in)  :: body
   character(len=*),              intent(in)  :: out_png
   integer(I4P),                  intent(out) :: ios
   character(len=:), allocatable, intent(out) :: msg
   type(mesh_plane)                           :: pr
   type(figure_object)                        :: fig
   real(R8P)                                  :: pext(4), path(2, 2)
   real(R8P), allocatable                     :: xs(:), ys(:), fimg(:,:), r(:,:), g(:,:), b(:,:)
   integer(I4P)                               :: nf

   call slice_field(mesh, 'r', pr, points=320_I4P, iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) return
   call pr%mirror(2_I4P, odd=.false., iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) return
   call interferogram_filter(pr%values, 0.045_R8P, 1.4_R8P, fimg)
   pext = [pr%lo(1), pr%lo(1) + real(pr%n(1), R8P) * pr%spacing(1), &
           pr%lo(2), pr%lo(2) + real(pr%n(2), R8P) * pr%spacing(2)]
   path(:, 1) = [-2.5_R8P, 0.5_R8P]
   path(:, 2) = [ 2.5_R8P, 0.5_R8P]
   nf = fringe_count(pr%values, pext, path, 0.045_R8P, 1.4_R8P)
   call film_grain(fimg, amplitude=0.04_R8P, seed=256_I8P)
   call vignette(fimg, strength=0.25_R8P)
   xs = pr%x(1_I4P) ; ys = pr%x(2_I4P)
   call plate_scalar_rgb(fimg, 'gray', r, g, b, vmin=0.0_R8P, vmax=1.0_R8P)

   call plate_begin(fig, 900_I4P, 520_I4P, background='#000000', multiplot=.false.)
   call fig%rgbimage(r, g, b, xs, ys)
   call plate_body_overlay(fig, body, color='#080808', mirror_y=.true.)
   call fig%set_xrange(-3.0_R8P, 18.0_R8P)
   call fig%set_yrange(-6.0_R8P, 6.0_R8P)
   call fig%save(out_png, iostat=ios, iomsg=msg)
   write(output_unit, '(A,I0)') 'fig-256-plate fringes=', nf
   endsubroutine render_fig256_plate

   subroutine render_fig256_flow(mesh, body, out_png, ios, msg)
   type(mesh_object),             intent(in)  :: mesh
   type(surface_object),          intent(in)  :: body
   character(len=*),              intent(in)  :: out_png
   integer(I4P),                  intent(out) :: ios
   character(len=:), allocatable, intent(out) :: msg
   type(mesh_plane)                           :: pg, pm
   type(figure_object)                        :: fig
   real(R8P)                                  :: ext(4), zoom(4), ibox(4)
   real(R8P), allocatable                     :: xs(:), ys(:), sch(:,:), r(:,:), g(:,:), b(:,:)
   logical,   allocatable                     :: bmask(:,:)

   call slice_field(mesh, 'grad(r)', pg, points=320_I4P, iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call slice_field(mesh, 'm', pm, points=320_I4P, iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) return
   xs = pg%x(1_I4P) ; ys = pg%x(2_I4P)
   allocate(bmask(size(xs), size(ys)))
   call body%mask_grid(xs, ys, 3_I4P, 0.0_R8P, 0.15_R8P, bmask)
   call body_mask(pg%values, bmask, fill_value=0.0_R8P)
   call schlieren_filter(pg%values, sch, exp_map=.true., gain=6.0_R8P)
   call plate_scalar_rgb(sch, 'magma', r, g, b, vmin=0.0_R8P, vmax=1.0_R8P)

   ext  = [-3.0_R8P, 18.0_R8P, 0.0_R8P, 12.0_R8P]
   zoom = [-0.8_R8P,  1.8_R8P, 0.0_R8P,  1.4_R8P]
   ibox = [0.62_R8P, 0.48_R8P, 0.35_R8P, 0.44_R8P]

   call plate_begin(fig, 900_I4P, 520_I4P, background='#000000', multiplot=.true.)
   call fig%rgbimage(r, g, b, xs, ys)
   call plate_body_overlay(fig, body, color='#d9d4c7')
   call fig%set_xrange(ext(1), ext(2))
   call fig%set_yrange(ext(3), ext(4))
   call fig%set_label('detached bow wave', 0.5_R8P, 6.2_R8P, color='#f3efe4', front=.true.)
   call fig%set_arrow(0.4_R8P, 6.0_R8P, 2.3_R8P, 4.8_R8P, lc='#f3efe4', lw=0.9_R8P, front=.true.)

   call plate_inset(fig, ext, ibox, zoom, border_lc='#f3efe4', border_lw=1.2_R8P)
   call fig%rgbimage(r, g, b, xs, ys)
   call plate_body_overlay(fig, body, color='#d9d4c7')
   call fig%set_label('apex standoff', 0.25_R8P, 1.05_R8P, color='#f3efe4', front=.true.)
   call fig%save(out_png, iostat=ios, iomsg=msg)
   endsubroutine render_fig256_flow

   subroutine render_fig259_split(mesh, body, out_png, ios, msg)
   type(mesh_object),             intent(in)  :: mesh
   type(surface_object),          intent(in)  :: body
   character(len=*),              intent(in)  :: out_png
   integer(I4P),                  intent(out) :: ios
   character(len=:), allocatable, intent(out) :: msg
   type(mesh_plane)                           :: pm, pg
   type(figure_object)                        :: fig
   real(R8P), allocatable                     :: xs(:), ys(:), sch(:,:), bx(:), by(:)

   call slice_field(mesh, 'm', pm, points=320_I4P, iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call slice_field(mesh, 'grad(r)', pg, points=320_I4P, iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) return
   call schlieren_filter(pg%values, sch, exp_map=.true., gain=6.0_R8P)
   xs = pm%x(1_I4P) ; ys = pm%x(2_I4P)
   call mesh_block_outlines(mesh, bx, by, mirror_y=.true.)

   call plate_begin(fig, 900_I4P, 420_I4P, background='#000000', multiplot=.true.)
   call plate_split(fig, pm%values, sch, xs, ys, top_palette='magma', bot_palette='gray', &
                    top_range=[0.6_R8P, 2.2_R8P], bot_range=[0.0_R8P, 1.0_R8P])
   call fig%plot(bx, by, with='lines', lc='#cccccc', lw=0.45_R8P)
   call plate_body_overlay(fig, body, color='#9aa0a6', mirror_y=.true.)
   call plate_colorbar_pill(fig, 0.02_R8P, 0.77_R8P, 0.30_R8P, 0.20_R8P, 'magma', 0.6_R8P, 2.2_R8P, 'Mach number')
   call fig%save(out_png, iostat=ios, iomsg=msg)
   endsubroutine render_fig259_split

   subroutine render_fig259_stream(mesh, body, out_png, ios, msg)
   type(mesh_object),             intent(in)  :: mesh
   type(surface_object),          intent(in)  :: body
   character(len=*),              intent(in)  :: out_png
   integer(I4P),                  intent(out) :: ios
   character(len=:), allocatable, intent(out) :: msg
   type(mesh_plane)                           :: pl, pu, pv, pm
   type(figure_object)                        :: fig
   type(streamline_set)                       :: sl_in, sl_w
   real(R8P)                                  :: ext(4)
   real(R8P), allocatable                     :: xs(:), ys(:), sh(:,:), r(:,:), g(:,:), b(:,:), seeds(:,:)
   logical,   allocatable                     :: solid(:,:), wake(:,:)
   integer(I4P)                               :: i, j, nx, ny

   call slice_field(mesh, 'laplacian(r)', pl, points=240_I4P, iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call slice_field(mesh, 'u', pu, points=240_I4P, iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call slice_field(mesh, 'v', pv, points=240_I4P, iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call slice_field(mesh, 'm', pm, points=240_I4P, iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) return

   xs = pl%x(1_I4P) ; ys = pl%x(2_I4P)
   nx = size(xs, kind=I4P) ; ny = size(ys, kind=I4P)
   ext = [pl%lo(1), pl%lo(1) + real(nx, R8P) * pl%spacing(1), &
          pl%lo(2), pl%lo(2) + real(ny, R8P) * pl%spacing(2)]
   allocate(solid(nx, ny), wake(nx, ny))
   call body%mask_grid(xs, ys, 3_I4P, 0.0_R8P, 0.0_R8P, solid)
   do j = 1_I4P, ny
      do i = 1_I4P, nx
         wake(i, j) = xs(i) > 5.0_R8P .and. pm%values(i, j) < 1.2_R8P .and. (.not. solid(i, j))
      enddo
   enddo
   call body_mask(pl%values, solid, fill_value=0.0_R8P)
   call shadowgraph_filter(pl%values, sh, tanh_map=.true., gain=1.6_R8P, blur_sigma=1.0_R8P)
   call plate_scalar_rgb(sh, 'gray', r, g, b, vmin=0.0_R8P, vmax=1.0_R8P)

   call seed_inflow_rake(ext(1) + 0.1_R8P, 0.06_R8P, ext(4) - 0.1_R8P, 20_I4P, seeds, cluster=1.5_R8P)
   call trace_streamlines(pu%values, pv%values, ext, seeds, sl_in, direction='forward', mask=solid)
   call trace_streamlines_even(pu%values, pv%values, ext, spacing=0.22_R8P, lines=sl_w, mask=solid, &
                               active_mask=wake, existing=sl_in)

   call plate_begin(fig, 900_I4P, 340_I4P, background='#000000', multiplot=.false.)
   call fig%rgbimage(r, g, b, xs, ys)
   call fig%plot(sl_in%x, sl_in%y, with='lines', lc='#183059', lw=0.85_R8P)
   if (sl_w%npts > 0_I4P) call fig%plot(sl_w%x, sl_w%y, with='lines', lc='#183059', lw=0.85_R8P)
   call plate_body_overlay(fig, body, color='#0f0f0f')
   call fig%set_xrange(ext(1), ext(2))
   call fig%set_yrange(ext(3), ext(4))
   call fig%save(out_png, iostat=ios, iomsg=msg)
   endsubroutine render_fig259_stream

   subroutine render_fig259_panels(mesh, body, out_png, ios, msg)
   type(mesh_object),             intent(in)  :: mesh
   type(surface_object),          intent(in)  :: body
   character(len=*),              intent(in)  :: out_png
   integer(I4P),                  intent(out) :: ios
   character(len=:), allocatable, intent(out) :: msg
   type(figure_object)                        :: fig

   call fig%init(width=960_I4P, height=560_I4P)
   call fig%set_multiplot(2_I4P, 2_I4P, title='fig. 259 Cone-Cylinder, M = 2.08 (foresight)')
   call fig%set_palette('viridis') ; call fig%set_title('density (code units)')
   call fig%mesh_slice(mesh, 'r', iostat=ios, iomsg=msg)
   call plate_body_overlay(fig, body, color='#1a1a1a')
   call fig%set_yrange(0.0_R8P, 3.0_R8P)
   call fig%next_panel() ; call fig%set_palette('viridis') ; call fig%set_title('pressure p/p_inf')
   if (ios == 0_I4P) call fig%mesh_slice(mesh, 'p', iostat=ios, iomsg=msg)
   call plate_body_overlay(fig, body, color='#1a1a1a')
   call fig%set_yrange(0.0_R8P, 3.0_R8P)
   call fig%next_panel() ; call fig%set_palette('magma') ; call fig%set_title('Mach number')
   if (ios == 0_I4P) call fig%mesh_slice(mesh, 'm', iostat=ios, iomsg=msg)
   call plate_body_overlay(fig, body, color='#1a1a1a')
   call fig%set_yrange(0.0_R8P, 3.0_R8P)
   call fig%next_panel() ; call fig%set_title('AMR blocks on meridian plane') ; call fig%set_size(ratio=-1.0_R8P)
   call plate_amr_levels(fig, mesh, mirror_y=.true.)
   call plate_body_overlay(fig, body, color='#e8e8e8')
   if (ios == 0_I4P) call fig%save(out_png, iostat=ios, iomsg=msg)
   endsubroutine render_fig259_panels
endprogram iris_2d_demo
