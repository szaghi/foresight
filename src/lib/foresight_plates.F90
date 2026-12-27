!< foresight_plates, IRIS-grade 2D CFD publication plate composition on top of figure_object.
module foresight_plates
!< foresight_plates, IRIS-grade 2D CFD publication plate composition on top of `figure_object`.
!<
!< Provides composable helpers for publication CFD plates in both SVG and standalone PNG:
!< - `plate_begin`: full-bleed 0-margin plate initialization with configurable background and manual multiplot
!< - `plate_scalar_rgb`: map a 2D scalar field through any named foresight palette to 8-bit RGB channels
!< - `plate_split`: upper/lower split-field view with independent palettes (e.g. Mach magma + mirrored gray schlieren)
!< - `mesh_block_outlines`: NaN-separated AMR block rectangle outlines on a slice plane (optional mirror)
!< - `plate_amr_levels`: per-level color-coded AMR block map with optional legend
!< - `plate_colorbar_pill`: translucent rounded-style colorbar pill embedded inside the field
!< - `plate_inset`: zoomed inset panel with data-space highlight box and callout connector lines
!< - `plate_body_overlay`: filled 2D `.loop` or 3D STL meridian-cut body silhouette overlay
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_quiet_nan, ieee_value
use foresight_figure, only : figure_object
use foresight_format, only : fixed
use foresight_mesh, only : mesh_object
use foresight_palette, only : palette_object, palette_words
use foresight_surface, only : surface_object
use penf, only : I4P, R8P

implicit none
private
public :: mesh_block_outlines
public :: plate_amr_levels
public :: plate_begin
public :: plate_body_overlay
public :: plate_colorbar_pill
public :: plate_inset
public :: plate_scalar_rgb
public :: plate_split

contains

   subroutine plate_begin(fig, width, height, background, multiplot)
   !< Initialize `fig` as a full-bleed (0-margin, axes-off) publication CFD plate.
   type(figure_object), intent(inout)        :: fig        !< Figure to initialize.
   integer(I4P),        intent(in)           :: width      !< Canvas width [px].
   integer(I4P),        intent(in)           :: height     !< Canvas height [px].
   character(len=*),    intent(in), optional :: background !< Page background color (default `#000000`).
   logical,             intent(in), optional :: multiplot  !< Enable manual multiplot for pills/insets (default `.true.`).
   character(len=:), allocatable             :: bg
   logical                                   :: use_mp

   bg = '#000000'
   if (present(background)) then
      if (len_trim(background) > 0) bg = trim(background)
   endif
   use_mp = .true.
   if (present(multiplot)) use_mp = multiplot

   call fig%init(width=width, height=height)
   fig%theme%background = bg
   if (bg == '#ffffff' .or. bg == 'white') then
      fig%theme%frame = '#111111'
   else
      fig%theme%frame = '#f3efe4'
   endif
   fig%theme_chosen = .true.
   if (use_mp) call fig%set_multiplot()
   call configure_full_bleed(fig)
   endsubroutine plate_begin

   subroutine configure_full_bleed(fig)
   !< Configure the current panel of `fig` as a 0-margin borderless full-bleed canvas.
   type(figure_object), intent(inout) :: fig !< Figure.

   call fig%set_margin('l', 0.0_R8P, screen=.true.)
   call fig%set_margin('r', 1.0_R8P, screen=.true.)
   call fig%set_margin('b', 0.0_R8P, screen=.true.)
   call fig%set_margin('t', 1.0_R8P, screen=.true.)
   call fig%set_border(0_I4P)
   call fig%unset_xtics()
   call fig%unset_ytics()
   call fig%set_key(.false.)
   call fig%set_colorbox(.false.)
   endsubroutine configure_full_bleed

   subroutine plate_scalar_rgb(values, palette_name, r, g, b, vmin, vmax)
   !< Map a 2D scalar array `values(nx, ny)` through a foresight palette into 8-bit `r, g, b` (`0..255`, NaN preserved).
   real(R8P),              intent(in)           :: values(:,:)  !< Scalar field `(nx, ny)`.
   character(len=*),       intent(in)           :: palette_name !< Palette specification (e.g. `'magma'`, `'gray'`).
   real(R8P), allocatable, intent(out)          :: r(:,:), g(:,:), b(:,:) !< Output RGB channels `0..255`.
   real(R8P),              intent(in), optional :: vmin         !< Lower range bound (default data min).
   real(R8P),              intent(in), optional :: vmax         !< Upper range bound (default data max).
   type(palette_object)                         :: pal
   character(len=:), allocatable                :: err_msg
   real(R8P)                                    :: lo, hi, span, t, nan_v
   integer(I4P)                                 :: nx, ny, i, j, rgb(3)

   nx = size(values, 1, kind=I4P)
   ny = size(values, 2, kind=I4P)
   allocate(r(nx, ny), g(nx, ny), b(nx, ny))
   nan_v = ieee_value(1.0_R8P, ieee_quiet_nan)

   call palette_words(trim(palette_name), pal, err_msg)

   lo = huge(1.0_R8P)
   hi = -huge(1.0_R8P)
   if (present(vmin)) then
      lo = vmin
   else
      do j = 1_I4P, ny
         do i = 1_I4P, nx
            if (ieee_is_finite(values(i, j))) then
               if (values(i, j) < lo) lo = values(i, j)
            endif
         enddo
      enddo
   endif
   if (present(vmax)) then
      hi = vmax
   else
      do j = 1_I4P, ny
         do i = 1_I4P, nx
            if (ieee_is_finite(values(i, j))) then
               if (values(i, j) > hi) hi = values(i, j)
            endif
         enddo
      enddo
   endif
   if (lo > hi) then
      lo = 0.0_R8P ; hi = 1.0_R8P
   endif
   span = hi - lo
   if (span <= 0.0_R8P) span = 1.0_R8P

   do j = 1_I4P, ny
      do i = 1_I4P, nx
         if (ieee_is_finite(values(i, j))) then
            t = min(1.0_R8P, max(0.0_R8P, (values(i, j) - lo) / span))
            rgb = pal%rgb(t)
            r(i, j) = real(rgb(1), R8P)
            g(i, j) = real(rgb(2), R8P)
            b(i, j) = real(rgb(3), R8P)
         else
            r(i, j) = nan_v
            g(i, j) = nan_v
            b(i, j) = nan_v
         endif
      enddo
   enddo
   endsubroutine plate_scalar_rgb

   subroutine plate_split(fig, top_field, bot_field, x, y_pos, top_palette, bot_palette, top_range, bot_range, &
                          divider_lc, divider_lw, mirror_bot)
   !< Draw an IRIS-style split CFD view: `top_field` on `y > 0` and `bot_field` (mirrored) on `y < 0`,
   !< each colored with its own independent palette, separated by a symmetry-axis divider line.
   type(figure_object), intent(inout)        :: fig            !< Figure (current panel active).
   real(R8P),           intent(in)           :: top_field(:,:) !< Upper-half scalar field `(nx, ny)`.
   real(R8P),           intent(in)           :: bot_field(:,:) !< Lower-half scalar field `(nx, ny)`.
   real(R8P),           intent(in)           :: x(:)           !< Column center x coordinates `(nx)`.
   real(R8P),           intent(in)           :: y_pos(:)       !< Positive-half row center y coordinates `(ny)`.
   character(len=*),    intent(in), optional :: top_palette    !< Upper palette (default `'magma'`).
   character(len=*),    intent(in), optional :: bot_palette    !< Lower palette (default `'gray'`).
   real(R8P),           intent(in), optional :: top_range(2)   !< Upper `[vmin, vmax]`.
   real(R8P),           intent(in), optional :: bot_range(2)   !< Lower `[vmin, vmax]`.
   character(len=*),    intent(in), optional :: divider_lc     !< Axis divider color (default `'#9aa0a6'`).
   real(R8P),           intent(in), optional :: divider_lw     !< Axis divider line width (default `0.7`).
   logical,             intent(in), optional :: mirror_bot     !< Flip `bot_field` vertically about `y=0` (default `.true.`).
   real(R8P), allocatable                    :: rt(:,:), gt(:,:), bt(:,:), rb(:,:), gb(:,:), bb(:,:)
   real(R8P), allocatable                    :: rf(:,:), gf(:,:), bf(:,:), yfull(:)
   character(len=:), allocatable             :: pt, pb, dlc
   real(R8P)                                 :: dlw, dx, dy, xmin, xmax, ymax
   logical                                   :: flip
   integer(I4P)                              :: nx, ny, j

   nx = size(top_field, 1, kind=I4P)
   ny = size(top_field, 2, kind=I4P)
   if (nx < 1_I4P .or. ny < 1_I4P) return

   pt = 'magma' ; if (present(top_palette)) pt = trim(top_palette)
   pb = 'gray'  ; if (present(bot_palette)) pb = trim(bot_palette)
   dlc = '#9aa0a6' ; if (present(divider_lc)) dlc = trim(divider_lc)
   dlw = 0.7_R8P   ; if (present(divider_lw)) dlw = divider_lw
   flip = .true.   ; if (present(mirror_bot)) flip = mirror_bot

   if (present(top_range)) then
      call plate_scalar_rgb(top_field, pt, rt, gt, bt, vmin=top_range(1), vmax=top_range(2))
   else
      call plate_scalar_rgb(top_field, pt, rt, gt, bt)
   endif
   if (present(bot_range)) then
      call plate_scalar_rgb(bot_field, pb, rb, gb, bb, vmin=bot_range(1), vmax=bot_range(2))
   else
      call plate_scalar_rgb(bot_field, pb, rb, gb, bb)
   endif

   allocate(rf(nx, 2_I4P * ny), gf(nx, 2_I4P * ny), bf(nx, 2_I4P * ny), yfull(2_I4P * ny))
   do j = 1_I4P, ny
      if (flip) then
         rf(:, j) = rb(:, ny - j + 1_I4P)
         gf(:, j) = gb(:, ny - j + 1_I4P)
         bf(:, j) = bb(:, ny - j + 1_I4P)
      else
         rf(:, j) = rb(:, j)
         gf(:, j) = gb(:, j)
         bf(:, j) = bb(:, j)
      endif
      yfull(j) = -y_pos(ny - j + 1_I4P)
      rf(:, ny + j) = rt(:, j)
      gf(:, ny + j) = gt(:, j)
      bf(:, ny + j) = bt(:, j)
      yfull(ny + j) = y_pos(j)
   enddo

   call fig%rgbimage(rf, gf, bf, x, yfull)

   dx = 0.0_R8P ; if (nx > 1_I4P) dx = 0.5_R8P * abs(x(2) - x(1))
   dy = 0.0_R8P ; if (ny > 1_I4P) dy = 0.5_R8P * abs(y_pos(2) - y_pos(1))
   xmin = min(x(1), x(nx)) - dx
   xmax = max(x(1), x(nx)) + dx
   ymax = maxval(abs(y_pos)) + dy
   if (dlw > 0.0_R8P) call fig%plot([xmin, xmax], [0.0_R8P, 0.0_R8P], with='lines', lc=dlc, lw=dlw)
   call fig%set_xrange(xmin, xmax)
   call fig%set_yrange(-ymax, ymax)
   endsubroutine plate_split

   pure subroutine mesh_block_outlines(mesh, bx, by, normal, position, mirror_y, xmin, xmax, ymin, ymax)
   !< Extract NaN-separated `(bx, by)` rectangle outlines of AMR blocks intersecting a slice plane.
   type(mesh_object),      intent(in)           :: mesh     !< Block-structured AMR mesh.
   real(R8P), allocatable, intent(out)          :: bx(:), by(:) !< NaN-separated polyline vertices.
   integer(I4P),           intent(in), optional :: normal   !< Plane normal axis (1..3); auto for 2D.
   real(R8P),              intent(in), optional :: position !< Plane coordinate along `normal`.
   logical,                intent(in), optional :: mirror_y !< Also emit reflected blocks on `y < 0` (default `.false.`).
   real(R8P),              intent(in), optional :: xmin, xmax, ymin, ymax !< Optional clip window.
   integer(I4P)                                 :: norm, axes(2), b, nb, n_match, idx, mult
   real(R8P)                                    :: pos, x0, x1, y0, y1, lo_n, hi_n, nan_v
   logical                                      :: do_mir, hit

   nb = 0_I4P
   if (allocated(mesh%blocks)) nb = size(mesh%blocks, kind=I4P)
   if (nb == 0_I4P) then
      allocate(bx(0), by(0))
      return
   endif
   norm = 3_I4P
   if (present(normal)) then
      norm = normal
   else
      if (mesh%null_axis(1)) then
         norm = 1_I4P
      elseif (mesh%null_axis(2)) then
         norm = 2_I4P
      else
         norm = 3_I4P
      endif
   endif
   select case (norm)
   case (1_I4P)
      axes = [2_I4P, 3_I4P]
   case (2_I4P)
      axes = [1_I4P, 3_I4P]
   case default
      axes = [1_I4P, 2_I4P]
   endselect
   pos = 0.0_R8P
   if (present(position)) pos = position
   do_mir = .false.
   if (present(mirror_y)) do_mir = mirror_y
   mult = merge(2_I4P, 1_I4P, do_mir)
   nan_v = ieee_value(1.0_R8P, ieee_quiet_nan)

   n_match = 0_I4P
   do b = 1_I4P, nb
      hit = .true.
      if (.not. mesh%null_axis(norm)) then
         lo_n = mesh%blocks(b)%lo(norm)
         hi_n = mesh%blocks(b)%hi(norm)
         hit = pos >= lo_n - 1.0e-12_R8P .and. pos <= hi_n + 1.0e-12_R8P
      endif
      if (hit) then
         x0 = mesh%blocks(b)%lo(axes(1)) ; x1 = mesh%blocks(b)%hi(axes(1))
         y0 = mesh%blocks(b)%lo(axes(2)) ; y1 = mesh%blocks(b)%hi(axes(2))
         if (present(xmin)) then
            if (x1 < xmin) hit = .false.
         endif
         if (present(xmax)) then
            if (x0 > xmax) hit = .false.
         endif
         if (present(ymin)) then
            if (y1 < ymin .and. .not. do_mir) hit = .false.
         endif
         if (present(ymax)) then
            if (y0 > ymax) hit = .false.
         endif
      endif
      if (hit) n_match = n_match + 1_I4P
   enddo

   if (n_match == 0_I4P) then
      allocate(bx(0), by(0))
      return
   endif

   allocate(bx(n_match * mult * 6_I4P - 1_I4P), by(n_match * mult * 6_I4P - 1_I4P))
   idx = 0_I4P
   do b = 1_I4P, nb
      hit = .true.
      if (.not. mesh%null_axis(norm)) then
         lo_n = mesh%blocks(b)%lo(norm)
         hi_n = mesh%blocks(b)%hi(norm)
         hit = pos >= lo_n - 1.0e-12_R8P .and. pos <= hi_n + 1.0e-12_R8P
      endif
      if (.not. hit) cycle
      x0 = mesh%blocks(b)%lo(axes(1)) ; x1 = mesh%blocks(b)%hi(axes(1))
      y0 = mesh%blocks(b)%lo(axes(2)) ; y1 = mesh%blocks(b)%hi(axes(2))
      if (present(xmin)) then
         if (x1 < xmin) cycle
      endif
      if (present(xmax)) then
         if (x0 > xmax) cycle
      endif
      if (present(ymin)) then
         if (y1 < ymin .and. .not. do_mir) cycle
      endif
      if (present(ymax)) then
         if (y0 > ymax) cycle
      endif

      if (idx > 0_I4P) then
         idx = idx + 1_I4P ; bx(idx) = nan_v ; by(idx) = nan_v
      endif
      bx(idx + 1_I4P:idx + 5_I4P) = [x0, x1, x1, x0, x0]
      by(idx + 1_I4P:idx + 5_I4P) = [y0, y0, y1, y1, y0]
      idx = idx + 5_I4P

      if (do_mir) then
         idx = idx + 1_I4P ; bx(idx) = nan_v ; by(idx) = nan_v
         bx(idx + 1_I4P:idx + 5_I4P) = [x0, x1, x1, x0, x0]
         by(idx + 1_I4P:idx + 5_I4P) = [-y0, -y0, -y1, -y1, -y0]
         idx = idx + 5_I4P
      endif
   enddo
   endsubroutine mesh_block_outlines

   subroutine plate_amr_levels(fig, mesh, normal, position, mirror_y, palette_name, edge_lc, edge_lw, show_legend)
   !< Draw a color-coded AMR refinement-level map of the blocks intersecting a slice plane (IRIS `panels` view).
   type(figure_object), intent(inout)        :: fig          !< Figure (current panel active).
   type(mesh_object),   intent(in)           :: mesh         !< Block-structured AMR mesh.
   integer(I4P),        intent(in), optional :: normal       !< Plane normal axis (1..3).
   real(R8P),           intent(in), optional :: position     !< Plane coordinate along `normal`.
   logical,             intent(in), optional :: mirror_y     !< Mirror across `y = 0` (default `.false.`).
   character(len=*),    intent(in), optional :: palette_name !< Palette for levels (default `'viridis'`).
   character(len=*),    intent(in), optional :: edge_lc      !< Block edge color (default `'#111111'`).
   real(R8P),           intent(in), optional :: edge_lw      !< Block edge width (default `0.5`).
   logical,             intent(in), optional :: show_legend  !< Add per-level key entries (default `.true.`).
   type(palette_object)                      :: pal
   character(len=:), allocatable             :: pname, elc, err_msg
   character(len=7)                          :: hex
   real(R8P)                                 :: pos, elw, dx_max, dx_b, x0, x1, y0, y1, lo_n, hi_n, t
   real(R8P), allocatable                    :: bx(:), by(:)
   integer(I4P)                              :: norm, axes(2), b, nb, lev, max_lev, rgb(3)
   logical                                   :: do_mir, do_leg, hit
   logical                                   :: seen(0:16)

   nb = 0_I4P
   if (allocated(mesh%blocks)) nb = size(mesh%blocks, kind=I4P)
   if (nb == 0_I4P) return
   norm = 3_I4P
   if (present(normal)) then
      norm = normal
   elseif (mesh%null_axis(1)) then
      norm = 1_I4P
   elseif (mesh%null_axis(2)) then
      norm = 2_I4P
   endif
   select case (norm)
   case (1_I4P)
      axes = [2_I4P, 3_I4P]
   case (2_I4P)
      axes = [1_I4P, 3_I4P]
   case default
      axes = [1_I4P, 2_I4P]
   endselect
   pos = 0.0_R8P ; if (present(position)) pos = position
   do_mir = .false. ; if (present(mirror_y)) do_mir = mirror_y
   pname = 'viridis' ; if (present(palette_name)) pname = trim(palette_name)
   elc = '#111111' ; if (present(edge_lc)) elc = trim(edge_lc)
   elw = 0.5_R8P ; if (present(edge_lw)) elw = edge_lw
   do_leg = .true. ; if (present(show_legend)) do_leg = show_legend
   call palette_words(pname, pal, err_msg)

   dx_max = 0.0_R8P
   do b = 1_I4P, nb
      dx_max = max(dx_max, mesh%blocks(b)%spacing(axes(1)))
   enddo
   max_lev = 0_I4P
   do b = 1_I4P, nb
      dx_b = max(mesh%blocks(b)%spacing(axes(1)), 1.0e-15_R8P)
      lev = min(16_I4P, max(0_I4P, nint(log(dx_max / dx_b) / log(2.0_R8P), I4P)))
      max_lev = max(max_lev, lev)
   enddo

   seen = .false.
   do b = 1_I4P, nb
      hit = .true.
      if (.not. mesh%null_axis(norm)) then
         lo_n = mesh%blocks(b)%lo(norm)
         hi_n = mesh%blocks(b)%hi(norm)
         hit = pos >= lo_n - 1.0e-12_R8P .and. pos <= hi_n + 1.0e-12_R8P
      endif
      if (.not. hit) cycle
      dx_b = max(mesh%blocks(b)%spacing(axes(1)), 1.0e-15_R8P)
      lev = min(16_I4P, max(0_I4P, nint(log(dx_max / dx_b) / log(2.0_R8P), I4P)))
      t = 0.5_R8P
      if (max_lev > 0_I4P) t = real(lev, R8P) / real(max_lev, R8P)
      rgb = pal%rgb(t)
      write(hex, '(A1,3Z2.2)') '#', rgb(1), rgb(2), rgb(3)

      x0 = mesh%blocks(b)%lo(axes(1)) ; x1 = mesh%blocks(b)%hi(axes(1))
      y0 = mesh%blocks(b)%lo(axes(2)) ; y1 = mesh%blocks(b)%hi(axes(2))

      if (do_leg .and. .not. seen(lev)) then
         call fig%plot([x0, x1, x1, x0, x0], [y0, y0, y1, y1, y0], with='filledcurves', lc=hex, fs='solid 1', &
                       title='dx = '//fixed(dx_b, 4_I4P))
         seen(lev) = .true.
      else
         call fig%plot([x0, x1, x1, x0, x0], [y0, y0, y1, y1, y0], with='filledcurves', lc=hex, fs='solid 1')
      endif
      if (do_mir) call fig%plot([x0, x1, x1, x0, x0], [-y0, -y0, -y1, -y1, -y0], with='filledcurves', lc=hex, fs='solid 1')
   enddo

   if (elw > 0.0_R8P) then
      call mesh_block_outlines(mesh, bx, by, normal=norm, position=pos, mirror_y=do_mir)
      if (size(bx) > 0) call fig%plot(bx, by, with='lines', lc=elc, lw=elw)
   endif
   endsubroutine plate_amr_levels

   subroutine plate_colorbar_pill(fig, x0, y0, w, h, palette_name, vmin, vmax, label, ink, bg_alpha, fmt_digits)
   !< Draw a translucent dark colorbar pill overlay in normalized canvas box `[x0, y0, w, h]` (IRIS `split` style).
   !<
   !< Requires `fig` to be in manual multiplot mode (`plate_begin(..., multiplot=.true.)`).
   type(figure_object), intent(inout)        :: fig          !< Figure (manual multiplot).
   real(R8P),           intent(in)           :: x0, y0, w, h !< Normalized screen box `[0..1]`.
   character(len=*),    intent(in)           :: palette_name !< Palette specification.
   real(R8P),           intent(in)           :: vmin, vmax   !< Min and max tick labels.
   character(len=*),    intent(in)           :: label        !< Title above colorbar.
   character(len=*),    intent(in), optional :: ink          !< Label/border ink color (default `'#ffffff'`).
   real(R8P),           intent(in), optional :: bg_alpha     !< Pill background opacity `0..1` (default `0.66`).
   integer(I4P),        intent(in), optional :: fmt_digits   !< Decimal places for min/max labels (default `2`).
   type(palette_object)                      :: pal
   character(len=:), allocatable             :: ink_c, err_msg, lo_s, hi_s
   real(R8P)                                 :: alpha_v, r_pill(2, 2), g_pill(2, 2), b_pill(2, 2), a_pill(2, 2)
   real(R8P)                                 :: r_bar(128, 2), g_bar(128, 2), b_bar(128, 2), xb(128), yb(2)
   integer(I4P)                              :: ndig, i, rgb(3)

   ink_c = '#ffffff' ; if (present(ink)) ink_c = trim(ink)
   alpha_v = 0.66_R8P ; if (present(bg_alpha)) alpha_v = min(1.0_R8P, max(0.0_R8P, bg_alpha))
   ndig = 2_I4P ; if (present(fmt_digits)) ndig = max(0_I4P, fmt_digits)

   call palette_words(trim(palette_name), pal, err_msg)

   call fig%next_panel()
   call fig%unset_label()
   call fig%unset_arrow()
   call fig%unset_object()
   call fig%set_margin('l', x0, screen=.true.)
   call fig%set_margin('r', x0 + w, screen=.true.)
   call fig%set_margin('b', y0, screen=.true.)
   call fig%set_margin('t', y0 + h, screen=.true.)
   call fig%set_border(15_I4P)
   call fig%set_border_style(lc='#666666', lw=0.8_R8P)
   call fig%unset_xtics()
   call fig%unset_ytics()
   call fig%set_key(.false.)
   call fig%set_colorbox(.false.)
   call fig%set_xrange(0.0_R8P, 1.0_R8P)
   call fig%set_yrange(0.0_R8P, 1.0_R8P)

   ! Translucent dark background pill via rgbimage alpha channel (works identically in SVG and PNG)
   r_pill = 0.0_R8P ; g_pill = 0.0_R8P ; b_pill = 0.0_R8P ; a_pill = 255.0_R8P * alpha_v
   call fig%rgbimage(r_pill, g_pill, b_pill, [0.25_R8P, 0.75_R8P], [0.25_R8P, 0.75_R8P], alpha=a_pill)

   ! Horizontal 128-step palette bar centered inside the pill
   do i = 1_I4P, 128_I4P
      xb(i) = 0.12_R8P + (real(i, R8P) - 0.5_R8P) * 0.76_R8P / 128.0_R8P
      rgb = pal%rgb(real(i - 1_I4P, R8P) / 127.0_R8P)
      r_bar(i, :) = real(rgb(1), R8P)
      g_bar(i, :) = real(rgb(2), R8P)
      b_bar(i, :) = real(rgb(3), R8P)
   enddo
   yb = [0.40_R8P, 0.52_R8P]
   call fig%rgbimage(r_bar, g_bar, b_bar, xb, yb)
   call fig%plot([0.12_R8P, 0.88_R8P, 0.88_R8P, 0.12_R8P, 0.12_R8P], &
                 [0.34_R8P, 0.34_R8P, 0.58_R8P, 0.58_R8P, 0.34_R8P], with='lines', lc=ink_c, lw=0.9_R8P)
   ! Min/max tick marks
   call fig%plot([0.12_R8P, 0.12_R8P], [0.28_R8P, 0.34_R8P], with='lines', lc=ink_c, lw=0.9_R8P)
   call fig%plot([0.88_R8P, 0.88_R8P], [0.28_R8P, 0.34_R8P], with='lines', lc=ink_c, lw=0.9_R8P)

   lo_s = fixed(vmin, ndig)
   hi_s = fixed(vmax, ndig)
   call fig%set_label(trim(label), 0.50_R8P, 0.76_R8P, system='first', justify='center', color=ink_c, front=.true.)
   call fig%set_label(lo_s, 0.12_R8P, 0.14_R8P, system='first', justify='center', color=ink_c, front=.true.)
   call fig%set_label(hi_s, 0.88_R8P, 0.14_R8P, system='first', justify='center', color=ink_c, front=.true.)
   endsubroutine plate_colorbar_pill

   subroutine plate_inset(fig, parent_ext, inset_box, zoom_ext, border_lc, border_lw, connector_lw)
   !< Mark a zoom box with callout connector lines on the active full-bleed parent panel, then open a
   !< zoomed inset panel at normalized canvas rectangle `inset_box = [x0, y0, w, h]` (`fig256_render.py` parity).
   !<
   !< Leaves the new inset panel active so the caller can immediately plot zoomed fields, contours, and labels.
   type(figure_object), intent(inout)        :: fig          !< Figure (manual multiplot, parent panel active).
   real(R8P),           intent(in)           :: parent_ext(4) !< Parent data window `[xmin, xmax, ymin, ymax]`.
   real(R8P),           intent(in)           :: inset_box(4) !< Normalized inset `[x0, y0, w, h]` in `[0..1]`.
   real(R8P),           intent(in)           :: zoom_ext(4)  !< Zoomed data window `[zxmin, zxmax, zymin, zymax]`.
   character(len=*),    intent(in), optional :: border_lc    !< Box/connector/inset border color (default `'#f3efe4'`).
   real(R8P),           intent(in), optional :: border_lw    !< Inset border line width (default `1.1`).
   real(R8P),           intent(in), optional :: connector_lw !< Callout connector line width (default `0.8`).
   character(len=:), allocatable             :: blc
   real(R8P)                                 :: blw, clw, ix0, ix1, iy0, iy1, px_span, py_span

   blc = '#f3efe4' ; if (present(border_lc)) blc = trim(border_lc)
   blw = 1.1_R8P   ; if (present(border_lw)) blw = border_lw
   clw = 0.8_R8P   ; if (present(connector_lw)) clw = connector_lw

   ! Map inset box normalized coordinates to parent data coordinates (exact for full-bleed parent)
   px_span = parent_ext(2) - parent_ext(1)
   py_span = parent_ext(4) - parent_ext(3)
   ix0 = parent_ext(1) + inset_box(1) * px_span
   ix1 = parent_ext(1) + (inset_box(1) + inset_box(3)) * px_span
   iy0 = parent_ext(3) + inset_box(2) * py_span
   iy1 = parent_ext(3) + (inset_box(2) + inset_box(4)) * py_span

   ! Draw zoom highlight rectangle on parent panel
   call fig%plot([zoom_ext(1), zoom_ext(2), zoom_ext(2), zoom_ext(1), zoom_ext(1)], &
                 [zoom_ext(3), zoom_ext(3), zoom_ext(4), zoom_ext(4), zoom_ext(3)], &
                 with='lines', lc=blc, lw=clw)

   ! Draw two clean non-crossing callout connector lines from zoom box to inset box
   if (ix0 >= zoom_ext(2)) then
      call fig%plot([zoom_ext(1), ix0], [zoom_ext(4), iy1], with='lines', lc=blc, lw=clw)
      call fig%plot([zoom_ext(2), ix0], [zoom_ext(3), iy0], with='lines', lc=blc, lw=clw)
   elseif (ix1 <= zoom_ext(1)) then
      call fig%plot([zoom_ext(2), ix1], [zoom_ext(4), iy1], with='lines', lc=blc, lw=clw)
      call fig%plot([zoom_ext(1), ix1], [zoom_ext(3), iy0], with='lines', lc=blc, lw=clw)
   else
      call fig%plot([zoom_ext(1), ix0], [zoom_ext(4), iy0], with='lines', lc=blc, lw=clw)
      call fig%plot([zoom_ext(2), ix1], [zoom_ext(4), iy0], with='lines', lc=blc, lw=clw)
   endif

   ! Switch to inset panel positioned at exact normalized screen box
   call fig%next_panel()
   call fig%set_margin('l', inset_box(1), screen=.true.)
   call fig%set_margin('r', inset_box(1) + inset_box(3), screen=.true.)
   call fig%set_margin('b', inset_box(2), screen=.true.)
   call fig%set_margin('t', inset_box(2) + inset_box(4), screen=.true.)
   call fig%set_border(15_I4P)
   call fig%set_border_style(lc=blc, lw=blw)
   call fig%unset_xtics()
   call fig%unset_ytics()
   call fig%set_key(.false.)
   call fig%set_colorbox(.false.)
   call fig%set_xrange(zoom_ext(1), zoom_ext(2))
   call fig%set_yrange(zoom_ext(3), zoom_ext(4))
   endsubroutine plate_inset

   subroutine plate_body_overlay(fig, surf, normal, position, color, mirror_y)
   !< Overlay a filled 2D `.loop` or 3D STL meridian-cut body silhouette on the active panel.
   type(figure_object),  intent(inout)        :: fig      !< Figure (current panel active).
   type(surface_object), intent(in)           :: surf     !< Body geometry (`.loop` or `.stl`).
   integer(I4P),         intent(in), optional :: normal   !< Slice plane normal for 3D STL (default 3 = z).
   real(R8P),            intent(in), optional :: position !< Slice position along `normal` (default 0.0).
   character(len=*),     intent(in), optional :: color    !< Fill color (default `'#141414'`).
   logical,              intent(in), optional :: mirror_y !< Mirror across `y = 0` (default `.false.`).
   character(len=:), allocatable              :: col
   logical                                    :: do_mir
   integer(I4P)                               :: norm, k, i0, i1, n, ns
   real(R8P)                                  :: pos
   real(R8P), allocatable                     :: px(:), py(:), segs(:,:,:)

   col = '#141414' ; if (present(color)) col = trim(color)
   do_mir = .false. ; if (present(mirror_y)) do_mir = mirror_y
   norm = 3_I4P ; if (present(normal)) norm = normal
   pos = 0.0_R8P ; if (present(position)) pos = position

   if (surf%is_2d) then
      do k = 1_I4P, surf%n_loops
         i0 = surf%loop_start(k)
         i1 = surf%loop_start(k + 1_I4P) - 1_I4P
         n = i1 - i0 + 1_I4P
         if (n < 3_I4P) cycle
         allocate(px(n + 1_I4P), py(n + 1_I4P))
         px(1:n) = surf%loop_xy(1, i0:i1)
         py(1:n) = surf%loop_xy(2, i0:i1)
         px(n + 1_I4P) = px(1)
         py(n + 1_I4P) = py(1)
         call fig%plot(px, py, with='filledcurves', lc=col, fs='solid 1')
         if (do_mir) call fig%plot(px, -py, with='filledcurves', lc=col, fs='solid 1')
         deallocate(px, py)
      enddo
   else
      call surf%plane_cut(norm, pos + 1.0e-6_R8P * max(surf%hi(norm) - surf%lo(norm), 1.0_R8P), segs)
      ns = size(segs, 3, kind=I4P)
      if (ns >= 3_I4P) then
         call chain_segments_polygon(segs, px, py)
         if (allocated(px) .and. size(px) >= 3_I4P) then
            call fig%plot(px, py, with='filledcurves', lc=col, fs='solid 1')
            if (do_mir) call fig%plot(px, -py, with='filledcurves', lc=col, fs='solid 1')
         endif
      endif
   endif
   endsubroutine plate_body_overlay

   pure subroutine chain_segments_polygon(segs, px, py)
   !< Order unordered 2D intersection segments `(2, 2, ns)` into a closed polygon `(px, py)` by nearest-endpoint chaining.
   real(R8P),              intent(in)  :: segs(:,:,:)
   real(R8P), allocatable, intent(out) :: px(:), py(:)
   integer(I4P)                        :: ns, n_out, k, best_k, best_end, step
   logical,   allocatable              :: used(:)
   real(R8P), allocatable              :: tx(:), ty(:)
   real(R8P)                           :: cx, cy, best_d, d1, d2

   ns = size(segs, 3, kind=I4P)
   if (ns < 3_I4P) then
      allocate(px(0), py(0))
      return
   endif
   allocate(used(ns), source=.false.)
   allocate(tx(ns + 2_I4P), ty(ns + 2_I4P))

   used(1) = .true.
   tx(1) = segs(1, 1, 1) ; ty(1) = segs(2, 1, 1)
   tx(2) = segs(1, 2, 1) ; ty(2) = segs(2, 2, 1)
   cx = tx(2) ; cy = ty(2)
   n_out = 2_I4P

   do step = 2_I4P, ns
      best_k = 0_I4P ; best_end = 1_I4P ; best_d = huge(1.0_R8P)
      do k = 1_I4P, ns
         if (used(k)) cycle
         d1 = hypot(segs(1, 1, k) - cx, segs(2, 1, k) - cy)
         d2 = hypot(segs(1, 2, k) - cx, segs(2, 2, k) - cy)
         if (d1 < best_d) then
            best_d = d1 ; best_k = k ; best_end = 2_I4P
         endif
         if (d2 < best_d) then
            best_d = d2 ; best_k = k ; best_end = 1_I4P
         endif
      enddo
      if (best_k == 0_I4P) exit
      used(best_k) = .true.
      cx = segs(1, best_end, best_k)
      cy = segs(2, best_end, best_k)
      n_out = n_out + 1_I4P
      tx(n_out) = cx ; ty(n_out) = cy
   enddo
   if (hypot(tx(n_out) - tx(1), ty(n_out) - ty(1)) > 1.0e-12_R8P) then
      n_out = n_out + 1_I4P
      tx(n_out) = tx(1) ; ty(n_out) = ty(1)
   endif
   allocate(px(n_out), py(n_out))
   px = tx(1:n_out) ; py = ty(1:n_out)
   endsubroutine chain_segments_polygon

endmodule foresight_plates
