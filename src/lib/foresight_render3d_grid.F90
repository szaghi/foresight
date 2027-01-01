!< foresight_render3d_grid, native multi-view 3D plate compositor (`scene3d_grid_object`) for PNG and WebGL HTML.
module foresight_render3d_grid
!< foresight_render3d_grid, native multi-view 3D plate compositor (`scene3d_grid_object`).
!<
!< Renders a `rows x cols` grid of independent `scene3d_object` viewports (front / top / side / isometric, parameter
!< sweeps, or solver-vs-solver comparisons) into a single publication RGBA plate with panel divider borders, per-panel
!< label pills, an optional global title/timestamp banner, and unobstructed shared colorbar(s).
use foresight_png, only : png_write
use foresight_render3d, only : MAX_COLORBARS3D, axes_box3d_object, colorbar3d_object, pack_scene3d_to_html, parse_hex_rgb, &
                               scalebar3d_object, scene3d_object, title3d_object, triad3d_object
use foresight_render3d_annot, only : draw_scene3d_annotations
use foresight_render3d_html, only : html3d_grid_object, write_scene3d_grid_html
use penf, only : I4P, R4P, R8P

implicit none
private
public :: scene3d_grid_object
public :: scene3d_panel_entry

type :: scene3d_panel_entry
   !< One viewport slot inside a `scene3d_grid_object`.
   logical               :: occupied     = .false.    !< Whether a `scene3d_object` has been assigned.
   type(scene3d_object)  :: scene                     !< Independent 3D scene for this panel.
   character(len=160)    :: label        = ''         !< Optional per-panel corner label pill.
   character(len=16)     :: label_corner = 'top-left' !< Label corner (`top-left`, `top-right`, `bottom-left`, `bottom-right`).
endtype scene3d_panel_entry

type :: scene3d_grid_object
   !< Multi-view `rows x cols` 3D scene compositor outputting composite PNGs (and synchronized WebGL HTML).
   integer(I4P)                           :: rows         = 1_I4P !< Grid row count.
   integer(I4P)                           :: cols         = 1_I4P !< Grid column count.
   integer(I4P)                           :: width        = 1280_I4P !< Total plate width [px].
   integer(I4P)                           :: height       = 720_I4P  !< Total plate height [px].
   real(R4P)                              :: background(3) = [1.0_R4P, 1.0_R4P, 1.0_R4P] !< Plate background RGB (`0..1`).
   real(R4P)                              :: border_rgb(3) = [0.72_R4P, 0.72_R4P, 0.76_R4P] !< Panel divider border RGB (`0..1`).
   integer(I4P)                           :: gap_px       = 4_I4P  !< Pixel gap between adjacent viewports.
   logical                                :: show_borders = .true. !< Draw 1-px panel frames around viewports.
   logical                                :: sync_cameras = .true. !< Default camera-linking mode for WebGL HTML export.
   type(title3d_object)                   :: title_hud             !< Global plate title banner / timestamp pill.
   integer(I4P)                           :: n_colorbars  = 0_I4P  !< Number of shared colorbars (`0..MAX_COLORBARS3D`).
   type(colorbar3d_object)                :: colorbars(MAX_COLORBARS3D) !< Shared colorbar definitions.
   type(scene3d_panel_entry), allocatable :: panels(:,:)           !< Viewport grid `(rows, cols)`.
   contains
      procedure, pass(self) :: free                => grid_free
      procedure, pass(self) :: init                => grid_init
      procedure, pass(self) :: set_panel           => grid_set_panel
      procedure, pass(self) :: set_title           => grid_set_title
      procedure, pass(self) :: set_timestamp       => grid_set_timestamp
      procedure, pass(self) :: add_shared_colorbar => grid_add_shared_colorbar
      procedure, pass(self) :: clear_colorbars     => grid_clear_colorbars
      procedure, pass(self) :: render              => grid_render
      procedure, pass(self) :: save                => grid_save
endtype scene3d_grid_object

contains
   subroutine grid_free(self)
   !< Release all panels and reset grid state.
   class(scene3d_grid_object), intent(inout) :: self
   integer(I4P)                              :: r, c

   if (allocated(self%panels)) then
      do c = 1_I4P, size(self%panels, 2, kind=I4P)
         do r = 1_I4P, size(self%panels, 1, kind=I4P)
            call self%panels(r, c)%scene%free()
            self%panels(r, c)%occupied = .false.
            self%panels(r, c)%label = ''
         enddo
      enddo
      deallocate(self%panels)
   endif
   self%rows = 1_I4P ; self%cols = 1_I4P ; self%width = 1280_I4P ; self%height = 720_I4P
   self%gap_px = 4_I4P ; self%show_borders = .true. ; self%sync_cameras = .true.
   self%title_hud = title3d_object()
   self%n_colorbars = 0_I4P
   endsubroutine grid_free

   subroutine grid_init(self, rows, cols, width, height, background, title, gap_px, border_color, show_borders, sync_cameras)
   !< Initialize a `rows x cols` multi-view 3D plate of total size `(width, height)`.
   class(scene3d_grid_object), intent(inout)        :: self
   integer(I4P),               intent(in)           :: rows, cols
   integer(I4P),               intent(in), optional :: width, height, gap_px
   character(len=*),           intent(in), optional :: background, title, border_color
   logical,                    intent(in), optional :: show_borders, sync_cameras
   real(R4P)                                        :: luma

   call self%free()
   self%rows = max(rows, 1_I4P)
   self%cols = max(cols, 1_I4P)
   if (present(width))  self%width  = max(width,  64_I4P)
   if (present(height)) self%height = max(height, 64_I4P)
   if (present(gap_px)) self%gap_px = max(gap_px, 0_I4P)
   if (present(background)) then
      self%background = parse_hex_rgb(trim(background))
   else
      self%background = [1.0_R4P, 1.0_R4P, 1.0_R4P]
   endif
   if (present(border_color)) then
      self%border_rgb = parse_hex_rgb(trim(border_color))
   else
      luma = 0.2126_R4P * self%background(1) + 0.7152_R4P * self%background(2) + 0.0722_R4P * self%background(3)
      if (luma < 0.45_R4P) then
         self%border_rgb = [0.28_R4P, 0.34_R4P, 0.44_R4P]
      else
         self%border_rgb = [0.74_R4P, 0.76_R4P, 0.80_R4P]
      endif
   endif
   if (present(show_borders)) self%show_borders = show_borders
   if (present(sync_cameras)) self%sync_cameras = sync_cameras
   if (present(title)) then
      if (len_trim(title) > 0) call self%set_title(trim(title))
   endif
   allocate(self%panels(self%rows, self%cols))
   endsubroutine grid_init

   subroutine grid_set_panel(self, r, c, scene, label, label_corner)
   !< Assign `scene` to grid slot `(r, c)` (`1 <= r <= rows`, `1 <= c <= cols`) with optional corner label pill.
   class(scene3d_grid_object), intent(inout)        :: self
   integer(I4P),               intent(in)           :: r, c
   type(scene3d_object),       intent(in)           :: scene
   character(len=*),           intent(in), optional :: label, label_corner

   if (.not. allocated(self%panels)) call self%init(max(r, 1_I4P), max(c, 1_I4P))
   if (r < 1_I4P .or. r > self%rows .or. c < 1_I4P .or. c > self%cols) return
   call self%panels(r, c)%scene%free()
   self%panels(r, c)%scene = scene
   self%panels(r, c)%scene%gpu_cache%has_dev_frame = .false.
   self%panels(r, c)%scene%gpu_cache%has_dev_smap  = .false.
   self%panels(r, c)%occupied = .true.
   self%panels(r, c)%label = ''
   if (present(label)) self%panels(r, c)%label = trim(label)
   self%panels(r, c)%label_corner = 'top-left'
   if (present(label_corner)) then
      if (len_trim(label_corner) > 0) self%panels(r, c)%label_corner = trim(adjustl(label_corner))
   endif
   endsubroutine grid_set_panel

   subroutine grid_set_title(self, text, corner, color, font_size, pill)
   !< Configure the global multi-view plate title banner.
   class(scene3d_grid_object), intent(inout)        :: self
   character(len=*),           intent(in)           :: text
   character(len=*),           intent(in), optional :: corner, color
   real(R8P),                  intent(in), optional :: font_size
   logical,                    intent(in), optional :: pill

   self%title_hud%text = trim(text)
   self%title_hud%active = (len_trim(text) > 0)
   self%title_hud%corner = 'top-center'
   if (present(corner)) self%title_hud%corner = trim(adjustl(corner))
   if (present(color))  self%title_hud%color  = trim(adjustl(color))
   if (present(font_size)) self%title_hud%font_size = max(font_size, 10.0_R8P)
   if (present(pill)) self%title_hud%pill = pill
   endsubroutine grid_set_title

   subroutine grid_set_timestamp(self, text, corner, color, font_size, pill)
   !< Configure an optional global timestamp / iteration pill.
   class(scene3d_grid_object), intent(inout)        :: self
   character(len=*),           intent(in)           :: text
   character(len=*),           intent(in), optional :: corner, color
   real(R8P),                  intent(in), optional :: font_size
   logical,                    intent(in), optional :: pill

   self%title_hud%timestamp = trim(text)
   self%title_hud%ts_active = (len_trim(text) > 0)
   self%title_hud%ts_corner = 'top-right'
   if (present(corner)) self%title_hud%ts_corner = trim(adjustl(corner))
   if (present(color))  self%title_hud%ts_color  = trim(adjustl(color))
   if (present(font_size)) self%title_hud%ts_font_size = max(font_size, 9.0_R8P)
   if (present(pill)) self%title_hud%ts_pill = pill
   endsubroutine grid_set_timestamp

   subroutine grid_add_shared_colorbar(self, palette, clim, label, position, vertical, color, font_size, &
                                       length_frac, thickness_px, pill)
   !< Add a shared scalar colorbar overlay (up to `MAX_COLORBARS3D`) to the composite plate margin.
   class(scene3d_grid_object), intent(inout)        :: self
   character(len=*),           intent(in)           :: palette
   real(R8P),                  intent(in)           :: clim(2)
   character(len=*),           intent(in), optional :: label, position, color
   logical,                    intent(in), optional :: vertical, pill
   real(R8P),                  intent(in), optional :: font_size, length_frac, thickness_px
   type(colorbar3d_object)                          :: cb

   if (self%n_colorbars >= MAX_COLORBARS3D) return
   cb%active = .true.
   cb%palette = trim(adjustl(palette))
   cb%vmin = clim(1) ; cb%vmax = clim(2)
   if (present(label)) cb%label = trim(label)
   cb%position = 'right'
   if (present(position)) cb%position = trim(adjustl(position))
   if (present(vertical)) then
      cb%vertical = vertical
   else
      cb%vertical = (trim(cb%position) == 'right' .or. trim(cb%position) == 'left')
   endif
   if (present(color))        cb%color = trim(adjustl(color))
   if (present(font_size))    cb%font_size = max(font_size, 9.0_R8P)
   if (present(length_frac))  cb%length_frac = min(max(length_frac, 0.15_R8P), 0.78_R8P)
   if (present(thickness_px)) cb%thickness_px = min(max(thickness_px, 8.0_R8P), 36.0_R8P)
   if (present(pill))         cb%pill = pill
   self%n_colorbars = self%n_colorbars + 1_I4P
   self%colorbars(self%n_colorbars) = cb
   endsubroutine grid_add_shared_colorbar

   subroutine grid_clear_colorbars(self)
   !< Remove all shared colorbars.
   class(scene3d_grid_object), intent(inout) :: self

   self%n_colorbars = 0_I4P
   endsubroutine grid_clear_colorbars

   subroutine grid_render(self, rgba, iostat, iomsg)
   !< Render every occupied viewport and composite them into a single `(4, width, height)` RGBA framebuffer.
   class(scene3d_grid_object), intent(inout) :: self
   integer(I4P), allocatable,  intent(out)   :: rgba(:,:,:)
   integer(I4P),               intent(out)   :: iostat
   character(len=:), allocatable, intent(out):: iomsg
   integer(I4P)                              :: w, h, r, c, gap, top_pad, bot_pad, left_pad, right_pad
   integer(I4P)                              :: avail_w, avail_h, cw, ch, vx0, vy0, vw, vh
   integer(I4P)                              :: bg_i(3), bd_i(3), px, py, k, save_w, save_h
   integer(I4P), allocatable                 :: p_rgba(:,:,:)
   type(axes_box3d_object)                   :: no_axes
   type(triad3d_object)                      :: no_triad
   type(scalebar3d_object)                   :: no_scale
   type(title3d_object)                      :: lbl_hud
   type(colorbar3d_object)                   :: no_cb(MAX_COLORBARS3D)
   real(R8P), parameter                      :: DUMMY_POS(3) = [0.0_R8P, 0.0_R8P, 3.0_R8P]
   real(R8P), parameter                      :: DUMMY_FOC(3) = [0.0_R8P, 0.0_R8P, 0.0_R8P]
   real(R8P), parameter                      :: DUMMY_R(3)   = [1.0_R8P, 0.0_R8P, 0.0_R8P]
   real(R8P), parameter                      :: DUMMY_U(3)   = [0.0_R8P, 1.0_R8P, 0.0_R8P]
   real(R8P), parameter                      :: DUMMY_F(3)   = [0.0_R8P, 0.0_R8P, -1.0_R8P]

   iostat = 0_I4P ; iomsg = ''
   if (.not. allocated(self%panels)) then
      iostat = 1_I4P ; iomsg = 'scene3d_grid: not initialized' ; return
   endif
   w = max(self%width, 64_I4P)
   h = max(self%height, 64_I4P)
   gap = max(self%gap_px, 0_I4P)

   ! Reserve clean margins so global title banner & shared colorbars never occlude 3D viewports
   top_pad = gap ; bot_pad = gap ; left_pad = gap ; right_pad = gap
   if (self%title_hud%active .and. len_trim(self%title_hud%text) > 0) then
      if (trim(adjustl(self%title_hud%corner)) == 'bottom-center') then
         bot_pad = max(bot_pad, nint(self%title_hud%font_size, I4P) + 28_I4P)
      else
         top_pad = max(top_pad, nint(self%title_hud%font_size, I4P) + 28_I4P)
      endif
   endif
   do k = 1_I4P, self%n_colorbars
      if (.not. self%colorbars(k)%active) cycle
      if (self%colorbars(k)%vertical) then
         if (trim(adjustl(self%colorbars(k)%position)) == 'left' .or. &
             trim(adjustl(self%colorbars(k)%position)) == 'top-left' .or. &
             trim(adjustl(self%colorbars(k)%position)) == 'bottom-left') then
            left_pad = left_pad + 108_I4P
         else
            right_pad = right_pad + 108_I4P
         endif
      else
         if (trim(adjustl(self%colorbars(k)%position)) == 'top' .or. &
             trim(adjustl(self%colorbars(k)%position)) == 'top-left' .or. &
             trim(adjustl(self%colorbars(k)%position)) == 'top-right') then
            top_pad = top_pad + 94_I4P
         else
            bot_pad = bot_pad + 94_I4P
         endif
      endif
   enddo

   avail_w = max(w - left_pad - right_pad - (self%cols - 1_I4P) * gap, self%cols * 16_I4P)
   avail_h = max(h - top_pad  - bot_pad   - (self%rows - 1_I4P) * gap, self%rows * 16_I4P)
   cw = avail_w / self%cols
   ch = avail_h / self%rows

   allocate(rgba(4, w, h))
   bg_i = min(255_I4P, max(0_I4P, nint(255.0_R4P * self%background, I4P)))
   bd_i = min(255_I4P, max(0_I4P, nint(255.0_R4P * self%border_rgb, I4P)))
   !$omp parallel do default(none) shared(w, h, rgba, bg_i) private(px, py) schedule(static)
   do py = 1_I4P, h
      do px = 1_I4P, w
         rgba(1, px, py) = bg_i(1) ; rgba(2, px, py) = bg_i(2)
         rgba(3, px, py) = bg_i(3) ; rgba(4, px, py) = 255_I4P
      enddo
   enddo
   !$omp end parallel do

   do r = 1_I4P, self%rows
      vy0 = top_pad + (r - 1_I4P) * (ch + gap) + 1_I4P
      vh = ch
      if (r == self%rows) vh = max(16_I4P, min(ch, h - bot_pad - vy0 + 1_I4P))
      do c = 1_I4P, self%cols
         vx0 = left_pad + (c - 1_I4P) * (cw + gap) + 1_I4P
         vw = cw
         if (c == self%cols) vw = max(16_I4P, min(cw, w - right_pad - vx0 + 1_I4P))
         if (vx0 < 1_I4P .or. vy0 < 1_I4P .or. vx0 + vw - 1_I4P > w .or. vy0 + vh - 1_I4P > h) cycle

         if (self%panels(r, c)%occupied) then
            save_w = self%panels(r, c)%scene%width
            save_h = self%panels(r, c)%scene%height
            self%panels(r, c)%scene%width  = vw
            self%panels(r, c)%scene%height = vh
            call self%panels(r, c)%scene%render(p_rgba, iostat, iomsg)
            self%panels(r, c)%scene%width  = save_w
            self%panels(r, c)%scene%height = save_h
            if (iostat /= 0_I4P) return

            if (len_trim(self%panels(r, c)%label) > 0) then
               lbl_hud = title3d_object()
               lbl_hud%ts_active    = .true.
               lbl_hud%timestamp    = trim(self%panels(r, c)%label)
               lbl_hud%ts_corner    = trim(self%panels(r, c)%label_corner)
               lbl_hud%ts_font_size = 13.0_R8P
               lbl_hud%ts_pill      = .true.
               call draw_scene3d_annotations(p_rgba, vw, vh, DUMMY_POS, DUMMY_FOC, DUMMY_R, DUMMY_U, DUMMY_F, &
                                             30.0_R8P, .false., 1.0_R8P, 1.0e-3_R8P, self%panels(r, c)%scene%background, &
                                             [0.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], &
                                             no_axes, no_triad, no_scale, lbl_hud, 0_I4P, no_cb)
            endif

            !$omp parallel do default(none) shared(vw, vh, vx0, vy0, rgba, p_rgba) private(px, py) schedule(static)
            do py = 1_I4P, vh
               do px = 1_I4P, vw
                  rgba(1:4, vx0 + px - 1_I4P, vy0 + py - 1_I4P) = p_rgba(1:4, px, py)
               enddo
            enddo
            !$omp end parallel do
            deallocate(p_rgba)
         endif

         if (self%show_borders) then
            do px = vx0, vx0 + vw - 1_I4P
               rgba(1:3, px, vy0)            = bd_i ; rgba(4, px, vy0)            = 255_I4P
               rgba(1:3, px, vy0 + vh - 1_I4P) = bd_i ; rgba(4, px, vy0 + vh - 1_I4P) = 255_I4P
            enddo
            do py = vy0, vy0 + vh - 1_I4P
               rgba(1:3, vx0, py)            = bd_i ; rgba(4, vx0, py)            = 255_I4P
               rgba(1:3, vx0 + vw - 1_I4P, py) = bd_i ; rgba(4, vx0 + vw - 1_I4P, py) = 255_I4P
            enddo
         endif
      enddo
   enddo

   if (self%title_hud%active .or. self%title_hud%ts_active .or. self%n_colorbars > 0_I4P) then
      call draw_scene3d_annotations(rgba, w, h, DUMMY_POS, DUMMY_FOC, DUMMY_R, DUMMY_U, DUMMY_F, &
                                    30.0_R8P, .false., 1.0_R8P, 1.0e-3_R8P, self%background, &
                                    [0.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], &
                                    no_axes, no_triad, no_scale, self%title_hud, self%n_colorbars, self%colorbars)
   endif
   endsubroutine grid_render

   subroutine grid_save(self, file, iostat, iomsg, effort)
   !< Render `self` and write composite PNG (`*.png`) or synchronized WebGL HTML (`*.html`/`*.htm`) to `file`.
   class(scene3d_grid_object),    intent(inout)        :: self
   character(len=*),              intent(in)           :: file
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   integer(I4P),                  intent(in), optional :: effort
   integer(I4P), allocatable                           :: rgba(:,:,:)
   type(html3d_grid_object)                            :: hg
   integer(I4P)                                        :: r, c, np, idx

   if (is_grid_html_ext(trim(file))) then
      if (.not. allocated(self%panels)) then
         iostat = 1_I4P ; iomsg = 'scene3d_grid: not initialized' ; return
      endif
      np = 0_I4P
      do r = 1_I4P, self%rows
         do c = 1_I4P, self%cols
            if (self%panels(r, c)%occupied) np = np + 1_I4P
         enddo
      enddo
      hg%rows = self%rows ; hg%cols = self%cols
      hg%width = self%width ; hg%height = self%height
      hg%background = self%background ; hg%border_rgb = self%border_rgb
      hg%sync_cameras = self%sync_cameras
      hg%title_hud = self%title_hud
      hg%n_colorbars = self%n_colorbars ; hg%colorbars = self%colorbars
      hg%n_panels = np
      allocate(hg%panels(max(np, 1_I4P)))
      idx = 0_I4P
      do r = 1_I4P, self%rows
         do c = 1_I4P, self%cols
            if (.not. self%panels(r, c)%occupied) cycle
            idx = idx + 1_I4P
            hg%panels(idx)%row = r ; hg%panels(idx)%col = c
            hg%panels(idx)%label = self%panels(r, c)%label
            call pack_scene3d_to_html(self%panels(r, c)%scene, hg%panels(idx)%scene)
         enddo
      enddo
      call write_scene3d_grid_html(hg, trim(file), iostat, iomsg)
      return
   endif

   call self%render(rgba, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call png_write(trim(file), rgba, effort=effort, iostat=iostat, iomsg=iomsg)
   endsubroutine grid_save

   pure logical function is_grid_html_ext(path)
   character(len=*), intent(in) :: path
   integer(I4P)                 :: n, i, c
   character(len=5)             :: tail

   is_grid_html_ext = .false.
   n = len_trim(path)
   if (n < 4_I4P) return
   tail = ''
   do i = max(1_I4P, n - 4_I4P), n
      c = iachar(path(i:i))
      if (c >= iachar('A') .and. c <= iachar('Z')) c = c + 32_I4P
      tail = trim(tail)//achar(c)
   enddo
   if (len_trim(tail) >= 5_I4P) then
      if (tail(len_trim(tail) - 4_I4P:len_trim(tail)) == '.html') is_grid_html_ext = .true.
   endif
   if (len_trim(tail) >= 4_I4P) then
      if (tail(len_trim(tail) - 3_I4P:len_trim(tail)) == '.htm') is_grid_html_ext = .true.
   endif
   endfunction is_grid_html_ext
endmodule foresight_render3d_grid
