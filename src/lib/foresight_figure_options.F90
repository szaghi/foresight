!< foresight_figure_options, panel 3D option setters and annotation builders factored out of foresight_figure.
module foresight_figure_options
!< foresight_figure_options, panel 3D option setters and annotation builders factored out of foresight_figure.
use foresight_annotations, only : arrow_object, label_object, place_object, shape_object
use foresight_axes, only : axes_object, wall_polygon
use foresight_contour, only : CONTOUR_BSPLINE, CONTOUR_CUBIC, CONTOUR_LINEAR, LEVELS_AUTO, LEVELS_DISCRETE, &
                              LEVELS_INCREMENTAL
use foresight_dgrid3d, only : DGRID_BOX, DGRID_CAUCHY, DGRID_EXP, DGRID_GAUSS, DGRID_HANN, DGRID_QNORM, DGRID_SPLINES
use foresight_pm3d, only : CORNERS_C1, CORNERS_GEOMEAN, CORNERS_HARMEAN, CORNERS_MAX, CORNERS_MEAN, CORNERS_MEDIAN, &
                           CORNERS_MIN, CORNERS_RMS
use foresight_style, only : dash_table, fill_style, style_object, FILL_SOLID
use penf, only : I4P, R8P

implicit none
private
public :: build_arrow_item
public :: build_label_item
public :: build_object_item
public :: panel_set_boxdepth
public :: panel_set_contour
public :: panel_set_contourfill
public :: panel_set_dgrid3d
public :: panel_set_hidden3d
public :: panel_set_pm3d
public :: panel_set_spotlight
public :: panel_set_view
public :: panel_set_wall
public :: panel_set_xyplane
public :: place_coords

contains
   subroutine place_coords(x, y, system, caller, p, err)
   !< Parse coordinate position `(x, y)` in `system` (`first` when absent; one word or two: x then y).
   real(R8P),                     intent(in)           :: x, y
   character(len=*),              intent(in), optional :: system
   character(len=*),              intent(in)           :: caller
   type(place_object),            intent(out)          :: p
   character(len=:), allocatable, intent(out)          :: err
   character(len=:), allocatable                       :: words
   integer(I4P)                                        :: k

   err = ''
   p%x = x
   p%y = y
   if (.not. present(system)) return
   words = trim(adjustl(system))
   k = index(words, ' ', kind=I4P)
   if (k == 0_I4P) then
      p%sx = words
      p%sy = words
   else
      p%sx = words(1:k - 1_I4P)
      p%sy = trim(adjustl(words(k + 1_I4P:)))
   endif
   if (all(p%sx /= ['first    ', 'second   ', 'graph    ', 'screen   ', 'character']) .or. all(p%sy /= ['first    ', 'second   ', &
      'graph    ', 'screen   ', 'character'])) then
      err = 'foresight: '//caller//': coordinate systems are first, second, graph, screen or character, not "'//system//'"'
   endif
   endsubroutine place_coords

   subroutine build_label_item(text, x, y, label, err, tag, system, justify, rotate, color, front, point, pt, ps, offset, &
                               offset_system)
   !< Validate and populate a `label_object` for `figure_object%set_label`.
   character(len=*),              intent(in)           :: text
   real(R8P),                     intent(in)           :: x, y
   type(label_object),            intent(out)          :: label
   character(len=:), allocatable, intent(out)          :: err
   integer(I4P),                  intent(in), optional :: tag, pt
   character(len=*),              intent(in), optional :: system, justify, color, offset_system
   real(R8P),                     intent(in), optional :: rotate, ps, offset(2)
   logical,                       intent(in), optional :: front, point
   type(place_object)                                  :: probe

   err = ''
   label%text = text
   call place_coords(x, y, system, 'set_label', label%at, err)
   if (len(err) > 0) return
   if (present(tag)) label%tag = tag
   if (present(justify)) then
      if (all(justify /= ['left  ', 'center', 'right '])) then
         err = 'foresight: set_label: justify must be left, center or right, not "'//justify//'"'
         return
      endif
      label%justify = justify
   endif
   if (present(rotate)) label%rotate = rotate
   label%color = ''
   if (present(color)) label%color = color
   if (present(front)) label%front = front
   if (present(point)) label%point = point
   if (present(pt)) label%pt = pt
   if (present(ps)) label%ps = ps
   if (present(offset)) label%offset = offset
   if (present(offset_system)) then
      call place_coords(0.0_R8P, 0.0_R8P, offset_system, 'set_label', probe, err)
      if (len(err) > 0) return
      label%offset_system = [probe%sx, probe%sy]
   endif
   endsubroutine build_label_item

   subroutine build_arrow_item(x1, y1, x2, y2, dashes, arrow, err, tag, system, to_system, relative, head, length, angle, &
                               filled, front, lc, lw, dt)
   !< Validate and populate an `arrow_object` for `figure_object%set_arrow`.
   real(R8P),                     intent(in)           :: x1, y1, x2, y2
   type(dash_table),              intent(in)           :: dashes
   type(arrow_object),            intent(out)          :: arrow
   character(len=:), allocatable, intent(out)          :: err
   integer(I4P),                  intent(in), optional :: tag, dt
   character(len=*),              intent(in), optional :: system, to_system, head, filled, lc
   logical,                       intent(in), optional :: relative, front
   real(R8P),                     intent(in), optional :: length, angle, lw
   type(style_object)                                  :: line

   err = ''
   call place_coords(x1, y1, system, 'set_arrow', arrow%from, err)
   if (len(err) > 0) return
   if (present(to_system)) then
      call place_coords(x2, y2, to_system, 'set_arrow', arrow%to, err)
   else
      call place_coords(x2, y2, system, 'set_arrow', arrow%to, err)
   endif
   if (len(err) > 0) return
   if (present(tag)) arrow%tag = tag
   if (present(relative)) arrow%relative = relative
   if (present(head)) then
      select case (head)
      case ('nohead')   ; arrow%head = 0_I4P
      case ('head')     ; arrow%head = 1_I4P
      case ('backhead') ; arrow%head = 2_I4P
      case ('heads')    ; arrow%head = 3_I4P
      case default
         err = 'foresight: set_arrow: head must be head, nohead, backhead or heads, not "'//head//'"'
         return
      endselect
   endif
   if (present(length)) arrow%length = length
   if (present(angle)) arrow%angle = angle
   if (present(filled)) then
      if (all(filled /= ['nofilled', 'filled  ', 'empty   ', 'noborder'])) then
         err = 'foresight: set_arrow: filled must be nofilled, filled, empty or noborder, not "'//filled//'"'
         return
      endif
      arrow%fill = filled
   endif
   if (present(front)) arrow%front = front
   arrow%color = ''
   if (present(lc)) arrow%color = lc
   if (present(lw)) arrow%lw = lw
   arrow%dashes = ''
   if (present(dt)) then
      line%dashtype = dt
      line%linewidth = arrow%lw
      arrow%dashes = line%dasharray(dashes)
   endif
   endsubroutine build_arrow_item

   subroutine build_object_item(kind, x, y, object, err, tag, system, width, height, radius, angle, arc, fc, fs, lw, dt, &
                                layer, clip, z)
   !< Validate and populate a `shape_object` for `figure_object%set_object`.
   character(len=*),              intent(in)           :: kind
   real(R8P),                     intent(in)           :: x(:), y(:)
   type(shape_object),            intent(out)          :: object
   character(len=:), allocatable, intent(out)          :: err
   integer(I4P),                  intent(in), optional :: tag, dt
   character(len=*),              intent(in), optional :: system, fc, fs, layer
   real(R8P),                     intent(in), optional :: width, height, radius, angle, arc(2), lw, z(:)
   logical,                       intent(in), optional :: clip
   character(len=:), allocatable                       :: bad
   integer(I4P)                                        :: k

   err = ''
   if (size(x) /= size(y) .or. size(x) == 0) then
      err = 'foresight: set_object: x and y need the same, nonzero size' ; return
   endif
   if (all(kind /= ['rectangle', 'circle   ', 'ellipse  ', 'polygon  '])) then
      err = 'foresight: set_object: kind must be rectangle, circle, ellipse or polygon, not "'//kind//'"' ; return
   endif
   object%kind = kind
   allocate(object%points(size(x)))
   do k = 1_I4P, size(x, kind=I4P)
      call place_coords(x(k), y(k), system, 'set_object', object%points(k), err)
      if (len(err) > 0) return
   enddo
   if (present(z)) then
      if (kind /= 'polygon' .or. size(z) /= size(x)) then
         err = 'foresight: set_object: z gives a polygon''s heights, one per vertex' ; return
      endif
      do k = 1_I4P, size(x, kind=I4P)
         object%points(k)%z = z(k)
         object%points(k)%sz = object%points(k)%sx
      enddo
   endif
   object%size%sx = object%points(1)%sx
   object%size%sy = object%points(1)%sy
   select case (kind)
   case ('rectangle')
      if (present(width) .neqv. present(height)) then
         err = 'foresight: set_object: a rectangle takes width and height' ; return
      endif
      object%sized = present(width)
      if (.not. object%sized .and. size(x) /= 2) then
         err = 'foresight: set_object: a rectangle takes two corners, or a centre with width and height' ; return
      endif
      if (object%sized) object%size = place_object(x=width, y=height, sx=object%points(1)%sx, sy=object%points(1)%sy)
      object%style%fill = FILL_SOLID
      object%style%density = 1.0_R8P
      object%style%color = 'white'
      object%style%border_color = 'black'
   case ('circle')
      if (.not. present(radius)) then
         err = 'foresight: set_object: a circle takes its radius' ; return
      endif
      object%size%x = radius
      if (present(arc)) object%arc = arc
      object%style%color = 'black'
   case ('ellipse')
      if (.not. (present(width) .and. present(height))) then
         err = 'foresight: set_object: an ellipse takes width and height' ; return
      endif
      object%size = place_object(x=width, y=height, sx=object%points(1)%sx, sy=object%points(1)%sy)
      if (present(angle)) object%angle = angle
      object%style%color = 'black'
   case ('polygon')
      if (size(x) < 3) then
         err = 'foresight: set_object: a polygon takes 3 vertices at least' ; return
      endif
      object%style%color = 'black'
   endselect
   object%style%border = .true.
   if (present(fc)) then
      object%style%color = fc
      if (allocated(object%style%border_color) .and. kind /= 'rectangle') deallocate(object%style%border_color)
   endif
   if (present(fs)) then
      call fill_style(fs, object%style, bad)
      if (len(bad) > 0) then
         err = 'foresight: set_object: unsupported fill style "'//bad//'"' ; return
      endif
   endif
   if (present(lw)) object%style%linewidth = lw
   if (present(dt)) then
      if (dt < 1_I4P .or. dt > 5_I4P) then
         err = 'foresight: set_object: dash types 1 to 5' ; return
      endif
      object%style%dashtype = dt
   endif
   if (present(layer)) then
      if (all(layer /= ['behind    ', 'back      ', 'front     ', 'depthorder'])) then
         err = 'foresight: set_object: layer must be behind, back, front or depthorder, not "'//layer//'"' ; return
      endif
      object%layer = layer
      if (layer == 'depthorder') object%layer = 'depth'
   endif
   if (present(clip)) object%clip = clip
   if (present(tag)) object%tag = tag
   endsubroutine build_object_item

   subroutine panel_set_contour(panel, err, on, place, kind, levels, discrete, incremental, points, order, firstlinetype, &
                                sorted, format, onecolor)
   !< Configure 3D contour settings on `panel`.
   type(axes_object),             intent(inout)        :: panel
   character(len=:), allocatable, intent(out)          :: err
   logical,                       intent(in), optional :: on, sorted, onecolor
   character(len=*),              intent(in), optional :: place, kind, format
   integer(I4P),                  intent(in), optional :: levels, points, order, firstlinetype
   real(R8P),                     intent(in), optional :: discrete(:), incremental(:)

   err = ''
   associate(cnt => panel%contour)
      cnt%on = .true.
      if (present(on)) cnt%on = on
      if (present(place)) cnt%place = place
      if (present(kind)) then
         select case (kind)
         case ('linear')      ; cnt%kind = CONTOUR_LINEAR
         case ('cubicspline') ; cnt%kind = CONTOUR_CUBIC
         case ('bspline')     ; cnt%kind = CONTOUR_BSPLINE
         case default
            err = 'foresight: set_contour: kind must be linear, cubicspline or bspline' ; return
         endselect
      endif
      if (present(levels)) then
         cnt%levels_kind = LEVELS_AUTO
         cnt%levels = levels
      endif
      if (present(discrete)) then
         cnt%levels_kind = LEVELS_DISCRETE
         cnt%list = discrete
         cnt%levels = size(discrete, kind=I4P)
      endif
      if (present(incremental)) then
         if (size(incremental) < 2) then
            err = 'foresight: set_contour: incremental needs start, step[, end]' ; return
         endif
         cnt%levels_kind = LEVELS_INCREMENTAL
         cnt%list = incremental(1:2)
         if (size(incremental) >= 3) cnt%levels = int((incremental(3) - incremental(1)) / incremental(2) + 1.0_R8P, I4P)
      endif
      if (present(points)) cnt%npoints = points
      if (present(order)) cnt%order = order
      if (present(firstlinetype)) cnt%firstlinetype = firstlinetype
      if (present(sorted)) cnt%sorted = sorted
      if (present(format)) cnt%format = format
      if (present(onecolor)) cnt%onecolor = onecolor
   endassociate
   endsubroutine panel_set_contour

   subroutine panel_set_dgrid3d(panel, err, on, rows, cols, mode, norm, scale, kdensity)
   !< Configure `dgrid3d` scattered-point gridding on `panel`.
   type(axes_object),             intent(inout)        :: panel
   character(len=:), allocatable, intent(out)          :: err
   logical,                       intent(in), optional :: on, kdensity
   integer(I4P),                  intent(in), optional :: rows, cols, norm
   character(len=*),              intent(in), optional :: mode
   real(R8P),                     intent(in), optional :: scale(2)

   err = ''
   associate(dg => panel%dgrid3d)
      dg%on = .true.
      if (present(on)) dg%on = on
      if (present(rows)) dg%rows = rows
      if (present(cols)) dg%cols = cols
      if (present(norm)) dg%norm = norm
      if (present(scale)) dg%scale = scale
      if (present(kdensity)) dg%kdensity = kdensity
      if (present(mode)) then
         select case (mode)
         case ('qnorm')   ; dg%mode = DGRID_QNORM
         case ('splines') ; dg%mode = DGRID_SPLINES
         case ('gauss')   ; dg%mode = DGRID_GAUSS
         case ('cauchy')  ; dg%mode = DGRID_CAUCHY
         case ('exp')     ; dg%mode = DGRID_EXP
         case ('box')     ; dg%mode = DGRID_BOX
         case ('hann')    ; dg%mode = DGRID_HANN
         case default
            err = 'foresight: set_dgrid3d: mode must be qnorm, splines, gauss, cauchy, exp, box or hann' ; return
         endselect
      endif
      if (dg%rows < 2_I4P .or. dg%cols < 2_I4P) err = 'foresight: set_dgrid3d: rows and cols must be at least 2'
   endassociate
   endsubroutine panel_set_dgrid3d

   subroutine panel_set_pm3d(panel, err, implicit, interpolate, corners2color, clip4in, at, order, border, clip, &
                             lighting, primary, specular, spec2)
   !< Configure `pm3d` surface shading options on `panel`.
   type(axes_object),             intent(inout)        :: panel
   character(len=:), allocatable, intent(out)          :: err
   logical,                       intent(in), optional :: implicit, clip4in, border, lighting
   integer(I4P),                  intent(in), optional :: interpolate(2)
   character(len=*),              intent(in), optional :: corners2color, at, order, clip
   real(R8P),                     intent(in), optional :: primary, specular, spec2

   err = ''
   associate(pm => panel%pm3d)
      if (present(clip)) then
         select case (clip)
         case ('z')   ; pm%clip4in = .false. ; pm%clip_z = .true.
         case ('1in') ; pm%clip4in = .false. ; pm%clip_z = .false.
         case ('4in') ; pm%clip4in = .true.  ; pm%clip_z = .false.
         case default
            err = 'foresight: set_pm3d: clip must be z, 1in or 4in' ; return
         endselect
      endif
      if (present(lighting)) then
         pm%strength = 0.0_R8P ; pm%spec = 0.0_R8P ; pm%spec2 = 0.0_R8P
         if (lighting) then ; pm%strength = 0.5_R8P ; pm%spec = 0.2_R8P ; endif
      endif
      if (present(primary)) pm%strength = min(1.0_R8P, max(0.0_R8P, primary))
      if (present(specular)) pm%spec = min(1.0_R8P, max(0.0_R8P, specular))
      if (present(spec2)) pm%spec2 = min(1.0_R8P, max(0.0_R8P, spec2))
      if ((present(primary) .or. present(specular) .or. present(spec2)) .and. pm%strength == 0.0_R8P) then
         err = 'foresight: set_pm3d: primary, specular and spec2 need lighting' ; return
      endif
      if (present(at)) then
         if (len(at) == 0 .or. len(at) > 6 .or. verify(at, 'bst') /= 0) then
            err = 'foresight: set_pm3d: at must combine b, s and t (6 letters at most)' ; return
         endif
         pm%at = at
      endif
      if (present(order)) then
         select case (order)
         case ('scansautomatic') ; pm%direction = 0_I4P
         case ('scansforward')   ; pm%direction = 1_I4P
         case ('scansbackward')  ; pm%direction = 2_I4P
         case ('depthorder')     ; pm%direction = 3_I4P
         case default
            err = 'foresight: set_pm3d: order must be scansautomatic, scansforward, scansbackward or depthorder' ; return
         endselect
      endif
      if (present(border)) then
         pm%border = border ; pm%border_color = 'black' ; pm%border_lw = 1.0_R8P
      endif
      if (present(implicit)) pm%implicit = implicit
      if (present(interpolate)) pm%interp = interpolate
      if (present(clip4in)) pm%clip4in = clip4in
      if (present(corners2color)) then
         select case (corners2color)
         case ('mean')    ; pm%corners = CORNERS_MEAN
         case ('geomean') ; pm%corners = CORNERS_GEOMEAN
         case ('harmean') ; pm%corners = CORNERS_HARMEAN
         case ('rms')     ; pm%corners = CORNERS_RMS
         case ('median')  ; pm%corners = CORNERS_MEDIAN
         case ('min')     ; pm%corners = CORNERS_MIN
         case ('max')     ; pm%corners = CORNERS_MAX
         case ('c1', 'c2', 'c3', 'c4')
            pm%corners = CORNERS_C1 + iachar(corners2color(2:2)) - iachar('1')
         case default
            err = 'foresight: set_pm3d: corners2color must be mean, geomean, harmean, rms, median, min, max, '// &
                  'c1, c2, c3 or c4'
            return
         endselect
      endif
   endassociate
   endsubroutine panel_set_pm3d

   subroutine panel_set_spotlight(panel, err, rot_x, rot_z, color, phong, default)
   !< Configure `pm3d` spotlight parameters on `panel`.
   type(axes_object),             intent(inout)        :: panel
   character(len=:), allocatable, intent(out)          :: err
   real(R8P),                     intent(in), optional :: rot_x, rot_z, phong
   character(len=*),              intent(in), optional :: color
   logical,                       intent(in), optional :: default
   integer(I4P)                                        :: ios

   err = ''
   associate(pm => panel%pm3d)
      if (present(default)) then
         if (default) then
            pm%spot_rot = [50.0_R8P, 90.0_R8P]
            pm%spot_rgb = 16711748_I4P
            pm%spot_phong = 4.0_R8P
         endif
      endif
      if (present(rot_x)) pm%spot_rot(1) = rot_x
      if (present(rot_z)) pm%spot_rot(2) = rot_z
      if (present(phong)) pm%spot_phong = abs(phong)
      if (present(color)) then
         ios = 1_I4P
         if (len(color) == 7) then
            if (color(1:1) == '#') read(color(2:7), '(Z6)', iostat=ios) pm%spot_rgb
         endif
         if (ios /= 0_I4P) err = 'foresight: set_spotlight: color must be #rrggbb, not "'//color//'"'
      endif
   endassociate
   endsubroutine panel_set_spotlight

   subroutine panel_set_contourfill(panel, levels, ztics, cbtics, firstlinetype, palette)
   !< Configure `contourfill` slice settings on `panel`.
   type(axes_object), intent(inout)        :: panel
   integer(I4P),      intent(in), optional :: levels, firstlinetype
   logical,           intent(in), optional :: ztics, cbtics, palette

   if (present(levels)) then
      panel%cfill_mode = 0_I4P
      panel%cfill_n = max(1_I4P, min(levels, 100_I4P))
   endif
   if (present(ztics)) then
      if (ztics) panel%cfill_mode = 1_I4P
   endif
   if (present(cbtics)) then
      if (cbtics) panel%cfill_mode = 2_I4P
   endif
   if (present(firstlinetype)) panel%cfill_lt = firstlinetype
   if (present(palette)) then
      if (palette) panel%cfill_lt = -1_I4P
   endif
   endsubroutine panel_set_contourfill

   subroutine panel_set_wall(panel, err, which, on, fc, fs, lw)
   !< Configure 3D grid walls on `panel`.
   type(axes_object),             intent(inout)        :: panel
   character(len=:), allocatable, intent(out)          :: err
   character(len=*),              intent(in), optional :: which, fc, fs
   logical,                       intent(in), optional :: on
   real(R8P),                     intent(in), optional :: lw
   character(len=2), parameter                         :: NAMES(5) = ['y0', 'x0', 'y1', 'x1', 'z0']
   logical                                             :: drawn
   integer(I4P)                                        :: w, k

   err = ''
   drawn = .true.
   if (present(on)) drawn = on
   if (.not. present(which)) then
      if (.not. drawn) then
         panel%wall_on = .false.
         return
      endif
      if (.not. allocated(panel%walls)) allocate(panel%walls(5))
      do k = 1_I4P, 5_I4P
         if (k == 3_I4P .or. k == 4_I4P) cycle
         call wall_polygon(k, fc, fs, lw, panel%walls(k), err)
         if (len(err) > 0) return
         panel%wall_on(k) = .true.
      enddo
      return
   endif
   do w = 5_I4P, 1_I4P, -1_I4P
      if (NAMES(w) == which) exit
   enddo
   if (w == 0_I4P) then
      err = 'foresight: set_wall: which must be y0, x0, y1, x1 or z0, not "'//which//'"' ; return
   endif
   if (.not. drawn) then
      panel%wall_on(w) = .false. ; return
   endif
   if (.not. allocated(panel%walls)) allocate(panel%walls(5))
   call wall_polygon(w, fc, fs, lw, panel%walls(w), err)
   if (len(err) > 0) return
   panel%wall_on(w) = .true.
   endsubroutine panel_set_wall

   subroutine panel_set_boxdepth(panel, err, depth, square)
   !< Configure 3D box depth along y on `panel`.
   type(axes_object),             intent(inout)        :: panel
   character(len=:), allocatable, intent(out)          :: err
   real(R8P),                     intent(in), optional :: depth
   logical,                       intent(in), optional :: square

   err = ''
   panel%boxdepth = 0.0_R8P
   if (present(depth)) then
      if (depth < 0.0_R8P) then
         err = 'foresight: set_boxdepth: the depth must not be negative' ; return
      endif
      panel%boxdepth = depth
   endif
   if (present(square)) then
      if (square) panel%boxdepth = -1.0_R8P
   endif
   endsubroutine panel_set_boxdepth

   subroutine panel_set_view(panel, err, map, rot_x, rot_z, scale, zscale, map_scale, equal, azimuth, projection)
   !< Configure 3D view angles, scale, and projections on `panel`.
   type(axes_object),             intent(inout)        :: panel
   character(len=:), allocatable, intent(out)          :: err
   logical,                       intent(in), optional :: map
   real(R8P),                     intent(in), optional :: rot_x, rot_z, scale, zscale, map_scale, azimuth
   integer(I4P),                  intent(in), optional :: equal
   character(len=*),              intent(in), optional :: projection

   err = ''
   associate(view => panel%view3d)
      if (present(map)) then
         view%map = map
         view%projection = 0_I4P
      endif
      if (present(rot_x) .or. present(rot_z)) view%projection = 0_I4P
      if (present(rot_x)) view%rot_x = rot_x
      if (present(rot_z)) view%rot_z = rot_z
      if (present(scale)) view%scale = scale
      if (present(zscale)) view%zscale = zscale
      if (present(map_scale)) view%map_scale = map_scale
      if (present(equal)) view%equal = equal
      if (present(azimuth)) view%azimuth = azimuth
      if (present(projection)) then
         select case (projection)
         case ('xy')
            view%map = .true. ; view%projection = 0_I4P ; view%azimuth = 0.0_R8P
         case ('xz', 'yz')
            view%map = .false.
            view%projection = merge(1_I4P, 2_I4P, projection == 'xz')
            view%rot_x = merge(270.0_R8P, 90.0_R8P, view%projection == 1_I4P)
            view%rot_z = merge(0.0_R8P, 90.0_R8P, view%projection == 1_I4P)
            view%scale = 1.0_R8P
            view%azimuth = -90.0_R8P
            view%xyplane_at = .false.
            view%ticslevel = 0.0_R8P
            panel%zaxis%tics%justify = 'center'
         case default
            err = 'foresight: set_view: projection must be xy, xz or yz'
         endselect
      endif
   endassociate
   endsubroutine panel_set_view

   subroutine panel_set_hidden3d(panel, on, offset)
   !< Configure `hidden3d` settings on `panel`.
   type(axes_object), intent(inout)        :: panel
   logical,           intent(in), optional :: on
   integer(I4P),      intent(in), optional :: offset

   panel%view3d%hidden3d = .true.
   if (present(on)) panel%view3d%hidden3d = on
   if (present(offset)) panel%view3d%hidden_offset = offset
   endsubroutine panel_set_hidden3d

   subroutine panel_set_xyplane(panel, at, relative)
   !< Configure 3D base plane position on `panel`.
   type(axes_object), intent(inout)        :: panel
   real(R8P),         intent(in), optional :: at, relative

   if (present(at)) then
      panel%view3d%xyplane_at = .true.
      panel%view3d%xyplane_z = at
   endif
   if (present(relative)) then
      panel%view3d%xyplane_at = .false.
      panel%view3d%ticslevel = relative
   endif
   endsubroutine panel_set_xyplane
endmodule foresight_figure_options
