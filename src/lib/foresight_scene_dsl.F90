!< foresight_scene_dsl, declarative `scene { ... }` 3D rendering DSL parser and runner.
module foresight_scene_dsl
!< foresight_scene_dsl, declarative `scene { ... }` 3D rendering DSL parser and runner.
!<
!< Parses and executes declarative `scene { ... }` blocks from `.gp` scripts (`foresight_script`), batch orbits
!< (`foresight_batch`, `foresight_cli`, `foresight_mpi_cli`), or standalone Fortran (`run_scene_dsl` / `build_scene_dsl`).
!< Extracted from `foresight_render3d` to keep every library module focused and well under the 3,500 LOC cap.
use foresight_glyphs, only : mesh_sample_glyphs
use foresight_io_vtk, only : is_unstructured_vtk, is_vtk_file, read_vtk, read_vtk_unstructured
use foresight_isosurface, only : isosurface_object
use foresight_lic, only : surface_aero_loads_t, surface_cp_cf, surface_to_indexed, trace_surface_streamlines
use foresight_mesh, only : mesh_object
use foresight_mesh_fields, only : field_expression, slice_field, slice_oblique_field
use foresight_mesh_slice, only : mesh_oblique_plane, mesh_plane
use foresight_mesh_xh5f, only : xh5f_object
use foresight_optical, only : bos_background_pattern, bos_from_deflections, interferogram_filter, schlieren_filter
use foresight_optical_ray, only : optical_ray_result, optical_ray_spec, optical_raytrace_volume
use foresight_png, only : png_write
use foresight_render3d, only : build_palette_lut, parse_hex_rgb, scene3d_object, transfer_function_object
use foresight_render3d_grid, only : scene3d_grid_object
use foresight_streamlines, only : mesh_streamlines_3d, streamline3d_set, streamlines_to_tubes, &
                                  trace_unstructured_streamlines_3d
use foresight_surface, only : surface_object
use foresight_unstructured, only : unstructured_mesh_object
use foresight_unstructured_ops, only : slice_oblique_unstructured, slice_unstructured
use foresight_volume, only : volume_object
use penf, only : I4P, R4P, R8P

implicit none
private
public :: build_scene_dsl
public :: build_scene_grid_dsl
public :: run_scene_dsl
public :: run_scene_grid_dsl

contains
   subroutine run_scene_dsl(body, iostat, iomsg)
   !< Execute a declarative `scene { ... }` block (or its inner body) and save the rendered output(s).
   character(len=*),              intent(in)  :: body   !< Full `scene { ... }` or inner statements.
   integer(I4P),                  intent(out) :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg  !< Error message.
   type(scene3d_object)                       :: sc
   character(len=:), allocatable              :: out_file

   call build_scene_dsl(body, sc, out_file, iostat, iomsg, render_output=.true.)
   call sc%free()
   endsubroutine run_scene_dsl

   subroutine run_scene_grid_dsl(body, iostat, iomsg)
   !< Execute a declarative `scene_grid { ... }` multi-view 3D plate block and save its output(s).
   character(len=*),              intent(in)  :: body
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   type(scene3d_grid_object)                  :: sg
   character(len=:), allocatable              :: out_file

   call build_scene_grid_dsl(body, sg, out_file, iostat, iomsg, render_output=.true.)
   call sg%free()
   endsubroutine run_scene_grid_dsl

   subroutine build_scene_grid_dsl(body, sg, out_file, iostat, iomsg, render_output)
   !< Parse a declarative `scene_grid { ... }` block into `sg`, optionally saving on `output` directives.
   character(len=*),              intent(in)           :: body
   type(scene3d_grid_object),     intent(out)          :: sg
   character(len=:), allocatable, intent(out)          :: out_file
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   logical,                       intent(in), optional :: render_output
   character(len=:), allocatable                       :: inner, header, pbody, line, words(:), kw
   character(len=:), allocatable                       :: bg_s, title_s, bcol_s, lbl, lcor, pal, cpos_str, col, p_out
   integer(I4P)                                        :: p0, p1, pos, nlen, nw, i, rows, cols, w, h, gap
   integer(I4P)                                        :: pr, pc, b_start, b_end, depth, k
   real(R8P)                                           :: clim(2), lfrac, thick
   logical                                             :: do_render, init_done, sync_cam, show_bd, has_vert, vert_cb
   logical                                             :: has_pill, pill_opt, has_bg, has_bcol
   character(len=1)                                    :: q, ch
   type(scene3d_object)                                :: psc

   iostat = 0_I4P ; iomsg = '' ; out_file = ''
   do_render = .false. ; if (present(render_output)) do_render = render_output
   rows = 1_I4P ; cols = 1_I4P ; w = 1280_I4P ; h = 720_I4P ; gap = 4_I4P
   bg_s = '#ffffff' ; title_s = '' ; bcol_s = ''
   has_bg = .false. ; has_bcol = .false. ; sync_cam = .true. ; show_bd = .true. ; init_done = .false.

   p0 = index(body, '{')
   p1 = index(body, '}', back=.true.)
   if (p0 > 0_I4P .and. p1 > p0) then
      inner = body(p0 + 1_I4P:p1 - 1_I4P)
   else
      inner = body
   endif

   nlen = len(inner) ; pos = 1_I4P
   do while (pos <= nlen)
      call next_dsl_line(inner, pos, line)
      if (len_trim(line) == 0) cycle
      call split_dsl_words(line, words, nw)
      if (nw < 1_I4P) cycle
      kw = lower_str(words(1))

      if (kw == 'panel') then
         if (.not. init_done) then
            call init_grid_now()
         endif
         ! Locate opening `{` either at end of this line or immediately after in `inner`
         b_start = index(line, '{')
         if (b_start > 0_I4P) then
            header = trim(adjustl(line(1:b_start - 1_I4P)))
            ! Back up `pos` to point just past `{` in `inner`
            k = pos - 1_I4P
            do while (k >= 1_I4P)
               if (inner(k:k) == '{') exit
               k = k - 1_I4P
            enddo
            b_start = k + 1_I4P
         else
            header = trim(line)
            k = pos
            do while (k <= nlen)
               if (inner(k:k) == '{') exit
               k = k + 1_I4P
            enddo
            if (k > nlen) then
               iostat = 1_I4P ; iomsg = 'scene_grid: panel missing "{" block' ; return
            endif
            b_start = k + 1_I4P
         endif
         ! Scan balanced `{ ... }` for this panel
         depth = 1_I4P ; q = ' ' ; b_end = nlen
         do k = b_start, nlen
            ch = inner(k:k)
            if (q /= ' ') then
               if (ch == q) q = ' '
            else
               if (ch == '"' .or. ch == "'") then
                  q = ch
               elseif (ch == '{') then
                  depth = depth + 1_I4P
               elseif (ch == '}') then
                  depth = depth - 1_I4P
                  if (depth == 0_I4P) then
                     b_end = k - 1_I4P
                     pos = k + 1_I4P
                     exit
                  endif
               endif
            endif
         enddo
         if (depth /= 0_I4P) then
            iostat = 1_I4P ; iomsg = 'scene_grid: unclosed panel "{"' ; return
         endif
         pbody = inner(b_start:b_end)
         call split_dsl_words(header, words, nw)
         if (nw < 3_I4P) then
            iostat = 1_I4P ; iomsg = 'scene_grid: panel expects ROW COL [label TEXT] { ... }' ; return
         endif
         pr = nint(parse_num(words(2), iostat, iomsg), I4P) ; if (iostat /= 0_I4P) return
         pc = nint(parse_num(words(3), iostat, iomsg), I4P) ; if (iostat /= 0_I4P) return
         lbl = '' ; lcor = 'top-left'
         i = 4_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('label', 'title') ; lbl  = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('corner')         ; lcor = lower_str(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case default            ; i = i + 1_I4P
            endselect
         enddo
         call build_scene_dsl(pbody, psc, p_out, iostat, iomsg, render_output=.false.)
         if (iostat /= 0_I4P) return
         if (pr > sg%rows .or. pc > sg%cols) then
            iostat = 1_I4P ; iomsg = 'scene_grid: panel index exceeds declared rows/cols' ; call psc%free() ; return
         endif
         call sg%set_panel(pr, pc, psc, label=lbl, label_corner=lcor)
         call psc%free()
         cycle
      endif

      select case (kw)
      case ('rows', 'cols', 'layout', 'grid')
         i = 1_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('rows')
               rows = max(1_I4P, nint(parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg), I4P))
               if (iostat /= 0_I4P) return ; i = i + 2_I4P
            case ('cols')
               cols = max(1_I4P, nint(parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg), I4P))
               if (iostat /= 0_I4P) return ; i = i + 2_I4P
            case ('layout', 'grid')
               if (i + 2_I4P <= nw) then
                  rows = max(1_I4P, nint(parse_num(words(i + 1_I4P), iostat, iomsg), I4P)) ; if (iostat /= 0_I4P) return
                  cols = max(1_I4P, nint(parse_num(words(i + 2_I4P), iostat, iomsg), I4P)) ; if (iostat /= 0_I4P) return
                  i = i + 3_I4P
               else
                  i = i + 1_I4P
               endif
            case default ; i = i + 1_I4P
            endselect
         enddo
      case ('size')
         if (nw < 3_I4P) then ; iostat = 1_I4P ; iomsg = 'scene_grid: size expects W H' ; return ; endif
         w = max(64_I4P, nint(parse_num(words(2), iostat, iomsg), I4P)) ; if (iostat /= 0_I4P) return
         h = max(64_I4P, nint(parse_num(words(3), iostat, iomsg), I4P)) ; if (iostat /= 0_I4P) return
         if (init_done) then ; sg%width = w ; sg%height = h ; endif
      case ('background', 'bg')
         if (nw >= 2_I4P) then
            bg_s = trim(words(2)) ; has_bg = .true.
            if (init_done) sg%background = parse_hex_rgb(bg_s)
         endif
      case ('border', 'border_color')
         if (nw >= 2_I4P) then
            if (lower_str(words(2)) == 'off' .or. lower_str(words(2)) == 'false') then
               show_bd = .false. ; if (init_done) sg%show_borders = .false.
            else
               bcol_s = trim(words(2)) ; has_bcol = .true.
               if (init_done) sg%border_rgb = parse_hex_rgb(bcol_s)
            endif
         endif
      case ('gap', 'gap_px')
         if (nw >= 2_I4P) then
            gap = max(0_I4P, nint(parse_num(words(2), iostat, iomsg), I4P)) ; if (iostat /= 0_I4P) return
            if (init_done) sg%gap_px = gap
         endif
      case ('sync_cameras', 'link_cameras')
         if (nw >= 2_I4P) then
            sync_cam = (lower_str(words(2)) == 'on' .or. lower_str(words(2)) == 'true' .or. lower_str(words(2)) == '1')
            if (init_done) sg%sync_cameras = sync_cam
         endif
      case ('title')
         if (nw >= 2_I4P) then
            title_s = trim(words(2))
            if (init_done) call sg%set_title(title_s)
         endif
      case ('colorbar')
         if (.not. init_done) call init_grid_now()
         if (nw >= 4_I4P) then
            pal = trim(words(2))
            clim(1) = parse_num(words(3), iostat, iomsg) ; if (iostat /= 0_I4P) return
            clim(2) = parse_num(words(4), iostat, iomsg) ; if (iostat /= 0_I4P) return
            lbl = '' ; cpos_str = 'right' ; col = '' ; has_vert = .false. ; vert_cb = .true.
            has_pill = .false. ; pill_opt = .true. ; lfrac = 0.34_R8P ; thick = 16.0_R8P
            i = 5_I4P
            if (i <= nw) then
               if (lower_str(words(i)) /= 'position' .and. lower_str(words(i)) /= 'pos' .and. &
                   lower_str(words(i)) /= 'vertical' .and. lower_str(words(i)) /= 'horizontal' .and. &
                   lower_str(words(i)) /= 'label' .and. lower_str(words(i)) /= 'color') then
                  lbl = trim(words(i)) ; i = i + 1_I4P
               endif
            endif
            do while (i <= nw)
               select case (lower_str(words(i)))
               case ('label')         ; lbl = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
               case ('position', 'pos') ; cpos_str = lower_str(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
               case ('color')         ; col = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
               case ('vertical')
                  has_vert = .true.
                  if (i + 1_I4P <= nw .and. (lower_str(words(min(i + 1_I4P, nw))) == 'off' .or. &
                                             lower_str(words(min(i + 1_I4P, nw))) == 'false')) then
                     vert_cb = .false. ; i = i + 2_I4P
                  elseif (i + 1_I4P <= nw .and. (lower_str(words(min(i + 1_I4P, nw))) == 'on' .or. &
                                                 lower_str(words(min(i + 1_I4P, nw))) == 'true')) then
                     vert_cb = .true. ; i = i + 2_I4P
                  else
                     vert_cb = .true. ; i = i + 1_I4P
                  endif
               case ('horizontal')    ; has_vert = .true. ; vert_cb = .false. ; i = i + 1_I4P
               case ('pill')
                  has_pill = .true.
                  pill_opt = (lower_str(words(min(i + 1_I4P, nw))) /= 'off' .and. &
                              lower_str(words(min(i + 1_I4P, nw))) /= 'false')
                  i = i + 2_I4P
               case ('length')
                  lfrac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 2_I4P
               case ('thickness')
                  thick = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 2_I4P
               case default ; i = i + 1_I4P
               endselect
            enddo
            if (has_vert .and. has_pill) then
               call sg%add_shared_colorbar(pal, clim, label=lbl, position=cpos_str, vertical=vert_cb, color=col, &
                                           length_frac=lfrac, thickness_px=thick, pill=pill_opt)
            elseif (has_vert) then
               call sg%add_shared_colorbar(pal, clim, label=lbl, position=cpos_str, vertical=vert_cb, color=col, &
                                           length_frac=lfrac, thickness_px=thick)
            else
               call sg%add_shared_colorbar(pal, clim, label=lbl, position=cpos_str, color=col, &
                                           length_frac=lfrac, thickness_px=thick)
            endif
         endif
      case ('output', 'save')
         if (.not. init_done) call init_grid_now()
         if (nw < 2_I4P) then ; iostat = 1_I4P ; iomsg = 'scene_grid: output expects filename' ; return ; endif
         out_file = trim(words(2))
         if (do_render) then
            call sg%save(out_file, iostat, iomsg)
            if (iostat /= 0_I4P) return
         endif
      case default
         iostat = 1_I4P ; iomsg = 'scene_grid: unknown directive "'//trim(words(1))//'"' ; return
      endselect
   enddo
   if (.not. init_done) call init_grid_now()

   contains
      subroutine init_grid_now()
      if (has_bcol) then
         call sg%init(rows, cols, width=w, height=h, background=bg_s, title=title_s, gap_px=gap, &
                      border_color=bcol_s, show_borders=show_bd, sync_cameras=sync_cam)
      else
         call sg%init(rows, cols, width=w, height=h, background=bg_s, title=title_s, gap_px=gap, &
                      show_borders=show_bd, sync_cameras=sync_cam)
      endif
      init_done = .true.
      endsubroutine init_grid_now
   endsubroutine build_scene_grid_dsl

   subroutine build_scene_dsl(body, sc, out_file, iostat, iomsg, render_output)
   !< Parse a declarative `scene { ... }` block into `sc`, optionally saving on `output` directives.
   character(len=*),              intent(in)           :: body          !< Full `scene { ... }` or inner statements.
   type(scene3d_object),          intent(out)          :: sc            !< Populated 3D scene.
   character(len=:), allocatable, intent(out)          :: out_file      !< Last `output` filename (empty if none).
   integer(I4P),                  intent(out)          :: iostat        !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg         !< Error message.
   logical,                       intent(in), optional :: render_output !< Save on `output` directive (default `.false.`).
   character(len=:), allocatable              :: inner, line, words(:), kw
   integer(I4P)                               :: p0, p1, pos, nlen, nw, i, w, h, ax
   real(R8P)                                  :: cpos(3), cfoc(3), cup(3), fov, oscale, lvl, spos, orig(3), norm(3)
   real(R8P)                                  :: amb, dif, spc, shi, opac, clim(2), rad, str, lfrac, thick, ewid
   logical                                    :: ortho, has_clim, has_col, has_pal, has_cfield, rendered, do_render
   logical                                    :: has_vert, vert_cb, pill_opt, has_pill, do_edges
   character(len=:), allocatable              :: path, fexpr, cexpr, pal, col, lbl, cpos_str, ecol
   type(surface_object)                       :: surf
   type(isosurface_object)                    :: iso
   type(mesh_object)                          :: mesh
   type(unstructured_mesh_object)             :: umesh
   type(mesh_plane)                           :: mpl
   type(mesh_oblique_plane)                   :: opl
   type(volume_object)                        :: dvol
   type(transfer_function_object)             :: dtf
   real(R8P)                                  :: vsp, vcut_ang, vsmp, vmlo(3), vmhi(3), vgmax
   real(R8P)                                  :: vrng(2), vsh_str, vscat_g, kl_dir(3), vg_op, vg_sc
   integer(I4P)                               :: vamr
   logical                                    :: vcut, viris, vfp32, vhas_rng, vshad, vdo_shade

   iostat = 0_I4P
   iomsg = ''
   out_file = ''
   do_render = .false.
   if (present(render_output)) do_render = render_output
   call sc%init()
   cpos = sc%camera%position ; cfoc = sc%camera%focal ; cup = sc%camera%up
   fov = sc%camera%fov_deg ; ortho = .false. ; oscale = 0.0_R8P
   rendered = .false.

   ! Strip optional outer `scene { ... }`
   p0 = index(body, '{')
   p1 = index(body, '}', back=.true.)
   if (p0 > 0_I4P .and. p1 > p0) then
      inner = body(p0 + 1_I4P:p1 - 1_I4P)
   else
      inner = body
   endif

   nlen = len(inner)
   pos = 1_I4P
   do while (pos <= nlen)
      call next_dsl_line(inner, pos, line)
      if (len_trim(line) == 0) cycle
      call split_dsl_words(line, words, nw)
      if (nw < 1_I4P) cycle
      kw = lower_str(words(1))

      select case (kw)
      case ('size')
         if (nw < 3_I4P) then
            iostat = 1_I4P ; iomsg = 'scene: size expects W H' ; return
         endif
         w = nint(parse_num(words(2), iostat, iomsg), I4P) ; if (iostat /= 0_I4P) return
         h = nint(parse_num(words(3), iostat, iomsg), I4P) ; if (iostat /= 0_I4P) return
         sc%width = max(w, 1_I4P) ; sc%height = max(h, 1_I4P)

      case ('background', 'bg')
         if (nw < 2_I4P) then
            iostat = 1_I4P ; iomsg = 'scene: background expects a color' ; return
         endif
         sc%background = parse_hex_rgb(words(2))

      case ('ssao')
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('on', 'true', '1')  ; sc%ssao = .true.  ; i = i + 1_I4P
            case ('off', 'false', '0'); sc%ssao = .false. ; i = i + 1_I4P
            case ('radius')
               rad = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               sc%ssao_radius = real(max(rad, 0.0_R8P), R4P) ; i = i + 2_I4P
            case ('strength')
               str = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               sc%ssao_strength = real(min(max(str, 0.0_R8P), 1.0_R8P), R4P) ; i = i + 2_I4P
            case default ; i = i + 1_I4P
            endselect
         enddo

      case ('ssaa')
         if (nw >= 2_I4P) sc%ssaa = (lower_str(words(2)) == 'on' .or. lower_str(words(2)) == 'true')

      case ('clip', 'clip_plane')
         if (nw >= 2_I4P) then
            if (lower_str(words(2)) == 'off' .or. lower_str(words(2)) == 'false' .or. lower_str(words(2)) == 'clear') then
               call sc%clear_clip_plane()
            else
               orig = 0.0_R8P ; norm = [1.0_R8P, 0.0_R8P, 0.0_R8P]
               i = 2_I4P
               do while (i <= nw)
                  select case (lower_str(words(i)))
                  case ('origin', 'pos', 'at')
                     call parse_vec3(words, i + 1_I4P, nw, orig, iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 4_I4P
                  case ('normal', 'dir')
                     call parse_vec3(words, i + 1_I4P, nw, norm, iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 4_I4P
                  case default ; i = i + 1_I4P
                  endselect
               enddo
               call sc%set_clip_plane(origin=orig, normal=norm)
            endif
         endif

      case ('key_light', 'light')
         if (nw >= 2_I4P) then
            if (lower_str(words(2)) == 'reset' .or. lower_str(words(2)) == 'default') then
               call sc%set_key_light(reset=.true.)
            elseif (nw >= 4_I4P) then
               kl_dir(1) = parse_num(words(2), iostat, iomsg) ; if (iostat /= 0_I4P) return
               kl_dir(2) = parse_num(words(3), iostat, iomsg) ; if (iostat /= 0_I4P) return
               kl_dir(3) = parse_num(words(4), iostat, iomsg) ; if (iostat /= 0_I4P) return
               call sc%set_key_light(dir=kl_dir)
            else
               iostat = 1_I4P ; iomsg = 'scene: key_light expects X Y Z or reset' ; return
            endif
         endif

      case ('shadows', 'shadow')
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('on', 'true', '1')   ; sc%shadows = .true.  ; i = i + 1_I4P
            case ('off', 'false', '0') ; sc%shadows = .false. ; i = i + 1_I4P
            case ('size', 'res', 'resolution')
               w = nint(parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg), I4P) ; if (iostat /= 0_I4P) return
               call sc%set_shadows(size=w) ; i = i + 2_I4P
            case ('bias')
               rad = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               call sc%set_shadows(bias=rad) ; i = i + 2_I4P
            case ('strength')
               str = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               call sc%set_shadows(strength=str) ; i = i + 2_I4P
            case default ; i = i + 1_I4P
            endselect
         enddo

      case ('axes', 'axes_box')
         sc%axes_box%active = .true.
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('on', 'true', '1')   ; sc%axes_box%active = .true.  ; i = i + 1_I4P
            case ('off', 'false', '0') ; sc%axes_box%active = .false. ; i = i + 1_I4P
            case ('xlabel') ; sc%axes_box%xlabel = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('ylabel') ; sc%axes_box%ylabel = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('zlabel') ; sc%axes_box%zlabel = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('color')  ; sc%axes_box%color  = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('font', 'fontsize')
               rad = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               sc%axes_box%font_size = max(rad, 8.0_R8P) ; i = i + 2_I4P
            case ('ticks')
               sc%axes_box%ticks = (lower_str(words(min(i + 1_I4P, nw))) /= 'off' .and. &
                                    lower_str(words(min(i + 1_I4P, nw))) /= 'false')
               i = i + 2_I4P
            case ('bounds')
               call parse_vec3(words, i + 1_I4P, nw, vmlo, iostat, iomsg) ; if (iostat /= 0_I4P) return
               call parse_vec3(words, i + 4_I4P, nw, vmhi, iostat, iomsg) ; if (iostat /= 0_I4P) return
               call sc%set_axes_box(on=sc%axes_box%active, bmin=vmlo, bmax=vmhi)
               i = i + 7_I4P
            case default ; i = i + 1_I4P
            endselect
         enddo

      case ('triad')
         sc%triad%active = .true.
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('on', 'true', '1')   ; sc%triad%active = .true.  ; i = i + 1_I4P
            case ('off', 'false', '0') ; sc%triad%active = .false. ; i = i + 1_I4P
            case ('corner', 'at') ; sc%triad%corner = trim(lower_str(words(min(i + 1_I4P, nw)))) ; i = i + 2_I4P
            case ('size')
               rad = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               sc%triad%size_px = max(rad, 16.0_R8P) ; i = i + 2_I4P
            case default ; i = i + 1_I4P
            endselect
         enddo

      case ('scalebar', 'scale_bar')
         sc%scalebar%active = .true.
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('on', 'true', '1')   ; sc%scalebar%active = .true.  ; i = i + 1_I4P
            case ('off', 'false', '0') ; sc%scalebar%active = .false. ; i = i + 1_I4P
            case ('length', 'len')
               rad = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               sc%scalebar%length = max(rad, 0.0_R8P) ; i = i + 2_I4P
            case ('unit')   ; sc%scalebar%unit   = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('corner', 'at') ; sc%scalebar%corner = trim(lower_str(words(min(i + 1_I4P, nw)))) ; i = i + 2_I4P
            case ('color')  ; sc%scalebar%color  = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case default ; i = i + 1_I4P
            endselect
         enddo

      case ('title')
         if (nw < 2_I4P) then
            iostat = 1_I4P ; iomsg = 'scene: title expects text or off' ; return
         endif
         if (lower_str(words(2)) == 'off' .or. lower_str(words(2)) == 'false') then
            call sc%set_title(on=.false.)
         else
            lbl = trim(words(2)) ; cpos_str = 'top-center' ; col = '' ; rad = 18.0_R8P
            pill_opt = .true. ; has_pill = .false.
            i = 3_I4P
            do while (i <= nw)
               select case (lower_str(words(i)))
               case ('corner', 'at', 'position', 'pos')
                  cpos_str = trim(lower_str(words(min(i + 1_I4P, nw)))) ; i = i + 2_I4P
               case ('color') ; col = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
               case ('font', 'fontsize', 'size')
                  rad = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 2_I4P
               case ('pill')
                  pill_opt = (lower_str(words(min(i + 1_I4P, nw))) /= 'off' .and. &
                              lower_str(words(min(i + 1_I4P, nw))) /= 'false')
                  has_pill = .true. ; i = i + 2_I4P
               case default ; i = i + 1_I4P
               endselect
            enddo
            if (has_pill) then
               call sc%set_title(text=lbl, corner=cpos_str, color=col, font_size=rad, pill=pill_opt)
            else
               call sc%set_title(text=lbl, corner=cpos_str, color=col, font_size=rad)
            endif
         endif

      case ('timestamp', 'time_stamp')
         if (nw < 2_I4P) then
            iostat = 1_I4P ; iomsg = 'scene: timestamp expects text or off' ; return
         endif
         if (lower_str(words(2)) == 'off' .or. lower_str(words(2)) == 'false') then
            call sc%set_timestamp(on=.false.)
         else
            lbl = trim(words(2)) ; cpos_str = 'top-right' ; col = '' ; rad = 13.0_R8P
            pill_opt = .true. ; has_pill = .false.
            i = 3_I4P
            do while (i <= nw)
               select case (lower_str(words(i)))
               case ('corner', 'at', 'position', 'pos')
                  cpos_str = trim(lower_str(words(min(i + 1_I4P, nw)))) ; i = i + 2_I4P
               case ('color') ; col = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
               case ('font', 'fontsize', 'size')
                  rad = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 2_I4P
               case ('pill')
                  pill_opt = (lower_str(words(min(i + 1_I4P, nw))) /= 'off' .and. &
                              lower_str(words(min(i + 1_I4P, nw))) /= 'false')
                  has_pill = .true. ; i = i + 2_I4P
               case default ; i = i + 1_I4P
               endselect
            enddo
            if (has_pill) then
               call sc%set_timestamp(text=lbl, corner=cpos_str, color=col, font_size=rad, pill=pill_opt)
            else
               call sc%set_timestamp(text=lbl, corner=cpos_str, color=col, font_size=rad)
            endif
         endif

      case ('colorbar', 'cbar')
         pal = 'viridis' ; clim = [0.0_R8P, 1.0_R8P] ; lbl = '' ; cpos_str = 'right' ; col = ''
         rad = 12.0_R8P ; lfrac = 0.34_R8P ; thick = 16.0_R8P
         has_vert = .false. ; vert_cb = .true. ; pill_opt = .true.
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('clear', 'off') ; call sc%clear_colorbars() ; i = nw + 1_I4P
            case ('palette', 'pal') ; pal = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('clim', 'range')
               clim(1) = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               clim(2) = parse_num(words(min(i + 2_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               i = i + 3_I4P
            case ('label', 'title') ; lbl = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('position', 'pos', 'corner', 'at')
               cpos_str = trim(lower_str(words(min(i + 1_I4P, nw)))) ; i = i + 2_I4P
            case ('vertical')   ; vert_cb = .true.  ; has_vert = .true. ; i = i + 1_I4P
            case ('horizontal') ; vert_cb = .false. ; has_vert = .true. ; i = i + 1_I4P
            case ('color')      ; col = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('font', 'fontsize')
               rad = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 2_I4P
            case ('length', 'len')
               lfrac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 2_I4P
            case ('thickness', 'width')
               thick = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 2_I4P
            case ('pill')
               pill_opt = (lower_str(words(min(i + 1_I4P, nw))) /= 'off' .and. &
                           lower_str(words(min(i + 1_I4P, nw))) /= 'false') ; i = i + 2_I4P
            case default ; i = i + 1_I4P
            endselect
         enddo
         if (nw >= 2_I4P .and. lower_str(words(2)) /= 'clear' .and. lower_str(words(2)) /= 'off') then
            if (has_vert) then
               call sc%add_colorbar(palette=pal, clim=clim, label=lbl, position=cpos_str, vertical=vert_cb, &
                                    color=col, font_size=rad, length_frac=lfrac, thickness_px=thick, pill=pill_opt)
            else
               call sc%add_colorbar(palette=pal, clim=clim, label=lbl, position=cpos_str, &
                                    color=col, font_size=rad, length_frac=lfrac, thickness_px=thick, pill=pill_opt)
            endif
         endif

      case ('camera')
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('pos', 'position')
               call parse_vec3(words, i + 1_I4P, nw, cpos, iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 4_I4P
            case ('focal', 'target', 'at')
               call parse_vec3(words, i + 1_I4P, nw, cfoc, iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 4_I4P
            case ('up')
               call parse_vec3(words, i + 1_I4P, nw, cup, iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 4_I4P
            case ('fov')
               fov = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 2_I4P
            case ('ortho', 'orthographic')
               ortho = .true. ; i = i + 1_I4P
               if (i <= nw) then
                  if (is_numeric_word(words(i))) then
                     oscale = parse_num(words(i), iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 1_I4P
                  endif
               endif
            case default ; i = i + 1_I4P
            endselect
         enddo
         call sc%set_camera(cpos, cfoc, up=cup, fov_deg=fov, orthographic=ortho, ortho_scale=oscale)

      case ('surface', 'stl')
         if (nw < 2_I4P) then
            iostat = 1_I4P ; iomsg = 'scene: surface expects STL path' ; return
         endif
         path = trim(words(2))
         col = '#5a5a5a' ; amb = 0.28_R8P ; dif = 0.68_R8P ; spc = 0.35_R8P ; shi = 32.0_R8P ; opac = 1.0_R8P
         do_edges = .false. ; ecol = '#14141a' ; ewid = 1.0_R8P
         i = 3_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('color')            ; col = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('ambient')          ; amb = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('diffuse')          ; dif = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('specular')         ; spc = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('shininess')        ; shi = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('opacity', 'alpha') ; opac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('edges')
               do_edges = .true. ; i = i + 1_I4P
               if (i <= nw) then
                  if (lower_str(words(i)) == 'on' .or. lower_str(words(i)) == 'true') then
                     do_edges = .true. ; i = i + 1_I4P
                  elseif (lower_str(words(i)) == 'off' .or. lower_str(words(i)) == 'false') then
                     do_edges = .false. ; i = i + 1_I4P
                  endif
               endif
            case ('edge_color') ; ecol = trim(words(min(i + 1_I4P, nw))) ; do_edges = .true. ; i = i + 2_I4P
            case ('edge_width') ; ewid = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; do_edges = .true. ; i = i + 2_I4P
            case default ; i = i + 1_I4P
            endselect
            if (iostat /= 0_I4P) return
         enddo
         call surf%load(path, iostat, iomsg) ; if (iostat /= 0_I4P) return
         call sc%add_surface(surf, color=col, ambient=amb, diffuse=dif, specular=spc, shininess=shi, opacity=opac, &
                             edges=do_edges, edge_color=ecol, edge_width=ewid)

      case ('vtp')
         if (nw < 2_I4P) then
            iostat = 1_I4P ; iomsg = 'scene: vtp expects .vtp path' ; return
         endif
         path = trim(words(2))
         has_col = .false. ; has_pal = .false. ; has_clim = .false.
         col = '#4c78a8' ; pal = 'viridis' ; spc = 0.25_R8P ; opac = 1.0_R8P ; clim = [0.0_R8P, 1.0_R8P]
         do_edges = .false. ; ecol = '#14141a' ; ewid = 1.0_R8P
         i = 3_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('color')            ; col = trim(words(min(i + 1_I4P, nw))) ; has_col = .true. ; i = i + 2_I4P
            case ('palette')          ; pal = trim(words(min(i + 1_I4P, nw))) ; has_pal = .true. ; i = i + 2_I4P
            case ('specular')         ; spc = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('opacity', 'alpha') ; opac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('edges')
               do_edges = .true. ; i = i + 1_I4P
               if (i <= nw) then
                  if (lower_str(words(i)) == 'on' .or. lower_str(words(i)) == 'true') then
                     do_edges = .true. ; i = i + 1_I4P
                  elseif (lower_str(words(i)) == 'off' .or. lower_str(words(i)) == 'false') then
                     do_edges = .false. ; i = i + 1_I4P
                  endif
               endif
            case ('edge_color') ; ecol = trim(words(min(i + 1_I4P, nw))) ; do_edges = .true. ; i = i + 2_I4P
            case ('edge_width') ; ewid = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; do_edges = .true. ; i = i + 2_I4P
            case ('clim')
               clim(1) = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               clim(2) = parse_num(words(min(i + 2_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               has_clim = .true. ; i = i + 3_I4P
            case default ; i = i + 1_I4P
            endselect
            if (iostat /= 0_I4P) return
         enddo
         call iso%read_vtp(path, iostat, iomsg) ; if (iostat /= 0_I4P) return
         call add_iso_opt(sc, iso, has_col, col, has_pal, pal, has_clim, clim, spc, opac, do_edges, ecol, ewid)

      case ('isosurface', 'iso')
         path = '' ; fexpr = '' ; cexpr = '' ; lvl = 0.0_R8P
         has_col = .false. ; has_pal = .false. ; has_clim = .false. ; has_cfield = .false.
         col = '#4c78a8' ; pal = 'viridis' ; spc = 0.25_R8P ; opac = 1.0_R8P ; clim = [0.0_R8P, 1.0_R8P]
         do_edges = .false. ; ecol = '#14141a' ; ewid = 1.0_R8P
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('mesh')             ; path = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('field')            ; fexpr = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('level')            ; lvl = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('color_field')      ; cexpr = trim(words(min(i + 1_I4P, nw))) ; has_cfield = .true. ; i = i + 2_I4P
            case ('palette')          ; pal = trim(words(min(i + 1_I4P, nw))) ; has_pal = .true. ; i = i + 2_I4P
            case ('color')            ; col = trim(words(min(i + 1_I4P, nw))) ; has_col = .true. ; i = i + 2_I4P
            case ('specular')         ; spc = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('opacity', 'alpha') ; opac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('edges')
               do_edges = .true. ; i = i + 1_I4P
               if (i <= nw) then
                  if (lower_str(words(i)) == 'on' .or. lower_str(words(i)) == 'true') then
                     do_edges = .true. ; i = i + 1_I4P
                  elseif (lower_str(words(i)) == 'off' .or. lower_str(words(i)) == 'false') then
                     do_edges = .false. ; i = i + 1_I4P
                  endif
               endif
            case ('edge_color') ; ecol = trim(words(min(i + 1_I4P, nw))) ; do_edges = .true. ; i = i + 2_I4P
            case ('edge_width') ; ewid = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; do_edges = .true. ; i = i + 2_I4P
            case ('clim')
               clim(1) = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               clim(2) = parse_num(words(min(i + 2_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               has_clim = .true. ; i = i + 3_I4P
            case default ; i = i + 1_I4P
            endselect
            if (iostat /= 0_I4P) return
         enddo
         if (is_unstructured_vtk(path)) then
            call read_vtk_unstructured(path, umesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
            if (has_cfield) then
               call iso%extract_unstructured(umesh, fexpr, lvl, iostat, iomsg, color_expr=cexpr)
            else
               call iso%extract_unstructured(umesh, fexpr, lvl, iostat, iomsg)
            endif
         else
            call load_dsl_mesh(path, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
            if (has_cfield) then
               call iso%extract_mesh(mesh, fexpr, lvl, iostat, iomsg, color_expr=cexpr)
            else
               call iso%extract_mesh(mesh, fexpr, lvl, iostat, iomsg)
            endif
         endif
         if (iostat /= 0_I4P) return
         call add_iso_opt(sc, iso, has_col, col, has_pal, pal, has_clim, clim, spc, opac, do_edges, ecol, ewid)

      case ('boundary')
         path = '' ; fexpr = ''
         has_col = .false. ; has_pal = .false. ; has_clim = .false. ; has_cfield = .false.
         col = '#5a5a5a' ; pal = 'viridis' ; spc = 0.25_R8P ; opac = 1.0_R8P ; clim = [0.0_R8P, 1.0_R8P]
         do_edges = .false. ; ecol = '#14141a' ; ewid = 1.0_R8P
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('mesh')             ; path = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('field')            ; fexpr = trim(words(min(i + 1_I4P, nw))) ; has_cfield = .true. ; i = i + 2_I4P
            case ('palette')          ; pal = trim(words(min(i + 1_I4P, nw))) ; has_pal = .true. ; i = i + 2_I4P
            case ('color')            ; col = trim(words(min(i + 1_I4P, nw))) ; has_col = .true. ; i = i + 2_I4P
            case ('specular')         ; spc = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('opacity', 'alpha') ; opac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('edges')
               do_edges = .true. ; i = i + 1_I4P
               if (i <= nw) then
                  if (lower_str(words(i)) == 'on' .or. lower_str(words(i)) == 'true') then
                     do_edges = .true. ; i = i + 1_I4P
                  elseif (lower_str(words(i)) == 'off' .or. lower_str(words(i)) == 'false') then
                     do_edges = .false. ; i = i + 1_I4P
                  endif
               endif
            case ('edge_color') ; ecol = trim(words(min(i + 1_I4P, nw))) ; do_edges = .true. ; i = i + 2_I4P
            case ('edge_width') ; ewid = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; do_edges = .true. ; i = i + 2_I4P
            case ('clim')
               clim(1) = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               clim(2) = parse_num(words(min(i + 2_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               has_clim = .true. ; i = i + 3_I4P
            case default ; i = i + 1_I4P
            endselect
            if (iostat /= 0_I4P) return
         enddo
         if (len_trim(path) == 0) then
            iostat = 1_I4P ; iomsg = 'scene: boundary expects mesh path' ; return
         endif
         call read_vtk_unstructured(path, umesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
         if (has_cfield) then
            call iso%extract_boundary(umesh, iostat, iomsg, expr=fexpr)
         else
            call iso%extract_boundary(umesh, iostat, iomsg)
         endif
         if (iostat /= 0_I4P) return
         call add_iso_opt(sc, iso, has_col, col, has_pal, pal, has_clim, clim, spc, opac, do_edges, ecol, ewid)

      case ('slice')
         path = '' ; fexpr = '' ; ax = 3_I4P ; spos = 0.0_R8P ; pal = 'magma' ; has_clim = .false. ; opac = 1.0_R8P
         do_edges = .false. ; ecol = '#14141a' ; ewid = 1.0_R8P
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('mesh')    ; path = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('field')   ; fexpr = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('axis')
               select case (lower_str(words(min(i + 1_I4P, nw))))
               case ('x', '1') ; ax = 1_I4P
               case ('y', '2') ; ax = 2_I4P
               case default    ; ax = 3_I4P
               endselect
               i = i + 2_I4P
            case ('pos', 'at')        ; spos = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('palette')          ; pal = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('opacity', 'alpha') ; opac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('edges')            ; do_edges = .true. ; i = i + 1_I4P
            case ('edge_color')       ; ecol = trim(words(min(i + 1_I4P, nw))) ; do_edges = .true. ; i = i + 2_I4P
            case ('edge_width')
               ewid = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; do_edges = .true. ; i = i + 2_I4P
            case ('clim')
               clim(1) = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               clim(2) = parse_num(words(min(i + 2_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               has_clim = .true. ; i = i + 3_I4P
            case default ; i = i + 1_I4P
            endselect
            if (iostat /= 0_I4P) return
         enddo
         if (is_unstructured_vtk(path)) then
            call read_vtk_unstructured(path, umesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
            call slice_unstructured(umesh, fexpr, mpl, normal=ax, position=spos, iostat=iostat, iomsg=iomsg)
         else
            call load_dsl_mesh(path, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
            call slice_field(mesh, fexpr, mpl, normal=ax, position=spos, iostat=iostat, iomsg=iomsg)
         endif
         if (iostat /= 0_I4P) return
         if (has_clim) then
            call sc%add_plane(mpl, palette=pal, clim=clim, opacity=opac, edges=do_edges, edge_color=ecol, edge_width=ewid)
         else
            call sc%add_plane(mpl, palette=pal, opacity=opac, edges=do_edges, edge_color=ecol, edge_width=ewid)
         endif

      case ('oblique')
         path = '' ; fexpr = '' ; orig = 0.0_R8P ; norm = [0.0_R8P, 0.0_R8P, 1.0_R8P] ; pal = 'magma'
         has_clim = .false. ; opac = 1.0_R8P
         do_edges = .false. ; ecol = '#14141a' ; ewid = 1.0_R8P
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('mesh')    ; path = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('field')   ; fexpr = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('origin')
               call parse_vec3(words, i + 1_I4P, nw, orig, iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 4_I4P
            case ('normal')
               call parse_vec3(words, i + 1_I4P, nw, norm, iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 4_I4P
            case ('palette')          ; pal = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('opacity', 'alpha') ; opac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('edges')            ; do_edges = .true. ; i = i + 1_I4P
            case ('edge_color')       ; ecol = trim(words(min(i + 1_I4P, nw))) ; do_edges = .true. ; i = i + 2_I4P
            case ('edge_width')
               ewid = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; do_edges = .true. ; i = i + 2_I4P
            case ('clim')
               clim(1) = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               clim(2) = parse_num(words(min(i + 2_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               has_clim = .true. ; i = i + 3_I4P
            case default ; i = i + 1_I4P
            endselect
            if (iostat /= 0_I4P) return
         enddo
         if (is_unstructured_vtk(path)) then
            call read_vtk_unstructured(path, umesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
            call slice_oblique_unstructured(umesh, fexpr, opl, origin=orig, normal=norm, iostat=iostat, iomsg=iomsg)
         else
            call load_dsl_mesh(path, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
            call slice_oblique_field(mesh, fexpr, orig, norm, opl, iostat, iomsg)
         endif
         if (iostat /= 0_I4P) return
         if (has_clim) then
            call sc%add_oblique(opl, palette=pal, clim=clim, opacity=opac, edges=do_edges, edge_color=ecol, edge_width=ewid)
         else
            call sc%add_oblique(opl, palette=pal, opacity=opac, edges=do_edges, edge_color=ecol, edge_width=ewid)
         endif

      case ('glyphs', 'glyph')
         call dsl_glyphs(sc, words, nw, iostat, iomsg)
         if (iostat /= 0_I4P) return

      case ('streamtubes', 'streamtube')
         call dsl_streamtubes(sc, words, nw, iostat, iomsg)
         if (iostat /= 0_I4P) return

      case ('wall_cp', 'wall_cf')
         call dsl_wall_cp(sc, words, nw, iostat, iomsg)
         if (iostat /= 0_I4P) return

      case ('oilflow', 'oil_flow')
         call dsl_oilflow(sc, words, nw, iostat, iomsg)
         if (iostat /= 0_I4P) return

      case ('output', 'save')
         if (nw < 2_I4P) then
            iostat = 1_I4P ; iomsg = 'scene: output expects a filename' ; return
         endif
         out_file = trim(words(2))
         if (do_render) then
            call sc%save(out_file, iostat, iomsg)
            if (iostat /= 0_I4P) return
         endif
         rendered = .true.

      case ('volume')
         path = '' ; fexpr = '' ; pal = 'magma' ; vsp = 0.0_R8P ; vsmp = 0.5_R8P ; vcut = .false. ; vcut_ang = 90.0_R8P
         viris = .true. ; vfp32 = .false. ; vhas_rng = .false. ; vrng = [0.0_R8P, 1.0_R8P]
         vshad = .false. ; vsh_str = 0.75_R8P ; vscat_g = 0.0_R8P ; vdo_shade = .true.
         vamr = 0_I4P ; vg_op = 0.0_R8P ; vg_sc = 0.0_R8P
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('mesh')     ; path = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('field')    ; fexpr = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('palette')  ; pal = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('spacing')  ; vsp = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('step')     ; vsmp = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('amr_level')
               vamr = nint(parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg), I4P) ; i = i + 2_I4P
            case ('grad_opacity')
               vg_op = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('grad_scale')
               vg_sc = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('cutaway')
               vcut = .true. ; i = i + 1_I4P
               if (i <= nw) then
                  if (is_numeric_word(words(i))) then
                     vcut_ang = parse_num(words(i), iostat, iomsg) ; i = i + 1_I4P
                  endif
               endif
            case ('linear')   ; viris = .false. ; i = i + 1_I4P
            case ('fp32')     ; vfp32 = .true. ; i = i + 1_I4P
            case ('range')
               if (i + 2_I4P <= nw) then
                  vrng(1) = parse_num(words(i + 1_I4P), iostat, iomsg) ; if (iostat /= 0_I4P) return
                  vrng(2) = parse_num(words(i + 2_I4P), iostat, iomsg) ; if (iostat /= 0_I4P) return
                  vhas_rng = .true. ; vfp32 = .true. ; i = i + 3_I4P
               else
                  iostat = 1_I4P ; iomsg = 'scene: volume range expects LO HI' ; return
               endif
            case ('vol_shadows', 'vol_shadow')
               vshad = .true. ; i = i + 1_I4P
               if (i <= nw) then
                  select case (lower_str(words(i)))
                  case ('on', 'true', '1')   ; vshad = .true.  ; i = i + 1_I4P
                  case ('off', 'false', '0') ; vshad = .false. ; i = i + 1_I4P
                  endselect
               endif
            case ('shadow_strength')
               vsh_str = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('scattering', 'scattering_g')
               vscat_g = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('shade')
               i = i + 1_I4P
               if (i <= nw) then
                  select case (lower_str(words(i)))
                  case ('on', 'true', '1')   ; vdo_shade = .true.  ; i = i + 1_I4P
                  case ('off', 'false', '0') ; vdo_shade = .false. ; i = i + 1_I4P
                  endselect
               endif
            case default ; i = i + 1_I4P
            endselect
            if (iostat /= 0_I4P) return
         enddo
         call load_dsl_mesh(path, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
         call mesh%bounds(vmlo, vmhi)
         if (vsp <= 0.0_R8P) vsp = maxval(vmhi - vmlo) / 64.0_R8P
         call dvol%pool_mesh(mesh, fexpr, vmlo, vmhi, [vsp, vsp, vsp], iostat, iomsg, mode='max')
         if (iostat /= 0_I4P) return
         if (.not. vfp32) then
            vgmax = dvol%percentile(99.8_R8P, positive_only=.true.)
            call dvol%to_u8(max(vgmax, 1.0e-12_R8P), k_log=20.0_R8P)
         endif
         if (viris) then
            call dtf%set_iris_shock_preset(palette=pal)
         else
            call dtf%init(palette=pal, unit_distance=0.25_R8P)
            call dtf%set_piecewise([0.0_R8P, 0.2_R8P, 1.0_R8P], [0.0_R8P, 0.05_R8P, 0.6_R8P])
         endif
         if (vhas_rng) then
            call sc%add_volume(dvol, dtf, sample_step=vsmp, shade=vdo_shade, cutaway=vcut, cutaway_angle=vcut_ang, &
                               cutaway_bow_only=.false., use_fp32=.true., v_range=vrng, vol_shadows=vshad, &
                               vol_shadow_strength=vsh_str, scattering_g=vscat_g, amr_level=vamr, &
                               grad_opacity=vg_op, grad_scale=vg_sc)
         else
            call sc%add_volume(dvol, dtf, sample_step=vsmp, shade=vdo_shade, cutaway=vcut, cutaway_angle=vcut_ang, &
                               cutaway_bow_only=.false., use_fp32=vfp32, vol_shadows=vshad, &
                               vol_shadow_strength=vsh_str, scattering_g=vscat_g, amr_level=vamr, &
                               grad_opacity=vg_op, grad_scale=vg_sc)
         endif

      case ('optical_raytrace', 'optical_ray')
         call dsl_optical_raytrace(words, nw, do_render, out_file, rendered, iostat, iomsg)
         if (iostat /= 0_I4P) return

      case default
         iostat = 1_I4P ; iomsg = 'scene: unknown directive "'//trim(words(1))//'"' ; return
      endselect
   enddo
   if (do_render .and. .not. rendered) then
      iostat = 1_I4P ; iomsg = 'scene: missing "output" directive'
   endif
   endsubroutine build_scene_dsl

   !--- Directive Sub-Handlers & Helpers -------------------------------------------------------------------------------

   subroutine dsl_optical_raytrace(words, nw, do_render, out_file, rendered, iostat, iomsg)
   !< Parse and execute an `optical_raytrace` directive inside `scene { ... }` (LFortran-clean, no `block`).
   character(len=*),              intent(in)    :: words(:)
   integer(I4P),                  intent(in)    :: nw
   logical,                       intent(in)    :: do_render
   character(len=:), allocatable, intent(inout) :: out_file
   logical,                       intent(inout) :: rendered
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg
   type(mesh_object)                            :: mesh
   type(volume_object)                          :: dvol
   type(optical_ray_spec)                       :: osp
   type(optical_ray_result)                     :: ores
   character(len=:), allocatable                :: path, fexpr, pal, omode, oout
   real(R8P), allocatable                       :: img_o(:,:), bg_o(:,:), sc_o(:,:)
   integer(I4P), allocatable                    :: rgba_o(:,:,:)
   real(R4P)                                    :: lut_o(3, 0:255)
   real(R8P)                                    :: vsp, vmlo(3), vmhi(3), vmin_o, vmax_o, val_o, du_o, dv_o, l_stand
   integer(I4P)                                 :: i, px, py, idx_c

   iostat = 0_I4P ; iomsg = ''
   path = '' ; fexpr = '' ; pal = 'inferno' ; omode = 'irradiance' ; oout = '' ; vsp = 0.0_R8P
   l_stand = 1.0_R8P
   i = 2_I4P
   do while (i <= nw)
      select case (lower_str(words(i)))
      case ('mesh')     ; path = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('field')    ; fexpr = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('palette')  ; pal = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('mode')     ; omode = lower_str(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('output')   ; oout = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('spacing')  ; vsp = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('origin')
         call parse_vec3(words, i + 1_I4P, nw, osp%origin, iostat, iomsg) ; i = i + 4_I4P
      case ('dir', 'view_dir')
         call parse_vec3(words, i + 1_I4P, nw, osp%view_dir, iostat, iomsg) ; i = i + 4_I4P
      case ('up')
         call parse_vec3(words, i + 1_I4P, nw, osp%up, iostat, iomsg) ; i = i + 4_I4P
      case ('width')    ; osp%width = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('height')   ; osp%height = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('nu')       ; osp%nu = nint(parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg), I4P) ; i = i + 2_I4P
      case ('nv')       ; osp%nv = nint(parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg), I4P) ; i = i + 2_I4P
      case ('gd', 'k')  ; osp%gladstone_dale = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('ref')      ; osp%rho_ref = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('step')     ; osp%step_scale = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('screen')   ; osp%screen_distance = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('standoff') ; l_stand = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('paraxial') ; osp%paraxial = .true. ; i = i + 1_I4P
      case default      ; i = i + 1_I4P
      endselect
      if (iostat /= 0_I4P) return
   enddo
   call load_dsl_mesh(path, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call mesh%bounds(vmlo, vmhi)
   if (vsp <= 0.0_R8P) vsp = maxval(vmhi - vmlo) / 64.0_R8P
   call dvol%pool_mesh(mesh, fexpr, vmlo, vmhi, [vsp, vsp, vsp], iostat, iomsg, mode='avg')
   if (iostat /= 0_I4P) return
   call optical_raytrace_volume(dvol, osp, ores, iostat, iomsg)
   if (iostat /= 0_I4P) return
   if (do_render .and. len_trim(oout) > 0) then
      select case (trim(omode))
      case ('schlieren')
         call schlieren_filter(hypot(ores%eps_u, ores%eps_v), img_o, exp_map=.true., gain=5.0_R8P, invert=.true.)
         vmin_o = 0.0_R8P ; vmax_o = 1.0_R8P
      case ('interferogram')
         vmin_o = max(maxval(abs(ores%opl)) / 8.0_R8P, 1.0e-8_R8P)
         call interferogram_filter(ores%opl, vmin_o, 0.0_R8P, img_o)
         vmin_o = 0.0_R8P ; vmax_o = 1.0_R8P
      case ('bos')
         du_o = osp%width / real(max(osp%nu, 1_I4P), R8P)
         dv_o = osp%height / real(max(osp%nv, 1_I4P), R8P)
         call bos_background_pattern(osp%nu, osp%nv, bg_o)
         call bos_from_deflections(ores%eps_u, ores%eps_v, l_stand, du_o, dv_o, bg_o, sc_o)
         img_o = sc_o ; vmin_o = 0.0_R8P ; vmax_o = 1.0_R8P
      case default ! 'irradiance'
         img_o = ores%irradiance
         vmin_o = 0.0_R8P ; vmax_o = max(3.0_R8P, maxval(img_o))
      endselect
      call build_palette_lut(trim(pal), lut_o)
      allocate(rgba_o(4, osp%nu, osp%nv))
      do py = 1_I4P, osp%nv
         do px = 1_I4P, osp%nu
            val_o = (img_o(px, osp%nv - py + 1_I4P) - vmin_o) / max(vmax_o - vmin_o, 1.0e-30_R8P)
            idx_c = min(max(nint(255.0_R8P * val_o, I4P), 0_I4P), 255_I4P)
            rgba_o(1, px, py) = nint(255.0_R4P * lut_o(1, idx_c), I4P)
            rgba_o(2, px, py) = nint(255.0_R4P * lut_o(2, idx_c), I4P)
            rgba_o(3, px, py) = nint(255.0_R4P * lut_o(3, idx_c), I4P)
            rgba_o(4, px, py) = 255_I4P
         enddo
      enddo
      call png_write(trim(oout), rgba_o, iostat=iostat, iomsg=iomsg)
      if (iostat /= 0_I4P) return
      out_file = trim(oout) ; rendered = .true.
   endif
   call ores%free()
   endsubroutine dsl_optical_raytrace

   subroutine add_iso_opt(sc, iso, has_col, col, has_pal, pal, has_clim, clim, spc, opac, edges, ecol, ewid)
   type(scene3d_object),    intent(inout)        :: sc
   type(isosurface_object), intent(in)           :: iso
   logical,                 intent(in)           :: has_col, has_pal, has_clim
   character(len=*),        intent(in)           :: col, pal
   real(R8P),               intent(in)           :: clim(2), spc, opac
   logical,                 intent(in), optional :: edges
   character(len=*),        intent(in), optional :: ecol
   real(R8P),               intent(in), optional :: ewid

   if (has_pal .and. has_clim) then
      call sc%add_isosurface(iso, palette=pal, clim=clim, specular=spc, opacity=opac, &
                             edges=edges, edge_color=ecol, edge_width=ewid)
   elseif (has_pal) then
      call sc%add_isosurface(iso, palette=pal, specular=spc, opacity=opac, &
                             edges=edges, edge_color=ecol, edge_width=ewid)
   elseif (has_col) then
      call sc%add_isosurface(iso, color=col, specular=spc, opacity=opac, &
                             edges=edges, edge_color=ecol, edge_width=ewid)
   elseif (has_clim) then
      call sc%add_isosurface(iso, clim=clim, specular=spc, opacity=opac, &
                             edges=edges, edge_color=ecol, edge_width=ewid)
   else
      call sc%add_isosurface(iso, specular=spc, opacity=opac, &
                             edges=edges, edge_color=ecol, edge_width=ewid)
   endif
   endsubroutine add_iso_opt

   subroutine dsl_glyphs(sc, words, nw, iostat, iomsg)
   !< Parse `glyphs mesh 'FILE' u 'U' v 'V' w 'W' [stride S] [kind arrow|cone|sphere] [scale L] ...`.
   type(scene3d_object),          intent(inout) :: sc
   character(len=*),              intent(in)    :: words(:)
   integer(I4P),                  intent(in)    :: nw
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg
   type(mesh_object)                            :: mesh
   character(len=:), allocatable                :: path, ue, ve, we, ce, gkind, pal, col
   integer(I4P)                                 :: i, stride
   real(R8P)                                    :: gscale, grad, opac, clim(2)
   logical                                      :: has_col, has_pal, has_clim, has_ce
   real(R8P), allocatable                       :: pts(:,:), vecs(:,:), scs(:)

   iostat = 0_I4P ; iomsg = ''
   path = '' ; ue = 'u' ; ve = 'v' ; we = 'w' ; ce = '' ; gkind = 'arrow'
   pal = 'plasma' ; col = '#e6c924' ; stride = 4_I4P ; gscale = 0.0_R8P ; grad = 0.075_R8P ; opac = 1.0_R8P
   has_col = .false. ; has_pal = .false. ; has_clim = .false. ; has_ce = .false. ; clim = [0.0_R8P, 1.0_R8P]
   i = 2_I4P
   do while (i <= nw)
      select case (lower_str(words(i)))
      case ('mesh')             ; path = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('u')                ; ue = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('v')                ; ve = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('w')                ; we = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('color_field')      ; ce = trim(words(min(i + 1_I4P, nw))) ; has_ce = .true. ; i = i + 2_I4P
      case ('stride')           ; stride = nint(parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg), I4P) ; i = i + 2_I4P
      case ('kind', 'shape')    ; gkind = lower_str(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('scale')            ; gscale = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('radius')           ; grad = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('palette')          ; pal = trim(words(min(i + 1_I4P, nw))) ; has_pal = .true. ; i = i + 2_I4P
      case ('color')            ; col = trim(words(min(i + 1_I4P, nw))) ; has_col = .true. ; i = i + 2_I4P
      case ('opacity', 'alpha') ; opac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('clim')
         clim(1) = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
         clim(2) = parse_num(words(min(i + 2_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
         has_clim = .true. ; i = i + 3_I4P
      case default ; i = i + 1_I4P
      endselect
      if (iostat /= 0_I4P) return
   enddo
   if (len_trim(path) == 0) then
      iostat = 1_I4P ; iomsg = 'scene: glyphs expects mesh path' ; return
   endif
   call load_dsl_mesh(path, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
   if (has_ce) then
      call mesh_sample_glyphs(mesh, ue, ve, we, stride, pts, vecs, iostat, iomsg, color_expr=ce, scalars=scs)
   else
      call mesh_sample_glyphs(mesh, ue, ve, we, stride, pts, vecs, iostat, iomsg, scalars=scs)
   endif
   if (iostat /= 0_I4P) return
   if (has_col .and. .not. has_pal) then
      call sc%add_glyphs(pts, vecs, kind=gkind, scale=gscale, radius=grad, color=col, opacity=opac)
   elseif (has_clim) then
      call sc%add_glyphs(pts, vecs, kind=gkind, scale=gscale, radius=grad, scalars=scs, palette=pal, clim=clim, opacity=opac)
   else
      call sc%add_glyphs(pts, vecs, kind=gkind, scale=gscale, radius=grad, scalars=scs, palette=pal, opacity=opac)
   endif
   endsubroutine dsl_glyphs

   subroutine dsl_streamtubes(sc, words, nw, iostat, iomsg)
   !< Parse `streamtubes mesh 'FILE' [u 'u' v 'v' w 'w'] [rake X0 Y0 Z0 X1 Y1 Z1 N | seed X Y Z] [radius R] ...`.
   type(scene3d_object),          intent(inout) :: sc
   character(len=*),              intent(in)    :: words(:)
   integer(I4P),                  intent(in)    :: nw
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg
   type(mesh_object)                            :: mesh
   type(unstructured_mesh_object)               :: umesh
   type(streamline3d_set)                       :: lines
   type(isosurface_object)                      :: tubes
   character(len=:), allocatable                :: path, ue, ve, we, dir_s, pal, col
   integer(I4P)                                 :: i, nsides, msteps, nseed, k
   real(R8P)                                    :: rad, step_s, spc, opac, clim(2), r0(3), r1(3), spt(3), tfrac
   real(R8P), allocatable                       :: seeds(:,:)
   logical                                      :: has_col, has_pal, has_clim, has_rake, has_seed

   iostat = 0_I4P ; iomsg = ''
   path = '' ; ue = 'u' ; ve = 'v' ; we = 'w' ; dir_s = 'both'
   pal = 'plasma' ; col = '#4c78a8' ; rad = 0.04_R8P ; nsides = 10_I4P ; step_s = 0.05_R8P ; msteps = 400_I4P
   spc = 0.30_R8P ; opac = 1.0_R8P ; clim = [0.0_R8P, 1.0_R8P]
   has_col = .false. ; has_pal = .false. ; has_clim = .false. ; has_rake = .false. ; has_seed = .false.
   r0 = 0.0_R8P ; r1 = 0.0_R8P ; spt = 0.0_R8P ; nseed = 8_I4P
   i = 2_I4P
   do while (i <= nw)
      select case (lower_str(words(i)))
      case ('mesh')             ; path = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('u')                ; ue = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('v')                ; ve = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('w')                ; we = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('direction', 'dir') ; dir_s = lower_str(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('radius')           ; rad = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('sides')            ; nsides = nint(parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg), I4P) ; i = i + 2_I4P
      case ('step')             ; step_s = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('max_steps')        ; msteps = nint(parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg), I4P) ; i = i + 2_I4P
      case ('palette')          ; pal = trim(words(min(i + 1_I4P, nw))) ; has_pal = .true. ; i = i + 2_I4P
      case ('color')            ; col = trim(words(min(i + 1_I4P, nw))) ; has_col = .true. ; i = i + 2_I4P
      case ('specular')         ; spc = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('opacity', 'alpha') ; opac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('seed')
         call parse_vec3(words, i + 1_I4P, nw, spt, iostat, iomsg) ; if (iostat /= 0_I4P) return
         has_seed = .true. ; i = i + 4_I4P
      case ('rake')
         call parse_vec3(words, i + 1_I4P, nw, r0, iostat, iomsg) ; if (iostat /= 0_I4P) return
         call parse_vec3(words, i + 4_I4P, nw, r1, iostat, iomsg) ; if (iostat /= 0_I4P) return
         if (i + 7_I4P <= nw) then
            nseed = max(nint(parse_num(words(i + 7_I4P), iostat, iomsg), I4P), 2_I4P) ; i = i + 8_I4P
         else
            nseed = 8_I4P ; i = i + 7_I4P
         endif
         has_rake = .true.
      case ('clim')
         clim(1) = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
         clim(2) = parse_num(words(min(i + 2_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
         has_clim = .true. ; i = i + 3_I4P
      case default ; i = i + 1_I4P
      endselect
      if (iostat /= 0_I4P) return
   enddo
   if (len_trim(path) == 0) then
      iostat = 1_I4P ; iomsg = 'scene: streamtubes expects mesh path' ; return
   endif
   if (has_rake) then
      allocate(seeds(3, nseed))
      do k = 1_I4P, nseed
         tfrac = real(k - 1_I4P, R8P) / real(max(nseed - 1_I4P, 1_I4P), R8P)
         seeds(:, k) = (1.0_R8P - tfrac) * r0 + tfrac * r1
      enddo
   elseif (has_seed) then
      allocate(seeds(3, 1))
      seeds(:, 1) = spt
   else
      allocate(seeds(3, 1))
      seeds(:, 1) = sc%camera%focal
   endif

   if (is_unstructured_vtk(path)) then
      call read_vtk_unstructured(path, umesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
      call trace_unstructured_streamlines_3d(umesh, ue, ve, we, seeds, lines, iostat, iomsg, &
                                             direction=dir_s, step=step_s, max_steps=msteps)
   else
      call load_dsl_mesh(path, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
      call mesh_streamlines_3d(mesh, ue, ve, we, seeds, lines, iostat, iomsg, &
                               direction=dir_s, step=step_s, max_steps=msteps)
   endif
   if (iostat /= 0_I4P) return
   call streamlines_to_tubes(lines, rad, tubes, n_sides=nsides)
   call add_iso_opt(sc, tubes, has_col, col, has_pal, pal, has_clim, clim, spc, opac)
   endsubroutine dsl_streamtubes

   subroutine dsl_wall_cp(sc, words, nw, iostat, iomsg)
   !< Parse `wall_cp surface 'body.stl' mesh 'flow.vti' [p_field 'p'] [u 'u' v 'v' w 'w'] [p_inf P0] [q_inf Q0] ...`.
   type(scene3d_object),          intent(inout) :: sc
   character(len=*),              intent(in)    :: words(:)
   integer(I4P),                  intent(in)    :: nw
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg
   type(surface_object)                         :: surf
   type(mesh_object)                            :: mesh
   type(surface_aero_loads_t)                   :: loads
   type(isosurface_object)                      :: iso_cp, iso_cf
   character(len=:), allocatable                :: spath, mpath, pe, ue, ve, we, pal, mode_f, ecol
   real(R8P),    allocatable                    :: verts(:,:), vnorm(:,:), off_pts(:,:), p_v(:), u_v(:,:), uv(:), vv(:), wv(:)
   integer(I4P), allocatable                    :: tris(:,:)
   real(R8P)                                    :: p_inf, q_inf, mu, dn, spc, opac, clim(2), ewid
   logical                                      :: has_clim, do_edges
   integer(I4P)                                 :: i, nv

   iostat = 0_I4P ; iomsg = ''
   spath = '' ; mpath = '' ; pe = 'p' ; ue = 'u' ; ve = 'v' ; we = 'w' ; pal = 'vik'
   mode_f = 'cp' ; if (lower_str(words(1)) == 'wall_cf') mode_f = 'cf'
   p_inf = 0.0_R8P ; q_inf = 0.5_R8P ; mu = 1.8e-5_R8P ; dn = 0.01_R8P ; spc = 0.28_R8P ; opac = 1.0_R8P
   has_clim = .false. ; clim = [-1.0_R8P, 1.0_R8P] ; do_edges = .false. ; ecol = '#14141a' ; ewid = 1.0_R8P
   i = 2_I4P
   do while (i <= nw)
      select case (lower_str(words(i)))
      case ('surface', 'stl')   ; spath = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('mesh')             ; mpath = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('p_field', 'p')     ; pe = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('u')                ; ue = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('v')                ; ve = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('w')                ; we = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('field')            ; mode_f = lower_str(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('p_inf')            ; p_inf = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('q_inf')            ; q_inf = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('mu')               ; mu = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('dn', 'delta_n')    ; dn = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('palette')          ; pal = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('specular')         ; spc = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('opacity', 'alpha') ; opac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('edges')            ; do_edges = .true. ; i = i + 1_I4P
      case ('edge_color')       ; ecol = trim(words(min(i + 1_I4P, nw))) ; do_edges = .true. ; i = i + 2_I4P
      case ('edge_width')       ; ewid = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; do_edges = .true. ; i = i + 2_I4P
      case ('clim')
         clim(1) = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
         clim(2) = parse_num(words(min(i + 2_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
         has_clim = .true. ; i = i + 3_I4P
      case default ; i = i + 1_I4P
      endselect
      if (iostat /= 0_I4P) return
   enddo
   if (len_trim(spath) == 0 .or. len_trim(mpath) == 0) then
      iostat = 1_I4P ; iomsg = 'scene: wall_cp expects surface STL and mesh path' ; return
   endif
   call surf%load(spath, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call load_dsl_mesh(mpath, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call surface_to_indexed(surf, verts, tris)
   nv = size(verts, 2, kind=I4P)
   call compute_vertex_normals(verts, tris, vnorm)
   allocate(off_pts(3, nv), u_v(3, nv))
   off_pts = verts + dn * vnorm
   call sample_mesh_points_3d(mesh, pe, off_pts, p_v, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call sample_mesh_points_3d(mesh, ue, off_pts, uv,  iostat, iomsg) ; if (iostat /= 0_I4P) return
   call sample_mesh_points_3d(mesh, ve, off_pts, vv,  iostat, iomsg) ; if (iostat /= 0_I4P) return
   call sample_mesh_points_3d(mesh, we, off_pts, wv,  iostat, iomsg) ; if (iostat /= 0_I4P) return
   u_v(1, :) = uv ; u_v(2, :) = vv ; u_v(3, :) = wv
   call surface_cp_cf(verts, tris, p_v, u_v, dn, p_inf, q_inf, mu, loads, iso_cp=iso_cp, iso_cf=iso_cf)
   if (trim(mode_f) == 'cf') then
      call add_iso_opt(sc, iso_cf, .false., '#4c78a8', .true., pal, has_clim, clim, spc, opac, do_edges, ecol, ewid)
   else
      call add_iso_opt(sc, iso_cp, .false., '#4c78a8', .true., pal, has_clim, clim, spc, opac, do_edges, ecol, ewid)
   endif
   endsubroutine dsl_wall_cp

   subroutine dsl_oilflow(sc, words, nw, iostat, iomsg)
   !< Parse `oilflow surface 'body.stl' mesh 'flow.vti' [u 'u' v 'v' w 'w'] [seeds N] [step DS] [width W] [color C]`.
   type(scene3d_object),          intent(inout) :: sc
   character(len=*),              intent(in)    :: words(:)
   integer(I4P),                  intent(in)    :: nw
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg
   type(surface_object)                         :: surf
   type(mesh_object)                            :: mesh
   type(streamline3d_set)                       :: lines
   type(isosurface_object)                      :: ribbons
   character(len=:), allocatable                :: spath, mpath, ue, ve, we, col, dir_s
   real(R8P),    allocatable                    :: verts(:,:), vnorm(:,:), off_pts(:,:), tau_v(:,:), uv(:), vv(:), wv(:), seeds(:,:)
   integer(I4P), allocatable                    :: tris(:,:)
   real(R8P)                                    :: dn, step_s, rwid, noff, opac, vn
   integer(I4P)                                 :: i, nv, nseeds, msteps, k, idx

   iostat = 0_I4P ; iomsg = ''
   spath = '' ; mpath = '' ; ue = 'u' ; ve = 'v' ; we = 'w' ; col = '#f7f3e3' ; dir_s = 'both'
   dn = 0.01_R8P ; step_s = 0.04_R8P ; rwid = 0.012_R8P ; noff = 0.006_R8P ; opac = 1.0_R8P
   nseeds = 24_I4P ; msteps = 120_I4P
   i = 2_I4P
   do while (i <= nw)
      select case (lower_str(words(i)))
      case ('surface', 'stl')   ; spath = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('mesh')             ; mpath = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('u')                ; ue = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('v')                ; ve = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('w')                ; we = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('dn', 'delta_n')    ; dn = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('seeds')
         nseeds = max(nint(parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg), I4P), 1_I4P) ; i = i + 2_I4P
      case ('step')             ; step_s = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('max_steps')        ; msteps = nint(parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg), I4P) ; i = i + 2_I4P
      case ('width')            ; rwid = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('offset')           ; noff = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case ('direction', 'dir') ; dir_s = lower_str(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('color')            ; col = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
      case ('opacity', 'alpha') ; opac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
      case default ; i = i + 1_I4P
      endselect
      if (iostat /= 0_I4P) return
   enddo
   if (len_trim(spath) == 0 .or. len_trim(mpath) == 0) then
      iostat = 1_I4P ; iomsg = 'scene: oilflow expects surface STL and mesh path' ; return
   endif
   call surf%load(spath, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call load_dsl_mesh(mpath, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call surface_to_indexed(surf, verts, tris)
   nv = size(verts, 2, kind=I4P)
   call compute_vertex_normals(verts, tris, vnorm)
   allocate(off_pts(3, nv), tau_v(3, nv))
   off_pts = verts + dn * vnorm
   call sample_mesh_points_3d(mesh, ue, off_pts, uv, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call sample_mesh_points_3d(mesh, ve, off_pts, vv, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call sample_mesh_points_3d(mesh, we, off_pts, wv, iostat, iomsg) ; if (iostat /= 0_I4P) return
   do k = 1_I4P, nv
      vn = uv(k) * vnorm(1, k) + vv(k) * vnorm(2, k) + wv(k) * vnorm(3, k)
      tau_v(:, k) = [uv(k), vv(k), wv(k)] - vn * vnorm(:, k)
   enddo
   nseeds = min(nseeds, nv)
   allocate(seeds(3, nseeds))
   do k = 1_I4P, nseeds
      idx = min(max(1_I4P + ((k - 1_I4P) * max(nv - 1_I4P, 1_I4P)) / max(nseeds - 1_I4P, 1_I4P), 1_I4P), nv)
      seeds(:, k) = verts(:, idx)
   enddo
   call trace_surface_streamlines(verts, tris, tau_v, seeds, lines, ribbons=ribbons, step=step_s, max_steps=msteps, &
                                  direction=dir_s, ribbon_width=rwid, normal_offset=noff)
   if (ribbons%n_triangles > 0_I4P) then
      call sc%add_isosurface(ribbons, color=col, ambient=0.45_R8P, diffuse=0.55_R8P, specular=0.15_R8P, opacity=opac)
   endif
   endsubroutine dsl_oilflow

   pure subroutine compute_vertex_normals(verts, tris, vnorm)
   !< Compute unit area-weighted vertex normals for an indexed triangle mesh.
   real(R8P),              intent(in)  :: verts(:,:)
   integer(I4P),           intent(in)  :: tris(:,:)
   real(R8P), allocatable, intent(out) :: vnorm(:,:)
   integer(I4P)                        :: nv, nt, t, i1, i2, i3, k
   real(R8P)                           :: e1(3), e2(3), fn(3), nrm

   nv = size(verts, 2, kind=I4P) ; nt = size(tris, 2, kind=I4P)
   allocate(vnorm(3, nv)) ; vnorm = 0.0_R8P
   do t = 1_I4P, nt
      i1 = tris(1, t) ; i2 = tris(2, t) ; i3 = tris(3, t)
      e1 = verts(:, i2) - verts(:, i1) ; e2 = verts(:, i3) - verts(:, i1)
      fn = [e1(2)*e2(3) - e1(3)*e2(2), e1(3)*e2(1) - e1(1)*e2(3), e1(1)*e2(2) - e1(2)*e2(1)]
      vnorm(:, i1) = vnorm(:, i1) + fn ; vnorm(:, i2) = vnorm(:, i2) + fn ; vnorm(:, i3) = vnorm(:, i3) + fn
   enddo
   do k = 1_I4P, nv
      nrm = sqrt(sum(vnorm(:, k)**2))
      if (nrm > 1.0e-30_R8P) then
         vnorm(:, k) = vnorm(:, k) / nrm
      else
         vnorm(:, k) = [0.0_R8P, 0.0_R8P, 1.0_R8P]
      endif
   enddo
   endsubroutine compute_vertex_normals

   subroutine sample_mesh_points_3d(mesh, expr, pts, vals, iostat, iomsg)
   !< Trilinearly sample derived field `expr` on `mesh` at arbitrary 3D query points `pts(3, np)`.
   type(mesh_object),             intent(in)  :: mesh
   character(len=*),              intent(in)  :: expr
   real(R8P),                     intent(in)  :: pts(:,:)
   real(R8P),        allocatable, intent(out) :: vals(:)
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   type(field_expression)                     :: fe
   real(R8P), allocatable                     :: fv(:,:,:)
   integer(I4P)                               :: np, nb, b, ip, c(3), g1(3), win(2, 3), v_lo(3), layers(2, 3)
   integer(I4P)                               :: i0, j0, k0, i1, j1, k1
   real(R8P)                                  :: fx, fy, fz, tx, ty, tz, blo(3), bhi(3), bsp(3)

   iostat = 0_I4P ; iomsg = ''
   np = size(pts, 2, kind=I4P)
   allocate(vals(np)) ; vals = 0.0_R8P
   if (np < 1_I4P .or. .not. allocated(mesh%blocks)) return
   call fe%compile(expr, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
   nb = size(mesh%blocks, kind=I4P)
   do b = 1_I4P, nb
      c = mesh%blocks(b)%cells ; g1 = mesh%blocks(b)%ghosts(1, :)
      if (any(c < 1_I4P)) cycle
      blo = mesh%blocks(b)%lo ; bhi = mesh%blocks(b)%hi ; bsp = mesh%blocks(b)%spacing
      win(1, :) = g1 + 1_I4P ; win(2, :) = g1 + c
      call fe%on_block_window(mesh, b, win, fv, v_lo, layers, iostat, iomsg) ; if (iostat /= 0_I4P) return
      do ip = 1_I4P, np
         if (pts(1, ip) < blo(1) .or. pts(1, ip) > bhi(1) .or. &
             pts(2, ip) < blo(2) .or. pts(2, ip) > bhi(2) .or. &
             pts(3, ip) < blo(3) .or. pts(3, ip) > bhi(3)) cycle
         fx = (pts(1, ip) - blo(1)) / bsp(1) + 0.5_R8P
         fy = (pts(2, ip) - blo(2)) / bsp(2) + 0.5_R8P
         fz = (pts(3, ip) - blo(3)) / bsp(3) + 0.5_R8P
         i0 = min(max(int(floor(fx), I4P), 1_I4P), c(1)) ; i1 = min(i0 + 1_I4P, c(1))
         j0 = min(max(int(floor(fy), I4P), 1_I4P), c(2)) ; j1 = min(j0 + 1_I4P, c(2))
         k0 = min(max(int(floor(fz), I4P), 1_I4P), c(3)) ; k1 = min(k0 + 1_I4P, c(3))
         tx = min(max(fx - real(i0, R8P), 0.0_R8P), 1.0_R8P)
         ty = min(max(fy - real(j0, R8P), 0.0_R8P), 1.0_R8P)
         tz = min(max(fz - real(k0, R8P), 0.0_R8P), 1.0_R8P)
         vals(ip) = (1.0_R8P - tz) * ((1.0_R8P - ty) * ((1.0_R8P - tx) * fv(i0, j0, k0) + tx * fv(i1, j0, k0)) + &
                                      ty             * ((1.0_R8P - tx) * fv(i0, j1, k0) + tx * fv(i1, j1, k0))) + &
                    tz             * ((1.0_R8P - ty) * ((1.0_R8P - tx) * fv(i0, j0, k1) + tx * fv(i1, j0, k1)) + &
                                      ty             * ((1.0_R8P - tx) * fv(i0, j1, k1) + tx * fv(i1, j1, k1)))
      enddo
   enddo
   endsubroutine sample_mesh_points_3d

   subroutine load_dsl_mesh(path, mesh, iostat, iomsg)
   character(len=*),              intent(in)  :: path
   type(mesh_object),             intent(out) :: mesh
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   type(xh5f_object)                          :: xh
   integer(I4P), allocatable                  :: fids(:)
   logical,      allocatable                  :: blks(:)
   integer(I4P)                               :: k

   if (is_vtk_file(path)) then
      call read_vtk(path, mesh, iostat, iomsg)
   else
      call xh%open(path, mesh, iostat=iostat, iomsg=iomsg)
      if (iostat == 0_I4P .and. allocated(mesh%field_names) .and. allocated(mesh%blocks)) then
         allocate(fids(size(mesh%field_names)), blks(size(mesh%blocks)))
         fids = [(k, k = 1_I4P, size(mesh%field_names, kind=I4P))]
         blks = .true.
         call xh%load(mesh, fids, blks, iostat, iomsg)
      endif
   endif
   endsubroutine load_dsl_mesh

   subroutine next_dsl_line(text, pos, line)
   character(len=*),              intent(in)    :: text
   integer(I4P),                  intent(inout) :: pos
   character(len=:), allocatable, intent(out)   :: line
   integer(I4P)                                 :: n, start, i
   character(len=1)                             :: q, ch

   n = len(text) ; start = pos ; q = ' '
   do i = pos, n
      ch = text(i:i)
      if (q /= ' ') then
         if (ch == q) q = ' '
      else
         if (ch == '"' .or. ch == "'") then
            q = ch
         elseif (ch == new_line('a') .or. ch == ';') then
            line = strip_dsl_comment(text(start:i - 1_I4P))
            pos = i + 1_I4P
            return
         endif
      endif
   enddo
   line = strip_dsl_comment(text(start:n))
   pos = n + 1_I4P
   endsubroutine next_dsl_line

   pure function strip_dsl_comment(s) result(out_s)
   character(len=*), intent(in)  :: s
   character(len=:), allocatable :: out_s
   integer(I4P)                  :: i, n
   character(len=1)              :: q, ch

   n = len(s) ; q = ' '
   do i = 1_I4P, n
      ch = s(i:i)
      if (q /= ' ') then
         if (ch == q) q = ' '
      else
         if (ch == '"' .or. ch == "'") then
            q = ch
         elseif (ch == '#') then
            out_s = trim(adjustl(s(1:i - 1_I4P)))
            return
         endif
      endif
   enddo
   out_s = trim(adjustl(s))
   endfunction strip_dsl_comment

   subroutine split_dsl_words(line, words, nw)
   character(len=*),              intent(in)  :: line
   character(len=:), allocatable, intent(out) :: words(:)
   integer(I4P),                  intent(out) :: nw
   character(len=256)                         :: buf(64)
   integer(I4P)                               :: i, n, s, e
   character(len=1)                           :: q, ch

   nw = 0_I4P ; n = len_trim(line) ; i = 1_I4P
   do while (i <= n .and. nw < 64_I4P)
      do while (i <= n)
         ch = line(i:i)
         if (ch /= ' ' .and. ch /= char(9) .and. ch /= ',') exit
         i = i + 1_I4P
      enddo
      if (i > n) exit
      ch = line(i:i)
      if (ch == '"' .or. ch == "'") then
         q = ch ; i = i + 1_I4P ; s = i
         do while (i <= n)
            if (line(i:i) == q) exit
            i = i + 1_I4P
         enddo
         e = i - 1_I4P
         if (i <= n) i = i + 1_I4P
      else
         s = i
         do while (i <= n)
            ch = line(i:i)
            if (ch == ' ' .or. ch == char(9) .or. ch == ',') exit
            i = i + 1_I4P
         enddo
         e = i - 1_I4P
      endif
      nw = nw + 1_I4P
      if (e >= s) then
         buf(nw) = line(s:min(e, s + 255_I4P))
      else
         buf(nw) = ''
      endif
   enddo
   allocate(character(len=256) :: words(max(nw, 1_I4P)))
   do i = 1_I4P, nw
      words(i) = buf(i)
   enddo
   endsubroutine split_dsl_words

   pure function lower_str(s) result(r)
   character(len=*), intent(in)  :: s
   character(len=:), allocatable :: r
   integer(I4P)                  :: i, n, c

   n = len_trim(s)
   allocate(character(len=n) :: r)
   do i = 1_I4P, n
      c = iachar(s(i:i))
      if (c >= iachar('A') .and. c <= iachar('Z')) c = c + 32_I4P
      r(i:i) = achar(c)
   enddo
   endfunction lower_str

   pure function is_numeric_word(w) result(yes)
   character(len=*), intent(in) :: w
   logical                      :: yes
   real(R8P)                    :: v
   integer(I4P)                 :: ios

   yes = .false.
   if (len_trim(w) == 0) return
   read(w, *, iostat=ios) v
   yes = (ios == 0_I4P)
   endfunction is_numeric_word

   function parse_num(w, iostat, iomsg) result(v)
   character(len=*),              intent(in)  :: w
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   real(R8P)                                  :: v
   integer(I4P)                               :: ios

   iostat = 0_I4P ; iomsg = '' ; v = 0.0_R8P
   read(w, *, iostat=ios) v
   if (ios /= 0_I4P) then
      iostat = 1_I4P ; iomsg = 'scene: expected number, got "'//trim(w)//'"'
   endif
   endfunction parse_num

   subroutine parse_vec3(words, i0, nw, vec, iostat, iomsg)
   character(len=*),              intent(in)  :: words(:)
   integer(I4P),                  intent(in)  :: i0, nw
   real(R8P),                     intent(out) :: vec(3)
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg

   iostat = 0_I4P ; iomsg = '' ; vec = 0.0_R8P
   if (i0 + 2_I4P > nw) then
      iostat = 1_I4P ; iomsg = 'scene: expected 3 coordinates' ; return
   endif
   vec(1) = parse_num(words(i0), iostat, iomsg) ; if (iostat /= 0_I4P) return
   vec(2) = parse_num(words(i0 + 1_I4P), iostat, iomsg) ; if (iostat /= 0_I4P) return
   vec(3) = parse_num(words(i0 + 2_I4P), iostat, iomsg)
   endsubroutine parse_vec3
endmodule foresight_scene_dsl
