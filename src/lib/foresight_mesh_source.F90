!< foresight_mesh_source, the fields of a simulation as data of a script's `plot`.
module foresight_mesh_source
!< foresight_mesh_source, the fields of a simulation as data of a script's `plot`.
!<
!< `plot 'FILE' mesh [step S] ghosts N [null AXES] field F [slice AXIS P | line (X,Y,Z) to (X,Y,Z)] [contour LEVELS]
!< [points N]` (a foresight extension): the checkpoint FILE belongs to (foresight_mesh_xh5f) becomes rows of numbers, which
!< the rest of the item reads as any data, `using`, `with` and the other options included:
!<
!< - a slice: x, y and the value of each point, a block of rows per row of points (blank lines between them, as gnuplot's
!<   grids); by default `using 1:2:3 with image`. In a 2D run it is the default, and needs no `slice`;
!< - a line: x, y, z, the distance from its start and the value; by default `using 4:5 with lines`;
!< - contours of a slice: x, y and the level along each line, a block per line; by default `using 1:2 with lines`.
!<
!< `ghosts` takes a number of layers, or one per axis, `(3,3,0)`; `null` the axes the run does not vary along, `z`, `yz` or
!< `none`; `field` a string, a string variable or a word: a field or an expression of them (foresight_mesh_fields), which
!< may use the script's variables and functions; `contour` the levels, `(0.5, 1, 1.5)`, or about how many, a number.
!< Positions are expressions. With `step` FILE is a run, what the names of its files start with (`out/wedge`), and S an
!< iteration or `last`, its newest complete checkpoint. An item of an empty file name goes on with the file, the ghosts
!< and the null axes before.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_is_nan, ieee_quiet_nan, ieee_value
use foresight_contour, only : contour_object, LEVELS_AUTO, LEVELS_DISCRETE
use foresight_expression, only : expression_host, symbols_object, value_object
use foresight_format, only : int_str
use foresight_io_vtk, only : is_unstructured_vtk, is_vtk_file, read_vtk, read_vtk_unstructured
use foresight_lic, only : color_lic, lic_2d
use foresight_mesh, only : mesh_object
use foresight_mesh_fields, only : accumulate_plane_los, field_expression, paint_plane, sample_line
use foresight_mesh_slice, only : mesh_line, mesh_plane, plane_contours
use foresight_mesh_xh5f, only : find_step, STEP_LAST, xh5f_object
use foresight_optical, only : bos_background_pattern, bos_from_deflections, interferogram_filter, interferogram_finite, &
                              schlieren_directional, schlieren_filter, schlieren_rainbow, shadowgraph_filter
use foresight_streamlines, only : seed_inflow_rake, streamline_set, trace_streamlines, trace_streamlines_even
use foresight_tokens, only : token_object, TOKEN_COMMA, TOKEN_STRING
use foresight_unstructured, only : unstructured_mesh_object
use foresight_unstructured_ops, only : line_unstructured, slice_unstructured
use penf, only : I4P, I8P, R8P

implicit none
private
public :: mesh_item

integer(I4P), parameter :: MOST_PLANE   = 16384_I4P !< Most points of a plane along an axis: its rows are counted in
                                                     !< 32 bits.
integer(I4P), parameter :: SHOW_SLICE   = 1_I4P !< The item is a slice.
integer(I4P), parameter :: SHOW_LINE    = 2_I4P !< The item is a line.
integer(I4P), parameter :: SHOW_CONTOUR = 3_I4P !< The item is the contours of a slice.
integer(I4P), parameter :: SHOW_STREAM  = 4_I4P !< The item is 2D streamlines from a `(u,v)` vector field.
integer(I4P), parameter :: SHOW_LIC     = 5_I4P !< The item is 2D Fast-LIC / Color-LIC from a `(u,v)` vector field.
integer(I4P), parameter :: OPT_NONE     = 0_I4P !< No optical post-filter.
integer(I4P), parameter :: OPT_SHADOW   = 1_I4P !< Shadowgraph filter.
integer(I4P), parameter :: OPT_SCHLIER  = 2_I4P !< Schlieren filter.
integer(I4P), parameter :: OPT_INTERF   = 3_I4P !< Interferogram filter.
integer(I4P), parameter :: OPT_BOS      = 4_I4P !< Synthetic Background-Oriented Schlieren (BOS).

type :: mesh_item
   !< An item of `plot` on a mesh: what it asks for, then its rows.
   character(len=:), allocatable :: file                  !< Checkpoint.
   logical                       :: has_step = .false.    !< `step`: `file` is a run.
   integer(I8P)                  :: step = STEP_LAST      !< Iteration, STEP_LAST for the newest.
   character(len=:), allocatable :: field                 !< Field or expression.
   integer(I4P)                  :: ghosts(2,3) = 0_I4P   !< Ghost layers.
   logical                       :: has_ghosts = .false.  !< They are given.
   logical                       :: null_axis(3) = .false. !< Axes the run does not vary along.
   logical                       :: has_null = .false.    !< They are given.
   integer(I4P)                  :: show = SHOW_SLICE     !< SHOW_SLICE, SHOW_LINE, SHOW_CONTOUR.
   logical                       :: is_los = .false.      !< Line-of-sight integration along `normal`.
   integer(I4P)                  :: normal = 0_I4P        !< Axis normal to slice or LOS axis, 0 if not given.
   real(R8P)                     :: position = 0.0_R8P    !< Position along it.
   integer(I4P)                  :: nmirrors = 0_I4P      !< Number of mirror reflections (0..2).
   integer(I4P)                  :: mirror_axes(2) = 0_I4P !< Axes to mirror across (1..3).
   logical                       :: mirror_odd(2) = .false. !< Odd parity per mirror axis.
   integer(I4P)                  :: optical = OPT_NONE    !< Optional optical filter preset.
   character(len=16)             :: opt_mode = 'magnitude' !< Optical sub-mode (knife/magnitude/darkfield/rainbow, etc.).
   real(R8P)                     :: opt_p1 = 0.0_R8P      !< Filter param 1 (gain / fringe / clip_lo).
   real(R8P)                     :: opt_p2 = 0.0_R8P      !< Filter param 2 (blur / rho_ref / clip_hi).
   real(R8P)                     :: opt_angle = 0.0_R8P   !< Knife-edge / carrier angle [deg].
   real(R8P)                     :: opt_cutoff = -1.0_R8P !< Knife cutoff / darkfield threshold (<0 = mode default).
   real(R8P)                     :: opt_gamma = 1.0_R8P   !< Power-law gamma exponent.
   real(R8P)                     :: opt_blur = 0.0_R8P    !< Gaussian pre-blur sigma [px].
   real(R8P)                     :: opt_grain = 0.0_R8P   !< Film grain amplitude.
   real(R8P)                     :: opt_vignette = 0.0_R8P !< Radial vignette strength.
   real(R8P)                     :: opt_clip_lo = 1.0_R8P !< Low percentile clip.
   real(R8P)                     :: opt_clip_hi = -1.0_R8P !< High percentile clip (<0 = mode default).
   real(R8P)                     :: opt_phase = 0.0_R8P   !< Interferogram phase shift [rad].
   real(R8P)                     :: opt_contrast = 1.0_R8P !< Interferogram visibility contrast [0..1].
   real(R8P)                     :: opt_spacing = 0.0_R8P !< Finite-fringe carrier spacing (>0 = explicit).
   logical                       :: opt_alt = .false.     !< Alternate tone mode (tanh for shadow, linear for schlieren).
   logical                       :: opt_invert = .false.  !< Invert bright/dark polarity.
   logical                       :: opt_has_gain = .false. !< Explicit `gain` supplied.
   integer(I8P)                  :: opt_seed = 2718281828_I8P !< BOS speckle PRNG seed.
   real(R8P)                     :: ends(3,2) = 0.0_R8P   !< Ends of the line.
   integer(I4P)                  :: points = 0_I4P        !< Points along an axis or the line, 0 if not given.
   type(contour_object)          :: contour               !< Levels.
   integer(I4P)                  :: stream_n = 18_I4P     !< Inflow rake streamline count.
   real(R8P)                     :: stream_cluster = 1.0_R8P !< Inflow rake clustering exponent.
   real(R8P)                     :: stream_spacing = 0.0_R8P !< Jobard-Lefer even spacing (>0 enables even seeding).
   character(len=8)              :: stream_dir = 'forward'   !< Streamline integration direction.
   character(len=:), allocatable :: lic_u                    !< Optional inline LIC u-velocity expression.
   character(len=:), allocatable :: lic_v                    !< Optional inline LIC v-velocity expression.
   character(len=:), allocatable :: lic_color                !< Optional Color-LIC scalar expression.
   character(len=32)             :: lic_palette = 'inferno'  !< Color-LIC named palette.
   integer(I4P)                  :: lic_length = 12_I4P      !< LIC half-kernel length [px].
   real(R8P)                     :: lic_step = 0.5_R8P       !< LIC pixel integration step.
   integer(I8P)                  :: lic_seed = 20261231_I8P  !< LIC white-noise PRNG seed.
   real(R8P)                     :: lic_contrast = 1.0_R8P   !< LIC contrast stretch weight.
   real(R8P), allocatable        :: rows(:,:)             !< Numbers (column, row); a row of NaN alone ends a block.
   integer(I4P)                  :: block = 0_I4P         !< Rows of each block, 0 where the rows of NaN tell.
   real(R8P)                     :: time = 0.0_R8P        !< Time of the checkpoint, NaN if unknown.
   integer(I8P)                  :: iteration = -1_I8P    !< Iteration, -1 if unknown.
   logical                       :: one_sided = .false.   !< A derivative was one-sided for want of ghosts.
   type(xh5f_object)             :: checkpoint            !< Its files.
   contains
      procedure, pass(self) :: parse          !< Read the options.
      procedure, pass(self) :: read           !< Read the checkpoint and make the rows.
      procedure, pass(self) :: default_using  !< `using` of the item without one.
      procedure, pass(self) :: default_style  !< Its style without one.
      procedure, pass(self) :: value_column   !< Column of the values.
      procedure, pass(self) :: has_values     !< Whether it holds values, not levels.
endtype mesh_item

contains
   recursive subroutine parse(self, tokens, i, symbols, host, iostat, iomsg)
   !< Read the options of the item, the token `i` the word `mesh`; `i` is then the first token that is none of them.
   class(mesh_item),              intent(inout) :: self      !< Item, its file set.
   type(token_object),            intent(in)    :: tokens(:) !< Tokens of the command.
   integer(I4P),                  intent(inout) :: i         !< Current token.
   type(symbols_object),          intent(inout) :: symbols   !< Variables and functions.
   class(expression_host),        intent(inout) :: host      !< Interpreter.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=:), allocatable                :: word      !< Option.
   character(len=:), allocatable                :: value     !< Its value.
   real(R8P), allocatable                       :: v(:)      !< Numbers.
   logical                                      :: listed    !< They are in parentheses.
   logical                                      :: found     !< A string variable.
   integer(I4P)                                 :: n         !< Tokens.
   integer(I4P)                                 :: a, k      !< Counters.

   iostat = 0_I4P
   iomsg = ''
   self%field = ''
   self%show = SHOW_SLICE
   self%is_los = .false.
   self%normal = 0_I4P
   self%nmirrors = 0_I4P
   self%mirror_axes = 0_I4P
   self%mirror_odd = .false.
   self%optical = OPT_NONE
   self%opt_mode = 'magnitude'
   self%opt_p1 = 0.0_R8P
   self%opt_p2 = 0.0_R8P
   self%opt_angle = 0.0_R8P
   self%opt_cutoff = -1.0_R8P
   self%opt_gamma = 1.0_R8P
   self%opt_blur = 0.0_R8P
   self%opt_grain = 0.0_R8P
   self%opt_vignette = 0.0_R8P
   self%opt_clip_lo = 1.0_R8P
   self%opt_clip_hi = -1.0_R8P
   self%opt_phase = 0.0_R8P
   self%opt_contrast = 1.0_R8P
   self%opt_spacing = 0.0_R8P
   self%opt_alt = .false.
   self%opt_invert = .false.
   self%opt_has_gain = .false.
   self%points = 0_I4P
   self%has_step = .false.
   self%stream_n = 18_I4P
   self%stream_cluster = 1.0_R8P
   self%stream_spacing = 0.0_R8P
   self%stream_dir = 'forward'
   self%lic_u = ''
   self%lic_v = ''
   self%lic_color = ''
   self%lic_palette = 'inferno'
   self%lic_length = 12_I4P
   self%lic_step = 0.5_R8P
   self%lic_seed = 20261231_I8P
   self%lic_contrast = 1.0_R8P
   n = size(tokens, kind=I4P)
   i = i + 1_I4P
   do while (i <= n)
      if (tokens(i)%kind == TOKEN_COMMA .or. tokens(i)%kind == TOKEN_STRING) exit
      word = tokens(i)%text
      select case (word)
      case ('step', 'ghosts', 'null', 'field', 'slice', 'los', 'mirror', 'optical', 'line', 'contour', 'streamlines', &
            'lic', 'points')
      case default
         exit
      endselect
      if (word == 'lic') then
         self%show = SHOW_LIC
         if (len_trim(self%field) == 0 .and. i + 2_I4P <= n) then
            if (tokens(i + 1_I4P)%kind /= TOKEN_COMMA .and. tokens(i + 2_I4P)%kind /= TOKEN_COMMA) then
               if (tokens(i + 1_I4P)%kind == TOKEN_STRING .or. &
                   (tokens(i + 1_I4P)%text /= 'length'   .and. tokens(i + 1_I4P)%text /= 'step'    .and. &
                    tokens(i + 1_I4P)%text /= 'seed'     .and. tokens(i + 1_I4P)%text /= 'contrast' .and. &
                    tokens(i + 1_I4P)%text /= 'color'    .and. tokens(i + 1_I4P)%text /= 'palette' .and. &
                    tokens(i + 1_I4P)%text /= 'ghosts'   .and. tokens(i + 1_I4P)%text /= 'null'    .and. &
                    tokens(i + 1_I4P)%text /= 'field'    .and. tokens(i + 1_I4P)%text /= 'slice'   .and. &
                    tokens(i + 1_I4P)%text /= 'mirror'   .and. tokens(i + 1_I4P)%text /= 'points')) then
                  self%lic_u = tokens(i + 1_I4P)%text
                  if (tokens(i + 1_I4P)%kind /= TOKEN_STRING) then
                     call symbols%string_of(self%lic_u, word, found)
                     if (found) self%lic_u = word
                  endif
                  self%lic_v = tokens(i + 2_I4P)%text
                  if (tokens(i + 2_I4P)%kind /= TOKEN_STRING) then
                     call symbols%string_of(self%lic_v, word, found)
                     if (found) self%lic_v = word
                  endif
                  self%field = trim(self%lic_u)//','//trim(self%lic_v)
                  i = i + 2_I4P
               endif
            endif
         endif
         do while (i < n)
            if (tokens(i + 1_I4P)%kind == TOKEN_COMMA .or. tokens(i + 1_I4P)%kind == TOKEN_STRING) exit
            select case (tokens(i + 1_I4P)%text)
            case ('length')
               if (i + 2_I4P > n) then
                  call fail('mesh: lic length needs a positive integer', iostat, iomsg) ; return
               endif
               i = i + 2_I4P
               call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
               if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) < 1.0_R8P) then
                  call fail('mesh: lic length needs a positive integer', iostat, iomsg) ; return
               endif
               self%lic_length = nint(v(1), I4P)
            case ('step')
               if (i + 2_I4P > n) then
                  call fail('mesh: lic step needs a positive number', iostat, iomsg) ; return
               endif
               i = i + 2_I4P
               call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
               if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) <= 0.0_R8P) then
                  call fail('mesh: lic step needs a positive number', iostat, iomsg) ; return
               endif
               self%lic_step = v(1)
            case ('seed')
               if (i + 2_I4P > n) then
                  call fail('mesh: lic seed needs an integer', iostat, iomsg) ; return
               endif
               i = i + 2_I4P
               call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
               if (iostat /= 0_I4P .or. size(v) /= 1) then
                  call fail('mesh: lic seed needs an integer', iostat, iomsg) ; return
               endif
               self%lic_seed = nint(v(1), I8P)
            case ('contrast')
               if (i + 2_I4P > n) then
                  call fail('mesh: lic contrast needs a number >= 0', iostat, iomsg) ; return
               endif
               i = i + 2_I4P
               call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
               if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) < 0.0_R8P) then
                  call fail('mesh: lic contrast needs a number >= 0', iostat, iomsg) ; return
               endif
               self%lic_contrast = v(1)
            case ('color')
               if (i + 2_I4P > n) then
                  call fail('mesh: lic color needs a scalar expression', iostat, iomsg) ; return
               endif
               i = i + 2_I4P
               self%lic_color = tokens(i)%text
               if (tokens(i)%kind /= TOKEN_STRING) then
                  call symbols%string_of(self%lic_color, word, found)
                  if (found) self%lic_color = word
               endif
            case ('palette')
               if (i + 2_I4P > n) then
                  call fail('mesh: lic palette needs a palette name', iostat, iomsg) ; return
               endif
               i = i + 2_I4P
               value = tokens(i)%text
               if (tokens(i)%kind /= TOKEN_STRING) then
                  call symbols%string_of(value, word, found)
                  if (found) value = word
               endif
               self%lic_palette = trim(value)
            case default
               exit
            endselect
         enddo
         i = i + 1_I4P
         cycle
      endif
      if (word == 'streamlines') then
         self%show = SHOW_STREAM
         do while (i < n)
            if (tokens(i + 1_I4P)%kind == TOKEN_COMMA .or. tokens(i + 1_I4P)%kind == TOKEN_STRING) exit
            select case (tokens(i + 1_I4P)%text)
            case ('n')
               if (i + 2_I4P > n) then
                  call fail('mesh: streamlines n needs a positive integer', iostat, iomsg)
                  return
               endif
               i = i + 2_I4P
               call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
               if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) < 1.0_R8P) then
                  call fail('mesh: streamlines n needs a positive integer', iostat, iomsg)
                  return
               endif
               self%stream_n = nint(v(1), I4P)
            case ('cluster')
               if (i + 2_I4P > n) then
                  call fail('mesh: streamlines cluster needs a positive exponent', iostat, iomsg)
                  return
               endif
               i = i + 2_I4P
               call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
               if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) <= 0.0_R8P) then
                  call fail('mesh: streamlines cluster needs a positive exponent', iostat, iomsg)
                  return
               endif
               self%stream_cluster = v(1)
            case ('spacing')
               if (i + 2_I4P > n) then
                  call fail('mesh: streamlines spacing needs a positive distance', iostat, iomsg)
                  return
               endif
               i = i + 2_I4P
               call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
               if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) <= 0.0_R8P) then
                  call fail('mesh: streamlines spacing needs a positive distance', iostat, iomsg)
                  return
               endif
               self%stream_spacing = v(1)
            case ('dir')
               if (i + 2_I4P > n) then
                  call fail('mesh: streamlines dir needs forward, backward or both', iostat, iomsg)
                  return
               endif
               i = i + 2_I4P
               select case (tokens(i)%text)
               case ('forward', 'backward', 'both')
                  self%stream_dir = tokens(i)%text
               case default
                  call fail('mesh: streamlines dir needs forward, backward or both, not '//tokens(i)%text, iostat, iomsg)
                  return
               endselect
            case default
               exit
            endselect
         enddo
         i = i + 1_I4P
         cycle
      endif
      if (i == n) then
         call fail('mesh: '//word//' needs a value', iostat, iomsg)
         return
      endif
      if (tokens(i + 1_I4P)%kind == TOKEN_COMMA) then
         call fail('mesh: '//word//' needs a value', iostat, iomsg)
         return
      endif
      i = i + 1_I4P
      value = tokens(i)%text
      select case (word)
      case ('step')
         self%has_step = .true.
         self%step = STEP_LAST
         if (value /= 'last') then
            call numbers(value, v, listed, symbols, host, iostat, iomsg)
            if (iostat /= 0_I4P) return
            if (size(v) /= 1 .or. v(1) < 0.0_R8P .or. v(1) > 1.0e15_R8P .or. abs(v(1) - anint(v(1))) > 0.0_R8P) then
               call fail('mesh: step takes an iteration or last, not '//value, iostat, iomsg)
               return
            endif
            self%step = nint(v(1), I8P)
         endif
      case ('ghosts')
         call numbers(value, v, listed, symbols, host, iostat, iomsg)
         if (iostat /= 0_I4P) return
         if (.not. (size(v) == 1 .or. size(v) == 3)) then
            call fail('mesh: ghosts takes the layers of every axis, or those of x, y and z: ghosts (3,3,0)', iostat, iomsg)
            return
         endif
         if (any(v < 0.0_R8P) .or. any(v > 1000.0_R8P) .or. any(abs(v - anint(v)) > 0.0_R8P)) then
            call fail('mesh: ghosts '//value//': a number of layers is expected', iostat, iomsg)
            return
         endif
         do a = 1_I4P, 3_I4P
            self%ghosts(:, a) = nint(v(min(a, size(v, kind=I4P))), I4P)
         enddo
         self%has_ghosts = .true.
      case ('null')
         self%null_axis = .false.
         if (value /= 'none') then
            if (verify(value, 'xyz') > 0) then
               call fail('mesh: null takes axes, x, yz, or none, not '//value, iostat, iomsg)
               return
            endif
            self%null_axis = [index(value, 'x') > 0, index(value, 'y') > 0, index(value, 'z') > 0]
         endif
         self%has_null = .true.
      case ('field')
         self%field = value
         if (tokens(i)%kind /= TOKEN_STRING) then
            ! a string variable holding the expression, else the word itself
            call symbols%string_of(value, word, found)
            if (found) self%field = word
         endif
      case ('slice')
         self%is_los = .false.
         self%normal = index('xyz', value, kind=I4P)
         if (len(value) /= 1 .or. self%normal == 0_I4P) then
            call fail('mesh: slice takes an axis, x, y or z, and a position, not '//value, iostat, iomsg)
            return
         endif
         if (i == n) then
            call fail('mesh: slice '//value//' needs a position', iostat, iomsg)
            return
         endif
         i = i + 1_I4P
         call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
         if (iostat /= 0_I4P) return
         if (size(v) /= 1) then
            call fail('mesh: slice '//value//' needs one position', iostat, iomsg)
            return
         endif
         self%position = v(1)
      case ('los')
         self%is_los = .true.
         self%normal = index('xyz', value, kind=I4P)
         if (len(value) /= 1 .or. self%normal == 0_I4P) then
            call fail('mesh: los takes an integration axis, x, y or z, not '//value, iostat, iomsg)
            return
         endif
      case ('mirror')
         a = index('xyz', value, kind=I4P)
         if (len(value) /= 1 .or. a == 0_I4P) then
            call fail('mesh: mirror takes an axis, x, y or z, not '//value, iostat, iomsg)
            return
         endif
         if (self%nmirrors >= 2_I4P) then
            call fail('mesh: at most two mirror axes supported', iostat, iomsg)
            return
         endif
         self%nmirrors = self%nmirrors + 1_I4P
         self%mirror_axes(self%nmirrors) = a
         self%mirror_odd(self%nmirrors) = .false.
         if (i < n) then
            if (tokens(i + 1_I4P)%text == 'even') then
               i = i + 1_I4P
            elseif (tokens(i + 1_I4P)%text == 'odd') then
               self%mirror_odd(self%nmirrors) = .true.
               i = i + 1_I4P
            endif
         endif
      case ('optical')
         select case (value)
         case ('shadowgraph')
            self%optical = OPT_SHADOW
            self%opt_mode = 'linear'
            self%opt_alt = .false. ; self%opt_p1 = 1.6_R8P ; self%opt_p2 = 0.0_R8P
            self%opt_has_gain = .false. ; self%opt_clip_lo = 1.0_R8P ; self%opt_clip_hi = -1.0_R8P
            do while (i < n)
               if (tokens(i + 1_I4P)%kind == TOKEN_COMMA .or. tokens(i + 1_I4P)%kind == TOKEN_STRING) exit
               select case (tokens(i + 1_I4P)%text)
               case ('tanh')
                  self%opt_mode = 'tanh' ; self%opt_alt = .true. ; i = i + 1_I4P
                  if (i < n .and. tokens(i + 1_I4P)%kind /= TOKEN_COMMA) then
                     call numbers(tokens(i + 1_I4P)%text, v, listed, symbols, host, iostat, iomsg)
                     if (iostat == 0_I4P .and. size(v) == 1) then
                        self%opt_p1 = v(1) ; self%opt_has_gain = .true. ; i = i + 1_I4P
                     else
                        iostat = 0_I4P ; iomsg = ''
                     endif
                  endif
               case ('tone')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical shadowgraph tone needs linear, tanh or log1p', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  select case (tokens(i)%text)
                  case ('linear', 'tanh', 'log1p')
                     self%opt_mode = tokens(i)%text
                     self%opt_alt = (tokens(i)%text == 'tanh')
                  case default
                     call fail('mesh: optical shadowgraph tone unknown: '//tokens(i)%text, iostat, iomsg) ; return
                  endselect
               case ('gain')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical shadowgraph gain needs one number', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1) then
                     call fail('mesh: optical shadowgraph gain needs one number', iostat, iomsg) ; return
                  endif
                  self%opt_p1 = v(1) ; self%opt_has_gain = .true.
               case ('blur')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical shadowgraph blur needs a sigma >= 0', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) < 0.0_R8P) then
                     call fail('mesh: optical shadowgraph blur needs a sigma >= 0', iostat, iomsg) ; return
                  endif
                  self%opt_blur = v(1)
               case ('invert')
                  i = i + 1_I4P ; self%opt_invert = .true.
               case ('grain')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical shadowgraph grain needs an amplitude >= 0', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) < 0.0_R8P) then
                     call fail('mesh: optical shadowgraph grain needs an amplitude >= 0', iostat, iomsg) ; return
                  endif
                  self%opt_grain = v(1)
               case ('vignette')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical shadowgraph vignette needs a strength >= 0', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) < 0.0_R8P) then
                     call fail('mesh: optical shadowgraph vignette needs a strength >= 0', iostat, iomsg) ; return
                  endif
                  self%opt_vignette = v(1)
               case ('clip')
                  if (i + 3_I4P > n) then
                     call fail('mesh: optical shadowgraph clip needs LO HI percentiles', iostat, iomsg) ; return
                  endif
                  call numbers(tokens(i + 2_I4P)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1) then
                     call fail('mesh: optical shadowgraph clip needs LO HI percentiles', iostat, iomsg) ; return
                  endif
                  self%opt_clip_lo = v(1)
                  call numbers(tokens(i + 3_I4P)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1) then
                     call fail('mesh: optical shadowgraph clip needs LO HI percentiles', iostat, iomsg) ; return
                  endif
                  self%opt_clip_hi = v(1)
                  i = i + 3_I4P
               case default
                  exit
               endselect
            enddo
         case ('schlieren')
            self%optical = OPT_SCHLIER
            self%opt_mode = 'magnitude'
            self%opt_alt = .false. ; self%opt_p1 = 6.0_R8P ; self%opt_p2 = 99.7_R8P
            self%opt_has_gain = .false. ; self%opt_clip_lo = 1.0_R8P ; self%opt_clip_hi = -1.0_R8P
            do while (i < n)
               if (tokens(i + 1_I4P)%kind == TOKEN_COMMA .or. tokens(i + 1_I4P)%kind == TOKEN_STRING) exit
               select case (tokens(i + 1_I4P)%text)
               case ('gain')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical schlieren gain needs one number', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1) then
                     call fail('mesh: optical schlieren gain needs one number', iostat, iomsg) ; return
                  endif
                  self%opt_p1 = v(1) ; self%opt_has_gain = .true.
               case ('knife')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical schlieren knife needs an angle in degrees', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1) then
                     call fail('mesh: optical schlieren knife needs an angle in degrees', iostat, iomsg) ; return
                  endif
                  self%opt_mode = 'knife' ; self%opt_angle = v(1)
               case ('mode')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical schlieren mode needs knife, magnitude, darkfield or rainbow', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  select case (tokens(i)%text)
                  case ('knife', 'magnitude', 'darkfield', 'rainbow')
                     self%opt_mode = tokens(i)%text
                  case default
                     call fail('mesh: optical schlieren mode unknown: '//tokens(i)%text, iostat, iomsg) ; return
                  endselect
               case ('darkfield')
                  i = i + 1_I4P ; self%opt_mode = 'darkfield'
               case ('rainbow')
                  i = i + 1_I4P ; self%opt_mode = 'rainbow'
               case ('linear')
                  i = i + 1_I4P ; self%opt_alt = .true.
               case ('invert')
                  i = i + 1_I4P ; self%opt_invert = .true.
               case ('cutoff')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical schlieren cutoff needs a number in [0, 1]', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1) then
                     call fail('mesh: optical schlieren cutoff needs one number', iostat, iomsg) ; return
                  endif
                  self%opt_cutoff = v(1)
               case ('gamma')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical schlieren gamma needs a positive number', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) <= 0.0_R8P) then
                     call fail('mesh: optical schlieren gamma needs a positive number', iostat, iomsg) ; return
                  endif
                  self%opt_gamma = v(1)
               case ('blur')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical schlieren blur needs a sigma >= 0', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) < 0.0_R8P) then
                     call fail('mesh: optical schlieren blur needs a sigma >= 0', iostat, iomsg) ; return
                  endif
                  self%opt_blur = v(1)
               case ('grain')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical schlieren grain needs an amplitude >= 0', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) < 0.0_R8P) then
                     call fail('mesh: optical schlieren grain needs an amplitude >= 0', iostat, iomsg) ; return
                  endif
                  self%opt_grain = v(1)
               case ('vignette')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical schlieren vignette needs a strength in [0, 1]', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) < 0.0_R8P) then
                     call fail('mesh: optical schlieren vignette needs a strength >= 0', iostat, iomsg) ; return
                  endif
                  self%opt_vignette = v(1)
               case ('clip')
                  if (i + 3_I4P > n) then
                     call fail('mesh: optical schlieren clip needs LO HI percentiles', iostat, iomsg) ; return
                  endif
                  call numbers(tokens(i + 2_I4P)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1) then
                     call fail('mesh: optical schlieren clip needs LO HI percentiles', iostat, iomsg) ; return
                  endif
                  self%opt_clip_lo = v(1)
                  call numbers(tokens(i + 3_I4P)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1) then
                     call fail('mesh: optical schlieren clip needs LO HI percentiles', iostat, iomsg) ; return
                  endif
                  self%opt_clip_hi = v(1)
                  i = i + 3_I4P
               case default
                  exit
               endselect
            enddo
         case ('interferogram')
            self%optical = OPT_INTERF
            self%opt_mode = 'infinite'
            self%opt_p1 = 0.1_R8P ; self%opt_p2 = 1.4_R8P
            self%opt_angle = 90.0_R8P ; self%opt_spacing = 0.0_R8P
            self%opt_phase = 0.0_R8P ; self%opt_contrast = 1.0_R8P
            do while (i < n)
               if (tokens(i + 1_I4P)%kind == TOKEN_COMMA .or. tokens(i + 1_I4P)%kind == TOKEN_STRING) exit
               select case (tokens(i + 1_I4P)%text)
               case ('fringe')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical interferogram fringe needs a positive step', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) <= 0.0_R8P) then
                     call fail('mesh: optical interferogram fringe needs a positive step', iostat, iomsg) ; return
                  endif
                  self%opt_p1 = v(1)
               case ('ref')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical interferogram ref needs a reference density', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1) then
                     call fail('mesh: optical interferogram ref needs a reference density', iostat, iomsg) ; return
                  endif
                  self%opt_p2 = v(1)
               case ('finite')
                  i = i + 1_I4P ; self%opt_mode = 'finite'
               case ('carrier_spacing', 'spacing')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical interferogram carrier_spacing needs a positive length', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) <= 0.0_R8P) then
                     call fail('mesh: optical interferogram carrier_spacing needs a positive length', iostat, iomsg) ; return
                  endif
                  self%opt_mode = 'finite' ; self%opt_spacing = v(1)
               case ('carrier_angle', 'angle')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical interferogram carrier_angle needs an angle in degrees', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1) then
                     call fail('mesh: optical interferogram carrier_angle needs an angle in degrees', iostat, iomsg) ; return
                  endif
                  self%opt_mode = 'finite' ; self%opt_angle = v(1)
               case ('phase')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical interferogram phase needs an angle in radians', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1) then
                     call fail('mesh: optical interferogram phase needs an angle in radians', iostat, iomsg) ; return
                  endif
                  self%opt_phase = v(1)
               case ('contrast')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical interferogram contrast needs a value in [0, 1]', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) < 0.0_R8P .or. v(1) > 1.0_R8P) then
                     call fail('mesh: optical interferogram contrast needs a value in [0, 1]', iostat, iomsg) ; return
                  endif
                  self%opt_contrast = v(1)
               case ('invert')
                  i = i + 1_I4P ; self%opt_invert = .true.
               case ('blur')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical interferogram blur needs a sigma >= 0', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) < 0.0_R8P) then
                     call fail('mesh: optical interferogram blur needs a sigma >= 0', iostat, iomsg) ; return
                  endif
                  self%opt_blur = v(1)
               case ('grain')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical interferogram grain needs an amplitude >= 0', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) < 0.0_R8P) then
                     call fail('mesh: optical interferogram grain needs an amplitude >= 0', iostat, iomsg) ; return
                  endif
                  self%opt_grain = v(1)
               case ('vignette')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical interferogram vignette needs a strength >= 0', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) < 0.0_R8P) then
                     call fail('mesh: optical interferogram vignette needs a strength >= 0', iostat, iomsg) ; return
                  endif
                  self%opt_vignette = v(1)
               case default
                  exit
               endselect
            enddo
         case ('bos')
            self%optical = OPT_BOS
            self%opt_mode = 'flow'
            self%opt_p1 = 1.0_R8P ; self%opt_p2 = 1.0_R8P
            self%opt_blur = 1.5_R8P ; self%opt_cutoff = 0.08_R8P
            self%opt_seed = 2718281828_I8P
            do while (i < n)
               if (tokens(i + 1_I4P)%kind == TOKEN_COMMA .or. tokens(i + 1_I4P)%kind == TOKEN_STRING) exit
               select case (tokens(i + 1_I4P)%text)
               case ('standoff')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical bos standoff needs a positive distance', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) <= 0.0_R8P) then
                     call fail('mesh: optical bos standoff needs a positive distance', iostat, iomsg) ; return
                  endif
                  self%opt_p1 = v(1)
               case ('gd', 'k')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical bos gd needs a positive constant', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) <= 0.0_R8P) then
                     call fail('mesh: optical bos gd needs a positive constant', iostat, iomsg) ; return
                  endif
                  self%opt_p2 = v(1)
               case ('dot_radius', 'radius')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical bos dot_radius needs a positive radius', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) <= 0.0_R8P) then
                     call fail('mesh: optical bos dot_radius needs a positive radius', iostat, iomsg) ; return
                  endif
                  self%opt_blur = v(1)
               case ('density')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical bos density needs a value in (0, 0.4]', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1 .or. v(1) <= 0.0_R8P .or. v(1) > 0.4_R8P) then
                     call fail('mesh: optical bos density needs a value in (0, 0.4]', iostat, iomsg) ; return
                  endif
                  self%opt_cutoff = v(1)
               case ('seed')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical bos seed needs an integer', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
                  if (iostat /= 0_I4P .or. size(v) /= 1) then
                     call fail('mesh: optical bos seed needs an integer', iostat, iomsg) ; return
                  endif
                  self%opt_seed = nint(v(1), I8P)
               case ('mode')
                  if (i + 2_I4P > n) then
                     call fail('mesh: optical bos mode needs flow, ref, diff or disp', iostat, iomsg) ; return
                  endif
                  i = i + 2_I4P
                  select case (tokens(i)%text)
                  case ('flow', 'ref', 'diff', 'disp')
                     self%opt_mode = tokens(i)%text
                  case default
                     call fail('mesh: optical bos mode unknown: '//tokens(i)%text, iostat, iomsg) ; return
                  endselect
               case default
                  exit
               endselect
            enddo
         case default
            call fail('mesh: optical takes shadowgraph, schlieren, interferogram or bos, not '//value, iostat, iomsg)
            return
         endselect
      case ('line')
         self%show = SHOW_LINE
         self%ends = 0.0_R8P
         do k = 1_I4P, 2_I4P
            if (k == 2_I4P) then
               i = i + 1_I4P
               if (i < n) then
                  if (tokens(i)%text == 'to') i = i + 1_I4P
               endif
               if (i > n) then
                  call fail('mesh: line needs two points: line (0,0.5) to (1,0.5)', iostat, iomsg)
                  return
               endif
            endif
            call numbers(tokens(i)%text, v, listed, symbols, host, iostat, iomsg)
            if (iostat /= 0_I4P) return
            if (.not. listed .or. size(v) < 2 .or. size(v) > 3) then
               call fail('mesh: line needs two points of two or three coordinates: line (0,0.5) to (1,0.5)', iostat, iomsg)
               return
            endif
            self%ends(1:size(v), k) = v
         enddo
      case ('contour')
         self%show = SHOW_CONTOUR
         call numbers(value, v, listed, symbols, host, iostat, iomsg)
         if (iostat /= 0_I4P) return
         if (listed) then
            self%contour%levels_kind = LEVELS_DISCRETE
            if (allocated(self%contour%list)) deallocate(self%contour%list)
            allocate(self%contour%list(size(v)))
            self%contour%list = v
         else
            if (v(1) < 1.0_R8P .or. v(1) > 1000.0_R8P) then
               call fail('mesh: contour takes levels, contour (0.5, 1), or about how many, contour 8', iostat, iomsg)
               return
            endif
            self%contour%levels_kind = LEVELS_AUTO
            self%contour%levels = nint(v(1), I4P)
         endif
      case ('points')
         call numbers(value, v, listed, symbols, host, iostat, iomsg)
         if (iostat /= 0_I4P) return
         if (size(v) /= 1 .or. v(1) < 1.0_R8P .or. v(1) > 1.0e6_R8P) then
            call fail('mesh: points '//value//': a number of points is expected', iostat, iomsg)
            return
         endif
         self%points = nint(v(1), I4P)
      endselect
      i = i + 1_I4P
   enddo
   if (len_trim(self%field) == 0) call fail('mesh: what to show is missing: field '//"'r'", iostat, iomsg)
   endsubroutine parse

   recursive subroutine read(self, symbols, host, degrees, iostat, iomsg)
   !< Read what the item needs of the checkpoint and make its rows.
   class(mesh_item),              intent(inout) :: self       !< Item.
   type(symbols_object),          intent(in)    :: symbols    !< Variables and functions.
   class(expression_host),        intent(inout) :: host       !< Interpreter.
   logical,                       intent(in)    :: degrees    !< Angles in degrees.
   integer(I4P),                  intent(out)   :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg      !< Error message.
   type(mesh_object)                            :: mesh       !< Mesh.
   type(field_expression)                       :: expression !< Field.
   type(mesh_plane)                             :: plane      !< Slice.
   type(mesh_line)                              :: line       !< Line.
   integer(I4P)                                 :: points     !< Points.
   integer(I4P)                                 :: vtk_step   !< VTK 1-based step (0 = last).
   logical                                      :: vtk_source !< Input is a VTK XML/VTKHDF file.
   character(len=:), allocatable                :: file       !< File of the checkpoint found.
   integer(I8P)                                 :: found      !< Its iteration.

   self%iteration = -1_I8P
   vtk_source = is_vtk_file(self%file)
   if (vtk_source) then
      if (is_unstructured_vtk(self%file)) then
         call read_unstructured(self, symbols, degrees, iostat, iomsg)
         if (iostat /= 0_I4P) iomsg = self%file//': '//iomsg
         return
      endif
      vtk_step = 0_I4P
      if (self%has_step .and. self%step /= STEP_LAST) vtk_step = int(self%step, I4P)
      if (self%has_ghosts .and. self%has_null) then
         call read_vtk(self%file, mesh, iostat, iomsg, step=vtk_step, ghosts=self%ghosts, null_axis=self%null_axis)
      elseif (self%has_ghosts) then
         call read_vtk(self%file, mesh, iostat, iomsg, step=vtk_step, ghosts=self%ghosts)
      elseif (self%has_null) then
         call read_vtk(self%file, mesh, iostat, iomsg, step=vtk_step, null_axis=self%null_axis)
      else
         call read_vtk(self%file, mesh, iostat, iomsg, step=vtk_step)
      endif
      if (iostat /= 0_I4P) return
      if (allocated(self%checkpoint%files)) deallocate(self%checkpoint%files)
      allocate(self%checkpoint%files(1))
      self%checkpoint%files(1) = self%file
      self%time = mesh%time
      self%iteration = mesh%iteration
   else
      if (self%has_step) then
         call find_step(self%file, self%step, file, found, iostat, iomsg)
         if (iostat /= 0_I4P) return
         self%file = file
         self%iteration = found ! known even if the reading fails: a watch then waits for the next one
      endif
      if (self%has_ghosts .and. self%has_null) then
         call self%checkpoint%open(self%file, mesh, self%ghosts, self%null_axis, iostat, iomsg)
      elseif (self%has_ghosts) then
         call self%checkpoint%open(self%file, mesh, self%ghosts, iostat=iostat, iomsg=iomsg)
      else
         call self%checkpoint%open(self%file, mesh, iostat=iostat, iomsg=iomsg)
      endif
      if (iostat /= 0_I4P) return
      self%time = mesh%time
      self%iteration = mesh%iteration
      if (self%has_step) self%iteration = found
   endif
   if (self%show == SHOW_STREAM) then
      call read_streamlines(self, mesh, symbols, host, degrees, vtk_source, iostat, iomsg)
      if (iostat /= 0_I4P) iomsg = self%file//': '//iomsg
      return
   endif
   if (self%show == SHOW_LIC) then
      call read_lic(self, mesh, symbols, host, degrees, vtk_source, iostat, iomsg)
      if (iostat /= 0_I4P) iomsg = self%file//': '//iomsg
      return
   endif
   call expression%compile(self%field, mesh, iostat, iomsg, symbols=symbols, degrees=degrees)
   if (iostat /= 0_I4P) then
      iomsg = self%file//': field '//self%field//': '//iomsg
      return
   endif
   points = self%points
   if (self%show == SHOW_LINE) then
      if (points > 0_I4P) then
         call line%plan(mesh, self%ends(:, 1), self%ends(:, 2), points, iostat, iomsg)
      else
         call line%plan(mesh, self%ends(:, 1), self%ends(:, 2), iostat=iostat, iomsg=iomsg)
      endif
      if (iostat == 0_I4P .and. .not. vtk_source) call self%checkpoint%load(mesh, expression%needs(), line%cut, iostat, iomsg)
      if (iostat == 0_I4P) call sample_line(mesh, expression, line, iostat, iomsg, host)
      if (iostat == 0_I4P) call line_rows(line, self%rows)
      self%block = 0_I4P
   else
      if (points == 0_I4P) points = 2048_I4P
      if (points > MOST_PLANE) then
         call fail('mesh: points: at most '//int_str(int(MOST_PLANE, I8P))//' along an axis of a plane', iostat, iomsg)
         return
      endif
      if (self%is_los) then
         if (self%points > 0_I4P) then
            call plane%plan_los(mesh, self%normal, points, iostat, iomsg)
         else
            call plane%plan_los(mesh, self%normal, iostat=iostat, iomsg=iomsg)
         endif
         if (iostat == 0_I4P .and. .not. vtk_source) call self%checkpoint%load(mesh, expression%needs(), plane%cut, iostat, iomsg)
         if (iostat == 0_I4P) call accumulate_plane_los(mesh, expression, plane, iostat, iomsg, host)
      else
         if (self%normal > 0_I4P) then
            call plane%plan(mesh, self%normal, self%position, points, iostat, iomsg)
         else
            call plane%plan(mesh, points=points, iostat=iostat, iomsg=iomsg)
         endif
         if (iostat == 0_I4P .and. .not. vtk_source) call self%checkpoint%load(mesh, expression%needs(), plane%cut, iostat, iomsg)
         if (iostat == 0_I4P) call paint_plane(mesh, expression, plane, iostat, iomsg, host)
      endif
      if (iostat == 0_I4P) then
         do vtk_step = 1_I4P, self%nmirrors
            call plane%mirror(self%mirror_axes(vtk_step), self%mirror_odd(vtk_step), iostat, iomsg)
            if (iostat /= 0_I4P) exit
         enddo
      endif
      if (iostat == 0_I4P) then
         block
            logical                :: has_rgb
            real(R8P), allocatable :: rr(:,:), gg(:,:), bb(:,:)
            has_rgb = .false.
            if (self%optical /= OPT_NONE) call apply_optical_filter(self, plane, has_rgb, rr, gg, bb)
            if (self%show == SHOW_CONTOUR) then
               call contour_rows(plane, self%contour, self%rows)
               self%block = 0_I4P
            elseif (has_rgb) then
               call plane_rgb_rows(plane, rr, gg, bb, self%rows)
               self%block = plane%n(1)
            else
               call plane_rows(plane, self%rows)
               self%block = plane%n(1)
            endif
         endblock
      endif
   endif
   if (iostat /= 0_I4P) iomsg = self%file//': '//iomsg
   self%one_sided = expression%one_sided
   endsubroutine read

   pure function default_using(self) result(spec)
   !< The `using` of the item without one.
   class(mesh_item), intent(in)  :: self !< Item.
   character(len=:), allocatable :: spec !< Columns.

   select case (self%show)
   case (SHOW_LINE)
      spec = '4:5'
   case (SHOW_CONTOUR, SHOW_STREAM)
      spec = '1:2'
   case (SHOW_LIC)
      if (len_trim(self%lic_color) > 0) then
         spec = '1:2:3:4:5'
      else
         spec = '1:2:3'
      endif
   case default
      if (self%optical == OPT_SCHLIER .and. trim(self%opt_mode) == 'rainbow') then
         spec = '1:2:3:4:5'
      else
         spec = '1:2:3'
      endif
   endselect
   endfunction default_using

   pure function default_style(self) result(style)
   !< The style of the item without one.
   class(mesh_item), intent(in)  :: self  !< Item.
   character(len=:), allocatable :: style !< Style.

   style = 'lines'
   if (self%show == SHOW_SLICE) then
      if (self%optical == OPT_SCHLIER .and. trim(self%opt_mode) == 'rainbow') then
         style = 'rgbimage'
      else
         style = 'image'
      endif
   elseif (self%show == SHOW_LIC) then
      if (len_trim(self%lic_color) > 0) then
         style = 'rgbimage'
      else
         style = 'image'
      endif
   endif
   endfunction default_style

   pure function has_values(self) result(yes)
   !< Whether the rows hold values of the field: those of contours hold levels.
   class(mesh_item), intent(in) :: self !< Item.
   logical                      :: yes  !< They do.

   yes = self%show /= SHOW_CONTOUR .and. self%show /= SHOW_STREAM
   endfunction has_values

   pure function value_column(self) result(column)
   !< The column of the values.
   class(mesh_item), intent(in) :: self   !< Item.
   integer(I4P)                 :: column !< Column.

   column = merge(5_I4P, 3_I4P, self%show == SHOW_LINE)
   endfunction value_column

   pure subroutine plane_rows(plane, rows)
   !< The points of a slice: x, y, value.
   type(mesh_plane),       intent(in)  :: plane     !< Slice.
   real(R8P), allocatable, intent(out) :: rows(:,:) !< Rows.
   real(R8P), allocatable              :: x(:), y(:) !< Coordinates.
   integer(I4P)                        :: i, j, r   !< Counters.

   x = plane%x(1_I4P)
   y = plane%x(2_I4P)
   allocate(rows(3, size(x) * size(y)))
   r = 0_I4P
   do j = 1_I4P, size(y, kind=I4P)
      do i = 1_I4P, size(x, kind=I4P)
         r = r + 1_I4P
         rows(1, r) = x(i)
         rows(2, r) = y(j)
         rows(3, r) = plane%values(i, j)
      enddo
   enddo
   endsubroutine plane_rows

   pure subroutine plane_rgb_rows(plane, rr, gg, bb, rows)
   !< The points of an RGB slice: x, y, r, g, b (0..255).
   type(mesh_plane),       intent(in)  :: plane                !< Slice geometry.
   real(R8P),              intent(in)  :: rr(:,:), gg(:,:), bb(:,:) !< RGB channels `[0, 1]`.
   real(R8P), allocatable, intent(out) :: rows(:,:)            !< Rows `(5, nx*ny)`.
   real(R8P), allocatable              :: x(:), y(:)           !< Coordinates.
   integer(I4P)                        :: i, j, r              !< Counters.

   x = plane%x(1_I4P)
   y = plane%x(2_I4P)
   allocate(rows(5, size(x) * size(y)))
   r = 0_I4P
   do j = 1_I4P, size(y, kind=I4P)
      do i = 1_I4P, size(x, kind=I4P)
         r = r + 1_I4P
         rows(1, r) = x(i)
         rows(2, r) = y(j)
         rows(3, r) = 255.0_R8P * min(max(rr(i, j), 0.0_R8P), 1.0_R8P)
         rows(4, r) = 255.0_R8P * min(max(gg(i, j), 0.0_R8P), 1.0_R8P)
         rows(5, r) = 255.0_R8P * min(max(bb(i, j), 0.0_R8P), 1.0_R8P)
      enddo
   enddo
   endsubroutine plane_rgb_rows

   pure subroutine plane_gradient_2d(vals, spacing, gx, gy)
   !< Compute central-difference 2D gradient `(gx, gy)` of `vals(nx, ny)` (one-sided at edges, NaN-safe).
   real(R8P),              intent(in)  :: vals(:,:)
   real(R8P),              intent(in)  :: spacing(2)
   real(R8P), allocatable, intent(out) :: gx(:,:), gy(:,:)
   integer(I4P)                        :: nx, ny, i, j, im, ip, jm, jp
   real(R8P)                           :: dx, dy

   nx = size(vals, 1, kind=I4P) ; ny = size(vals, 2, kind=I4P)
   dx = max(spacing(1), 1.0e-30_R8P) ; dy = max(spacing(2), 1.0e-30_R8P)
   allocate(gx(nx, ny), gy(nx, ny))
   gx = 0.0_R8P ; gy = 0.0_R8P
   do j = 1_I4P, ny
      jm = max(1_I4P, j - 1_I4P) ; jp = min(ny, j + 1_I4P)
      do i = 1_I4P, nx
         if (.not. ieee_is_finite(vals(i, j))) then
            gx(i, j) = vals(i, j) ; gy(i, j) = vals(i, j)
            cycle
         endif
         im = max(1_I4P, i - 1_I4P) ; ip = min(nx, i + 1_I4P)
         if (ip > im .and. ieee_is_finite(vals(ip, j)) .and. ieee_is_finite(vals(im, j))) then
            gx(i, j) = (vals(ip, j) - vals(im, j)) / (real(ip - im, R8P) * dx)
         endif
         if (jp > jm .and. ieee_is_finite(vals(i, jp)) .and. ieee_is_finite(vals(i, jm))) then
            gy(i, j) = (vals(i, jp) - vals(i, jm)) / (real(jp - jm, R8P) * dy)
         endif
      enddo
   enddo
   endsubroutine plane_gradient_2d

   subroutine apply_optical_filter(self, plane, has_rgb, rr, gg, bb)
   !< Apply the configured optical preset on `plane` (producing grayscale `plane%values` or RGB channels).
   class(mesh_item),       intent(in)    :: self
   type(mesh_plane),       intent(inout) :: plane
   logical,                intent(out)   :: has_rgb
   real(R8P), allocatable, intent(out)   :: rr(:,:), gg(:,:), bb(:,:)
   real(R8P), allocatable                :: filtered(:,:), gx(:,:), gy(:,:)
   real(R8P)                             :: cut_v, gain_v, hi_v

   has_rgb = .false.
   select case (self%optical)
   case (OPT_SHADOW)
      gain_v = merge(self%opt_p1, merge(8.0_R8P, 1.6_R8P, trim(self%opt_mode) == 'log1p'), self%opt_has_gain)
      hi_v   = merge(self%opt_clip_hi, merge(99.0_R8P, 99.3_R8P, trim(self%opt_mode) == 'linear'), self%opt_clip_hi > 0.0_R8P)
      call shadowgraph_filter(plane%values, filtered, clip_lo=self%opt_clip_lo, clip_hi=hi_v, &
                              gain=gain_v, blur_sigma=self%opt_blur, tone=trim(self%opt_mode), &
                              invert=self%opt_invert, grain=self%opt_grain, vignette_strength=self%opt_vignette)
      call move_alloc(filtered, plane%values)

   case (OPT_SCHLIER)
      select case (trim(self%opt_mode))
      case ('knife', 'darkfield')
         call plane_gradient_2d(plane%values, plane%spacing, gx, gy)
         if (trim(self%opt_mode) == 'knife') then
            cut_v  = merge(self%opt_cutoff, 0.5_R8P, self%opt_cutoff >= 0.0_R8P)
            gain_v = merge(self%opt_p1, 1.6_R8P, self%opt_has_gain)
            hi_v   = merge(self%opt_clip_hi, 99.0_R8P, self%opt_clip_hi > 0.0_R8P)
         else
            cut_v  = merge(self%opt_cutoff, 0.05_R8P, self%opt_cutoff >= 0.0_R8P)
            gain_v = merge(self%opt_p1, 6.0_R8P, self%opt_has_gain)
            hi_v   = merge(self%opt_clip_hi, 99.7_R8P, self%opt_clip_hi > 0.0_R8P)
         endif
         call schlieren_directional(gx, gy, filtered, knife_angle=self%opt_angle, mode=trim(self%opt_mode), &
                                    cutoff=cut_v, exp_map=(.not. self%opt_alt), gain=gain_v, gamma=self%opt_gamma, &
                                    clip_lo=self%opt_clip_lo, clip_hi=hi_v, invert=self%opt_invert, &
                                    blur_sigma=self%opt_blur, grain=self%opt_grain, vignette_strength=self%opt_vignette)
         call move_alloc(filtered, plane%values)

      case ('rainbow')
         call plane_gradient_2d(plane%values, plane%spacing, gx, gy)
         cut_v  = merge(self%opt_cutoff, 0.0_R8P, self%opt_cutoff >= 0.0_R8P)
         gain_v = merge(self%opt_p1, 4.0_R8P, self%opt_has_gain)
         hi_v   = merge(self%opt_clip_hi, 99.5_R8P, self%opt_clip_hi > 0.0_R8P)
         call schlieren_rainbow(gx, gy, rr, gg, bb, gain=gain_v, cutoff=cut_v, gamma=self%opt_gamma, clip_hi=hi_v, &
                                blur_sigma=self%opt_blur, grain=self%opt_grain, vignette_strength=self%opt_vignette, &
                                invert=self%opt_invert)
         has_rgb = .true.

      case default ! 'magnitude'
         cut_v = merge(self%opt_cutoff, 0.0_R8P, self%opt_cutoff >= 0.0_R8P)
         hi_v  = merge(self%opt_clip_hi, merge(99.0_R8P, 99.7_R8P, self%opt_alt), self%opt_clip_hi > 0.0_R8P)
         call schlieren_filter(plane%values, filtered, exp_map=(.not. self%opt_alt), gain=self%opt_p1, &
                               clip_lo=self%opt_clip_lo, clip_hi=hi_v, cutoff=cut_v, gamma=self%opt_gamma, &
                               invert=self%opt_invert, blur_sigma=self%opt_blur, grain=self%opt_grain, &
                               vignette_strength=self%opt_vignette)
         call move_alloc(filtered, plane%values)
      endselect

   case (OPT_INTERF)
      if (trim(self%opt_mode) == 'finite') then
         block
            real(R8P), allocatable :: xa(:), ya(:)
            real(R8P)              :: sp_v
            xa = plane%x(1_I4P) ; ya = plane%x(2_I4P)
            sp_v = self%opt_spacing
            if (sp_v <= 0.0_R8P) sp_v = 0.08_R8P * max(real(plane%n(1), R8P) * plane%spacing(1), &
                                                       real(plane%n(2), R8P) * plane%spacing(2))
            call interferogram_finite(plane%values, xa, ya, self%opt_p1, self%opt_p2, sp_v, filtered, &
                                      carrier_angle=self%opt_angle, phase_shift=self%opt_phase, &
                                      contrast=self%opt_contrast, invert=self%opt_invert, blur_sigma=self%opt_blur, &
                                      grain=self%opt_grain, vignette_strength=self%opt_vignette)
         endblock
      else
         call interferogram_filter(plane%values, self%opt_p1, self%opt_p2, filtered, phase_shift=self%opt_phase, &
                                   contrast=self%opt_contrast, invert=self%opt_invert, blur_sigma=self%opt_blur, &
                                   grain=self%opt_grain, vignette_strength=self%opt_vignette)
      endif
      call move_alloc(filtered, plane%values)

   case (OPT_BOS)
      block
         real(R8P), allocatable :: bg_ref(:,:), du_b(:,:), dv_b(:,:)
         integer(I4P)           :: nbx, nby
         nbx = size(plane%values, 1, kind=I4P) ; nby = size(plane%values, 2, kind=I4P)
         call bos_background_pattern(nbx, nby, bg_ref, dot_radius=self%opt_blur, density=self%opt_cutoff, &
                                     seed=self%opt_seed)
         if (trim(self%opt_mode) == 'ref') then
            call move_alloc(bg_ref, plane%values)
         else
            call plane_gradient_2d(plane%values, plane%spacing, gx, gy)
            call bos_from_deflections(self%opt_p2 * gx, self%opt_p2 * gy, self%opt_p1, &
                                      plane%spacing(1), plane%spacing(2), bg_ref, filtered, du=du_b, dv=dv_b)
            select case (trim(self%opt_mode))
            case ('diff')
               plane%values = abs(filtered - bg_ref)
            case ('disp')
               plane%values = hypot(du_b, dv_b)
            case default ! 'flow'
               call move_alloc(filtered, plane%values)
            endselect
         endif
      endblock
   endselect
   endsubroutine apply_optical_filter

   pure subroutine line_rows(line, rows)
   !< The points of a line: x, y, z, distance, value.
   type(mesh_line),        intent(in)  :: line      !< Line.
   real(R8P), allocatable, intent(out) :: rows(:,:) !< Rows.
   integer(I4P)                        :: r         !< Counter.

   allocate(rows(5, line%n))
   do r = 1_I4P, line%n
      rows(1:3, r) = line%p(:, r)
      rows(4, r) = line%s(r)
      rows(5, r) = line%values(r)
   enddo
   endsubroutine line_rows

   subroutine contour_rows(plane, settings, rows)
   !< The contour lines of a slice: x, y, level, a row of NaN after each line.
   type(mesh_plane),       intent(in)  :: plane     !< Slice.
   type(contour_object),   intent(in)  :: settings  !< Levels.
   real(R8P), allocatable, intent(out) :: rows(:,:) !< Rows.
   real(R8P), allocatable              :: cx(:), cy(:), cz(:) !< Lines.
   integer(I4P)                        :: r         !< Counter.

   call plane_contours(plane, settings, cx, cy, cz)
   allocate(rows(3, size(cx)))
   do r = 1_I4P, size(cx, kind=I4P)
      rows(1, r) = cx(r)
      rows(2, r) = cy(r)
      rows(3, r) = cz(r)
      if (ieee_is_nan(cx(r))) rows(:, r) = ieee_value(1.0_R8P, ieee_quiet_nan)
   enddo
   endsubroutine contour_rows

   recursive subroutine numbers(text, v, listed, symbols, host, iostat, iomsg)
   !< The numbers of `text`: one expression, or a list of them in parentheses (`listed`), separated by commas.
   character(len=*),              intent(in)    :: text    !< Text.
   real(R8P), allocatable,        intent(out)   :: v(:)    !< Numbers.
   logical,                       intent(out)   :: listed  !< A list.
   type(symbols_object),          intent(inout) :: symbols !< Variables and functions.
   class(expression_host),        intent(inout) :: host    !< Interpreter.
   integer(I4P),                  intent(out)   :: iostat  !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg   !< Error message.
   type(value_object)                           :: typed   !< A value.
   integer(I4P)                                 :: first(1000), last(1000) !< Parts of the text.
   integer(I4P)                                 :: level   !< Parentheses open.
   integer(I4P)                                 :: n       !< Parts.
   integer(I4P)                                 :: i, k    !< Counters.

   iostat = 0_I4P
   iomsg = ''
   listed = .false.
   if (len(text) > 1) listed = text(1:1) == '(' .and. text(len(text):) == ')'
   n = 1_I4P
   first(1) = 1_I4P
   last(1) = len(text, kind=I4P)
   level = 0_I4P
   if (listed) then
      ! a list only if its first parenthesis closes at its end: (a)*(b) is an expression
      do i = 1_I4P, len(text, kind=I4P)
         if (text(i:i) == '(') level = level + 1_I4P
         if (text(i:i) == ')') level = level - 1_I4P
         if (level == 0_I4P .and. i < len(text)) listed = .false.
      enddo
   endif
   if (listed) then
      first(1) = 2_I4P
      level = 0_I4P
      do i = 2_I4P, len(text, kind=I4P) - 1_I4P
         if (text(i:i) == '(') level = level + 1_I4P
         if (text(i:i) == ')') level = level - 1_I4P
         if (text(i:i) /= ',' .or. level > 0_I4P .or. n == size(first)) cycle
         last(n) = i - 1_I4P
         n = n + 1_I4P
         first(n) = i + 1_I4P
      enddo
      last(n) = len(text, kind=I4P) - 1_I4P
   endif
   allocate(v(n))
   v = 0.0_R8P
   do k = 1_I4P, n
      call symbols%evaluate_constant(text(first(k):last(k)), typed, iostat, iomsg, host=host)
      if (iostat /= 0_I4P) then
         iomsg = 'mesh: '//iomsg
         return
      endif
      if (typed%is_string) then
         call fail('mesh: a number is expected, not '//text(first(k):last(k)), iostat, iomsg)
         return
      endif
      v(k) = typed%r
      if (typed%is_int) v(k) = real(typed%i, R8P)
      if (.not. ieee_is_finite(v(k))) then
         call fail('mesh: '//text(first(k):last(k))//' is undefined', iostat, iomsg)
         return
      endif
   enddo
   endsubroutine numbers

   subroutine read_streamlines(self, mesh, symbols, host, degrees, vtk_source, iostat, iomsg)
   !< Slice a 2-component velocity expression `u,v` and trace 2D streamlines into NaN-separated `self%rows`.
   class(mesh_item),              intent(inout) :: self
   type(mesh_object),             intent(inout) :: mesh
   type(symbols_object),          intent(in)    :: symbols
   class(expression_host),        intent(inout) :: host
   logical,                       intent(in)    :: degrees
   logical,                       intent(in)    :: vtk_source
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg
   type(field_expression)                       :: ex_u, ex_v
   type(mesh_plane)                             :: pu, pv
   type(streamline_set)                         :: sl
   real(R8P), allocatable                       :: rake(:,:)
   real(R8P)                                    :: ext(4)
   integer(I4P)                                 :: sep, lvl, k, pts, r
   character(len=:), allocatable                :: u_str, v_str

   iostat = 0_I4P ; iomsg = ''
   sep = 0_I4P ; lvl = 0_I4P
   do k = 1_I4P, len(self%field, kind=I4P)
      if (self%field(k:k) == '(') lvl = lvl + 1_I4P
      if (self%field(k:k) == ')') lvl = lvl - 1_I4P
      if (self%field(k:k) == ',' .and. lvl == 0_I4P) then
         sep = k ; exit
      endif
   enddo
   if (sep <= 1_I4P .or. sep >= len(self%field, kind=I4P)) then
      call fail('mesh: streamlines requires two velocity expressions separated by a comma: field "u,v"', iostat, iomsg)
      return
   endif
   u_str = trim(adjustl(self%field(1:sep - 1_I4P)))
   v_str = trim(adjustl(self%field(sep + 1_I4P:)))
   call ex_u%compile(u_str, mesh, iostat, iomsg, symbols=symbols, degrees=degrees)
   if (iostat /= 0_I4P) return
   call ex_v%compile(v_str, mesh, iostat, iomsg, symbols=symbols, degrees=degrees)
   if (iostat /= 0_I4P) return

   pts = self%points ; if (pts == 0_I4P) pts = 512_I4P
   if (self%normal > 0_I4P) then
      call pu%plan(mesh, self%normal, self%position, pts, iostat, iomsg)
      if (iostat == 0_I4P) call pv%plan(mesh, self%normal, self%position, pts, iostat, iomsg)
   else
      call pu%plan(mesh, points=pts, iostat=iostat, iomsg=iomsg)
      if (iostat == 0_I4P) call pv%plan(mesh, points=pts, iostat=iostat, iomsg=iomsg)
   endif
   if (iostat /= 0_I4P) return
   if (.not. vtk_source) then
      call self%checkpoint%load(mesh, ex_u%needs(), pu%cut, iostat, iomsg)
      if (iostat == 0_I4P) call self%checkpoint%load(mesh, ex_v%needs(), pv%cut, iostat, iomsg)
   endif
   if (iostat == 0_I4P) call paint_plane(mesh, ex_u, pu, iostat, iomsg, host)
   if (iostat == 0_I4P) call paint_plane(mesh, ex_v, pv, iostat, iomsg, host)
   if (iostat /= 0_I4P) return

   ext = [pu%lo(1), pu%lo(1) + real(pu%n(1), R8P) * pu%spacing(1), &
          pu%lo(2), pu%lo(2) + real(pu%n(2), R8P) * pu%spacing(2)]
   if (self%stream_spacing > 0.0_R8P) then
      call trace_streamlines_even(pu%values, pv%values, ext, self%stream_spacing, sl)
   else
      call seed_inflow_rake(ext(1) + 0.5_R8P * pu%spacing(1), ext(3) + 0.5_R8P * pu%spacing(2), &
                            ext(4) - 0.5_R8P * pu%spacing(2), self%stream_n, rake, cluster=self%stream_cluster)
      call trace_streamlines(pu%values, pv%values, ext, rake, sl, direction=trim(self%stream_dir))
   endif
   allocate(self%rows(3, sl%npts))
   do r = 1_I4P, sl%npts
      if (ieee_is_nan(sl%x(r))) then
         self%rows(:, r) = ieee_value(1.0_R8P, ieee_quiet_nan)
      else
         self%rows(1, r) = sl%x(r)
         self%rows(2, r) = sl%y(r)
         self%rows(3, r) = 0.0_R8P
      endif
   enddo
   self%block = 0_I4P
   self%one_sided = ex_u%one_sided .or. ex_v%one_sided
   endsubroutine read_streamlines

   subroutine read_lic(self, mesh, symbols, host, degrees, vtk_source, iostat, iomsg)
   !< Slice a 2-component velocity expression `(u, v)` and compute grayscale Fast-LIC or RGB Color-LIC rows.
   class(mesh_item),              intent(inout) :: self
   type(mesh_object),             intent(inout) :: mesh
   type(symbols_object),          intent(in)    :: symbols
   class(expression_host),        intent(inout) :: host
   logical,                       intent(in)    :: degrees
   logical,                       intent(in)    :: vtk_source
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg
   type(field_expression)                       :: ex_u, ex_v, ex_c
   type(mesh_plane)                             :: pu, pv, pc
   real(R8P), allocatable                       :: lic_img(:,:), rgb(:,:,:)
   integer(I4P)                                 :: sep, lvl, k, pts
   logical                                      :: has_color
   character(len=:), allocatable                :: u_str, v_str

   iostat = 0_I4P ; iomsg = ''
   if (len_trim(self%lic_u) > 0 .and. len_trim(self%lic_v) > 0) then
      u_str = trim(self%lic_u) ; v_str = trim(self%lic_v)
   else
      sep = 0_I4P ; lvl = 0_I4P
      do k = 1_I4P, len(self%field, kind=I4P)
         if (self%field(k:k) == '(') lvl = lvl + 1_I4P
         if (self%field(k:k) == ')') lvl = lvl - 1_I4P
         if (self%field(k:k) == ',' .and. lvl == 0_I4P) then
            sep = k ; exit
         endif
      enddo
      if (sep <= 1_I4P .or. sep >= len(self%field, kind=I4P)) then
         call fail('mesh: lic requires two velocity expressions: lic "u" "v" or field "u,v" lic', iostat, iomsg)
         return
      endif
      u_str = trim(adjustl(self%field(1:sep - 1_I4P)))
      v_str = trim(adjustl(self%field(sep + 1_I4P:)))
   endif
   has_color = (len_trim(self%lic_color) > 0)
   call ex_u%compile(u_str, mesh, iostat, iomsg, symbols=symbols, degrees=degrees)
   if (iostat /= 0_I4P) return
   call ex_v%compile(v_str, mesh, iostat, iomsg, symbols=symbols, degrees=degrees)
   if (iostat /= 0_I4P) return
   if (has_color) then
      call ex_c%compile(trim(self%lic_color), mesh, iostat, iomsg, symbols=symbols, degrees=degrees)
      if (iostat /= 0_I4P) return
   endif

   pts = self%points ; if (pts == 0_I4P) pts = 512_I4P
   if (pts > MOST_PLANE) then
      call fail('mesh: points: at most '//int_str(int(MOST_PLANE, I8P))//' along an axis of a plane', iostat, iomsg)
      return
   endif
   if (self%normal > 0_I4P) then
      call pu%plan(mesh, self%normal, self%position, pts, iostat, iomsg)
      if (iostat == 0_I4P) call pv%plan(mesh, self%normal, self%position, pts, iostat, iomsg)
      if (iostat == 0_I4P .and. has_color) call pc%plan(mesh, self%normal, self%position, pts, iostat, iomsg)
   else
      call pu%plan(mesh, points=pts, iostat=iostat, iomsg=iomsg)
      if (iostat == 0_I4P) call pv%plan(mesh, points=pts, iostat=iostat, iomsg=iomsg)
      if (iostat == 0_I4P .and. has_color) call pc%plan(mesh, points=pts, iostat=iostat, iomsg=iomsg)
   endif
   if (iostat /= 0_I4P) return
   if (.not. vtk_source) then
      call self%checkpoint%load(mesh, ex_u%needs(), pu%cut, iostat, iomsg)
      if (iostat == 0_I4P) call self%checkpoint%load(mesh, ex_v%needs(), pv%cut, iostat, iomsg)
      if (iostat == 0_I4P .and. has_color) call self%checkpoint%load(mesh, ex_c%needs(), pc%cut, iostat, iomsg)
   endif
   if (iostat == 0_I4P) call paint_plane(mesh, ex_u, pu, iostat, iomsg, host)
   if (iostat == 0_I4P) call paint_plane(mesh, ex_v, pv, iostat, iomsg, host)
   if (iostat == 0_I4P .and. has_color) call paint_plane(mesh, ex_c, pc, iostat, iomsg, host)
   if (iostat /= 0_I4P) return

   do k = 1_I4P, self%nmirrors
      call pu%mirror(self%mirror_axes(k), self%mirror_odd(k), iostat, iomsg)
      if (iostat == 0_I4P) call pv%mirror(self%mirror_axes(k), self%mirror_odd(k), iostat, iomsg)
      if (iostat == 0_I4P .and. has_color) call pc%mirror(self%mirror_axes(k), self%mirror_odd(k), iostat, iomsg)
      if (iostat /= 0_I4P) return
   enddo

   call lic_2d(pu%values, pv%values, lic_img, length=self%lic_length, step=self%lic_step, &
               seed=self%lic_seed, contrast=self%lic_contrast, dx=pu%spacing(1), dy=pu%spacing(2))
   if (has_color) then
      call color_lic(lic_img, pc%values, rgb, palette=trim(self%lic_palette))
      call plane_rgb_rows(pu, rgb(1, :, :), rgb(2, :, :), rgb(3, :, :), self%rows)
   else
      call move_alloc(lic_img, pu%values)
      call plane_rows(pu, self%rows)
   endif
   self%block = pu%n(1)
   self%one_sided = ex_u%one_sided .or. ex_v%one_sided
   if (has_color) self%one_sided = self%one_sided .or. ex_c%one_sided
   endsubroutine read_lic

   subroutine read_unstructured(self, symbols, degrees, iostat, iomsg)
   !< Read an unstructured VTK (`.vtu`, `.pvtu`, `.vtkhdf` UnstructuredGrid, `.vtm`, `.pvd`) file and build rows.
   class(mesh_item),              intent(inout) :: self    !< Mesh plot item.
   type(symbols_object),          intent(in)    :: symbols !< Script variables and functions.
   logical,                       intent(in)    :: degrees !< Angles in degrees.
   integer(I4P),                  intent(out)   :: iostat  !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg   !< Error message.
   type(unstructured_mesh_object)               :: umesh   !< Loaded unstructured mesh.
   type(mesh_plane)                             :: plane, pu, pv !< Slices.
   type(mesh_line)                              :: line    !< Line probe.
   type(streamline_set)                         :: sl      !< Streamlines.
   real(R8P), allocatable                       :: rake(:,:) !< Work buffer.
   real(R8P)                                    :: ext(4)  !< 2D plane extent.
   integer(I4P)                                 :: vtk_step, points, sep, lvl, k, r !< Counters.
   character(len=:), allocatable                :: u_str, v_str !< Streamline velocity expressions.

   iostat = 0_I4P
   iomsg = ''
   self%one_sided = .false.
   vtk_step = 0_I4P
   if (self%has_step .and. self%step /= STEP_LAST) vtk_step = int(self%step, I4P)
   call read_vtk_unstructured(self%file, umesh, iostat, iomsg, step=vtk_step)
   if (iostat /= 0_I4P) return

   if (allocated(self%checkpoint%files)) deallocate(self%checkpoint%files)
   allocate(self%checkpoint%files(1))
   self%checkpoint%files(1) = self%file
   self%time = umesh%time
   self%iteration = umesh%iteration

   if (self%show == SHOW_LINE) then
      points = self%points
      if (points <= 0_I4P) points = 256_I4P
      call line_unstructured(umesh, self%field, line, self%ends(:, 1), self%ends(:, 2), points=points, &
                             iostat=iostat, iomsg=iomsg, symbols=symbols, degrees=degrees)
      if (iostat == 0_I4P) call line_rows(line, self%rows)
      self%block = 0_I4P
      return
   endif

   if (self%show == SHOW_STREAM) then
      sep = 0_I4P ; lvl = 0_I4P
      do k = 1_I4P, len(self%field, kind=I4P)
         if (self%field(k:k) == '(') lvl = lvl + 1_I4P
         if (self%field(k:k) == ')') lvl = lvl - 1_I4P
         if (self%field(k:k) == ',' .and. lvl == 0_I4P) then
            sep = k ; exit
         endif
      enddo
      if (sep <= 1_I4P .or. sep >= len(self%field, kind=I4P)) then
         call fail('mesh: streamlines requires two velocity expressions separated by a comma: field "u,v"', iostat, iomsg)
         return
      endif
      u_str = trim(adjustl(self%field(1:sep - 1_I4P)))
      v_str = trim(adjustl(self%field(sep + 1_I4P:)))
      points = self%points ; if (points <= 0_I4P) points = 256_I4P
      if (self%normal > 0_I4P) then
         call slice_unstructured(umesh, u_str, pu, normal=self%normal, position=self%position, points=points, &
                                 iostat=iostat, iomsg=iomsg, symbols=symbols, degrees=degrees)
         if (iostat == 0_I4P) call slice_unstructured(umesh, v_str, pv, normal=self%normal, position=self%position, &
                                                      points=points, iostat=iostat, iomsg=iomsg, symbols=symbols, degrees=degrees)
      else
         call slice_unstructured(umesh, u_str, pu, points=points, iostat=iostat, iomsg=iomsg, symbols=symbols, degrees=degrees)
         if (iostat == 0_I4P) call slice_unstructured(umesh, v_str, pv, points=points, iostat=iostat, iomsg=iomsg, &
                                                      symbols=symbols, degrees=degrees)
      endif
      if (iostat /= 0_I4P) return
      ext = [pu%lo(1), pu%lo(1) + real(pu%n(1), R8P) * pu%spacing(1), &
             pu%lo(2), pu%lo(2) + real(pu%n(2), R8P) * pu%spacing(2)]
      if (self%stream_spacing > 0.0_R8P) then
         call trace_streamlines_even(pu%values, pv%values, ext, self%stream_spacing, sl)
      else
         call seed_inflow_rake(ext(1) + 0.5_R8P * pu%spacing(1), ext(3) + 0.5_R8P * pu%spacing(2), &
                               ext(4) - 0.5_R8P * pu%spacing(2), self%stream_n, rake, cluster=self%stream_cluster)
         call trace_streamlines(pu%values, pv%values, ext, rake, sl, direction=trim(self%stream_dir))
      endif
      allocate(self%rows(3, sl%npts))
      do r = 1_I4P, sl%npts
         if (ieee_is_nan(sl%x(r))) then
            self%rows(:, r) = ieee_value(1.0_R8P, ieee_quiet_nan)
         else
            self%rows(1, r) = sl%x(r)
            self%rows(2, r) = sl%y(r)
            self%rows(3, r) = 0.0_R8P
         endif
      enddo
      self%block = 0_I4P
      return
   endif

   if (self%show == SHOW_LIC) then
      block
         type(mesh_plane)       :: pc
         real(R8P), allocatable :: lic_img(:,:), rgb(:,:,:)
         logical                :: has_color
         if (len_trim(self%lic_u) > 0 .and. len_trim(self%lic_v) > 0) then
            u_str = trim(self%lic_u) ; v_str = trim(self%lic_v)
         else
            sep = 0_I4P ; lvl = 0_I4P
            do k = 1_I4P, len(self%field, kind=I4P)
               if (self%field(k:k) == '(') lvl = lvl + 1_I4P
               if (self%field(k:k) == ')') lvl = lvl - 1_I4P
               if (self%field(k:k) == ',' .and. lvl == 0_I4P) then
                  sep = k ; exit
               endif
            enddo
            if (sep <= 1_I4P .or. sep >= len(self%field, kind=I4P)) then
               call fail('mesh: lic requires two velocity expressions: lic "u" "v" or field "u,v" lic', iostat, iomsg)
               return
            endif
            u_str = trim(adjustl(self%field(1:sep - 1_I4P)))
            v_str = trim(adjustl(self%field(sep + 1_I4P:)))
         endif
         has_color = (len_trim(self%lic_color) > 0)
         points = self%points ; if (points <= 0_I4P) points = 256_I4P
         if (self%normal > 0_I4P) then
            call slice_unstructured(umesh, u_str, pu, normal=self%normal, position=self%position, points=points, &
                                    iostat=iostat, iomsg=iomsg, symbols=symbols, degrees=degrees)
            if (iostat == 0_I4P) call slice_unstructured(umesh, v_str, pv, normal=self%normal, position=self%position, &
                                                         points=points, iostat=iostat, iomsg=iomsg, symbols=symbols, &
                                                         degrees=degrees)
            if (iostat == 0_I4P .and. has_color) call slice_unstructured(umesh, trim(self%lic_color), pc, &
                                                                         normal=self%normal, position=self%position, &
                                                                         points=points, iostat=iostat, iomsg=iomsg, &
                                                                         symbols=symbols, degrees=degrees)
         else
            call slice_unstructured(umesh, u_str, pu, points=points, iostat=iostat, iomsg=iomsg, symbols=symbols, &
                                    degrees=degrees)
            if (iostat == 0_I4P) call slice_unstructured(umesh, v_str, pv, points=points, iostat=iostat, iomsg=iomsg, &
                                                         symbols=symbols, degrees=degrees)
            if (iostat == 0_I4P .and. has_color) call slice_unstructured(umesh, trim(self%lic_color), pc, &
                                                                         points=points, iostat=iostat, iomsg=iomsg, &
                                                                         symbols=symbols, degrees=degrees)
         endif
         if (iostat /= 0_I4P) return
         call lic_2d(pu%values, pv%values, lic_img, length=self%lic_length, step=self%lic_step, &
                     seed=self%lic_seed, contrast=self%lic_contrast, dx=pu%spacing(1), dy=pu%spacing(2))
         if (has_color) then
            call color_lic(lic_img, pc%values, rgb, palette=trim(self%lic_palette))
            call plane_rgb_rows(pu, rgb(1, :, :), rgb(2, :, :), rgb(3, :, :), self%rows)
         else
            call move_alloc(lic_img, pu%values)
            call plane_rows(pu, self%rows)
         endif
         self%block = pu%n(1)
      endblock
      return
   endif

   if (self%is_los) then
      call fail('mesh: los integration is not supported on unstructured meshes', iostat, iomsg)
      return
   endif

   points = self%points
   if (points == 0_I4P) points = 512_I4P
   if (points > MOST_PLANE) then
      call fail('mesh: points: at most '//int_str(int(MOST_PLANE, I8P))//' along an axis of a plane', iostat, iomsg)
      return
   endif

   if (self%normal > 0_I4P) then
      call slice_unstructured(umesh, self%field, plane, normal=self%normal, position=self%position, points=points, &
                              iostat=iostat, iomsg=iomsg, symbols=symbols, degrees=degrees)
   else
      call slice_unstructured(umesh, self%field, plane, points=points, iostat=iostat, iomsg=iomsg, symbols=symbols, &
                              degrees=degrees)
   endif
   if (iostat /= 0_I4P) return

   do k = 1_I4P, self%nmirrors
      call plane%mirror(self%mirror_axes(k), self%mirror_odd(k), iostat, iomsg)
      if (iostat /= 0_I4P) return
   enddo

   block
      logical                :: has_rgb
      real(R8P), allocatable :: rr(:,:), gg(:,:), bb(:,:)
      has_rgb = .false.
      if (self%optical /= OPT_NONE) call apply_optical_filter(self, plane, has_rgb, rr, gg, bb)
      if (self%show == SHOW_CONTOUR) then
         call contour_rows(plane, self%contour, self%rows)
         self%block = 0_I4P
      elseif (has_rgb) then
         call plane_rgb_rows(plane, rr, gg, bb, self%rows)
         self%block = plane%n(1)
      else
         call plane_rows(plane, self%rows)
         self%block = plane%n(1)
      endif
   endblock
   endsubroutine read_unstructured

   pure subroutine fail(message, iostat, iomsg)
   !< Set an error.
   character(len=*),              intent(in)  :: message !< Message.
   integer(I4P),                  intent(out) :: iostat  !< 1.
   character(len=:), allocatable, intent(out) :: iomsg   !< Message.

   iostat = 1_I4P
   iomsg = message
   endsubroutine fail
endmodule foresight_mesh_source
