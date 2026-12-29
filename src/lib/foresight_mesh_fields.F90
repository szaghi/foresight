!< foresight_mesh_fields, derived fields of a mesh: arithmetic and differential operators on blocks (windowed & vectorized).
module foresight_mesh_fields
!< foresight_mesh_fields, derived fields of a mesh: arithmetic and differential operators on blocks.
!<
!< High-performance windowed evaluation (Phase 3, step 3.4):
!< - All intermediate buffers (`columns`, `operand`, `sum_of`, `v`) are sized to the exact requested slice/line slab
!<   window (plus operator stencil halo), never full 3D block arrays.
!< - Differential operators use stride-1 inner `i` loops along every axis (with a fast uniform interior path) and full
!<   metric-Jacobian transformation on curvilinear blocks (`BLOCK_CURVILINEAR`).
!< - Expression evaluation takes a zero-copy fast path for plain columns, a 64-wide SIMD vectorized pure-real VM for
!<   arithmetic expressions, and compacted-column scalar fallback for general gnuplot expressions.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_is_nan, ieee_quiet_nan, ieee_value
use foresight_expression, only : expression_host, expression_object, symbols_object
use foresight_expression_ops, only : FUNCTIONS, OP_ADD, OP_COLUMN, OP_CONSTANT, OP_DIVIDE, OP_FUNCTION, OP_MULTIPLY, &
                                     OP_NEGATE, OP_POWER, OP_SUBTRACT
use foresight_format, only : int_str
use foresight_mesh, only : BLOCK_CURVILINEAR, BLOCK_RECTILINEAR, mesh_block, mesh_object
use foresight_mesh_slice, only : mesh_line, mesh_oblique_plane, mesh_plane
use penf, only : I4P, I8P, R8P

implicit none
private
public :: accumulate_plane_los
public :: field_expression
public :: line_field
public :: los_field
public :: ortho_slices
public :: paint_plane
public :: sample_line
public :: slice_field
public :: slice_oblique_field

integer(I4P), parameter :: OP_DDX          = 1_I4P  !< Derivative along x.
integer(I4P), parameter :: OP_DDY          = 2_I4P  !< Derivative along y.
integer(I4P), parameter :: OP_DDZ          = 3_I4P  !< Derivative along z.
integer(I4P), parameter :: OP_LAPLACIAN    = 4_I4P  !< Sum of second derivatives.
integer(I4P), parameter :: OP_GRAD         = 5_I4P  !< Magnitude of the gradient.
integer(I4P), parameter :: OP_DIV          = 6_I4P  !< Velocity divergence: du/dx + dv/dy + dw/dz.
integer(I4P), parameter :: OP_DIV_AXI      = 7_I4P  !< Axisymmetric divergence: du/dx + dv/dy + v/r.
integer(I4P), parameter :: OP_CURL_X       = 8_I4P  !< Vorticity x-component: dw/dy - dv/dz.
integer(I4P), parameter :: OP_CURL_Y       = 9_I4P  !< Vorticity y-component: du/dz - dw/dx.
integer(I4P), parameter :: OP_CURL_Z       = 10_I4P !< Vorticity z-component: dv/dx - du/dy.
integer(I4P), parameter :: OP_VORTICITY    = 11_I4P !< Vorticity magnitude |curl(u)|.
integer(I4P), parameter :: OP_ENSTROPHY    = 12_I4P !< Enstrophy 0.5 * |curl(u)|^2.
integer(I4P), parameter :: OP_HELICITY     = 13_I4P !< Helicity u . curl(u).
integer(I4P), parameter :: OP_Q_CRITERION  = 14_I4P !< Hunt-Wray-Moin Q = 0.5 * (||Omega||^2 - ||S||^2).
integer(I4P), parameter :: OP_LAMBDA2      = 15_I4P !< Jeong-Hussain middle eigenvalue of S^2 + Omega^2.
integer(I4P), parameter :: OP_OMEGA_CRIT   = 16_I4P !< Liu Omega = ||Omega||^2 / (||S||^2 + ||Omega||^2 + eps).
integer(I4P), parameter :: OP_STRAIN_RATE  = 17_I4P !< Strain-rate magnitude sqrt(2 S_ij S_ij).
integer(I4P), parameter :: VM_CHUNK        = 64_I4P !< Vector chunk width along stride-1 axis `i`.
real(R8P),    parameter :: OMEGA_EPS_DEF   = 1.0e-12_R8P !< Default floor for Liu's Omega criterion.
character(len=16), parameter :: OPERATORS(17) = [character(len=16) :: &
   'ddx', 'ddy', 'ddz', 'laplacian', 'grad', &
   'div', 'div_axi', 'curl_x', 'curl_y', 'curl_z', &
   'vorticity', 'enstrophy', 'helicity', 'q_criterion', 'lambda2', 'omega_criterion', 'strain_rate']
character(len=*), parameter :: COMPUTED = '_mesh_op_' !< Names of the computed columns.
character(len=*), parameter :: LETTERS = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_'
character(len=*), parameter :: NAME_CHARS = LETTERS//'0123456789'

type :: operator_step
   !< One operator of a derived field: `op` applied to `nargs` operand expressions.
   integer(I4P)            :: op = 0_I4P    !< OP_DDX .. OP_STRAIN_RATE.
   integer(I4P)            :: nargs = 1_I4P !< Argument count (1..4).
   type(expression_object) :: args(4)       !< Compiled argument expressions.
endtype operator_step

type :: field_expression
   !< A field of a mesh or an expression of its fields, coordinates, constants, macros, and operators, compiled.
   integer(I4P)                     :: plain = 0_I4P       !< Index of a plain field, 0 for an expression.
   integer(I4P)                     :: fields = 0_I4P      !< Fields of the mesh it was compiled for.
   integer(I4P)                     :: ncoords = 0_I4P     !< Synthetic coordinate columns registered.
   integer(I4P)                     :: coord_kind(8) = 0_I4P !< Coordinate kind per synthetic column (1=x,2=y,3=z,4=r).
   logical                          :: null_axis(3) = .false. !< Null axes of the mesh.
   type(operator_step), allocatable :: operators(:)        !< Operators, innermost first.
   type(expression_object)          :: expression          !< Whole expression, reading fields, coords and operators.
   logical                          :: one_sided = .false. !< Set if a difference had to be one-sided.
   contains
      procedure, pass(self) :: compile                 !< Compile a field or an expression for a mesh.
      procedure, pass(self) :: needs                   !< Fields of the mesh it reads.
      procedure, pass(self) :: is_parallel_safe        !< True when pure-numeric evaluation needs no host or strings.
      procedure, pass(self) :: on_block                !< Compute full-block indexed values (public API).
      procedure, pass(self) :: on_block_window         !< Compute values in a compact window-sized array.
      procedure, pass(self) :: on_block_window_numeric !< Thread-safe pure-numeric window evaluation (0 strings).
endtype field_expression

type :: block_eval_buf
   !< Per-block scratch buffer for deterministic OpenMP block-parallel extraction.
   real(R8P), allocatable :: v(:,:,:)
   real(R8P), allocatable :: slab(:,:)
   integer(I4P)           :: v_lo(3) = 1_I4P
   integer(I4P)           :: layers(2,3) = 0_I4P
   integer(I4P)           :: iostat = 0_I4P
   logical                :: one_sided = .false.
endtype block_eval_buf

contains
   subroutine compile(self, text, mesh, iostat, iomsg, symbols, degrees)
   !< Compile `text` for `mesh`: a field name, or an expression of its fields, constants and operators.
   class(field_expression),       intent(inout)        :: self    !< Field.
   character(len=*),              intent(in)           :: text    !< Field name or expression.
   type(mesh_object),             intent(in)           :: mesh    !< Mesh.
   integer(I4P),                  intent(out)          :: iostat  !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg   !< What is wrong.
   type(symbols_object),          intent(in), optional :: symbols !< User variables and functions.
   logical,                       intent(in), optional :: degrees !< Angles in degrees.
   type(symbols_object)                                :: known   !< Symbols + mesh constants.
   character(len=:), allocatable                       :: names   !< Column names.
   character(len=:), allocatable                       :: expanded !< Macro-expanded expression text.
   character(len=:), allocatable                       :: rest    !< Remaining text.
   character(len=:), allocatable                       :: name    !< Field name.
   character(len=7), parameter :: COORD_EXPLICIT(4) = ['coord_x', 'coord_y', 'coord_z', 'coord_r']
   character(len=1), parameter :: COORD_SHORT(4)    = ['x', 'y', 'z', 'r']
   integer(I4P)                                        :: op, first, open, close !< An operator.
   integer(I4P)                                        :: n, k, m, nargs, arg_lo(4), arg_hi(4) !< Counters, arg spans.

   iostat = 0_I4P
   iomsg = ''
   self%one_sided = .false.
   self%fields = size(mesh%field_names, kind=I4P)
   self%ncoords = 0_I4P
   self%coord_kind = 0_I4P
   self%null_axis = mesh%null_axis
   if (allocated(self%operators)) deallocate(self%operators)
   self%plain = mesh%field_index(text)
   if (self%plain > 0_I4P) then
      allocate(self%operators(0))
      return
   endif
   if (len_trim(text) == 0) then
      call fail('no field asked for: '//mesh%names_list(), iostat, iomsg)
      return
   endif
   if (present(symbols)) known = symbols
   do k = 1_I4P, size(mesh%constant_names, kind=I4P)
      call known%set_value(trim(mesh%constant_names(k)), mesh%constant_values(k), .false.)
   enddo
   call expand_macros(text, mesh, known, present(symbols), expanded, iostat, iomsg)
   if (iostat /= 0_I4P) return
   ! Re-check plain field after macro expansion (e.g. macro aliasing a single raw field)
   self%plain = mesh%field_index(expanded)
   if (self%plain > 0_I4P) then
      allocate(self%operators(0))
      return
   endif

   names = ''
   do k = 1_I4P, self%fields
      name = trim(mesh%field_names(k))
      if (.not. is_name(name)) name = 'mesh_field_'//int_str(int(k, I8P))
      names = names//name//' '
   enddo
   ! Register synthetic spatial coordinate columns (always coord_x/y/z/r; bare x/y/z/r if not shadowed)
   do k = 1_I4P, 4_I4P
      if (mesh%field_index(COORD_EXPLICIT(k)) == 0_I4P) then
         self%ncoords = self%ncoords + 1_I4P
         self%coord_kind(self%ncoords) = k
         names = names//COORD_EXPLICIT(k)//' '
      endif
   enddo
   do k = 1_I4P, 4_I4P
      if (mesh%field_index(COORD_SHORT(k)) == 0_I4P .and. .not. known%defined(COORD_SHORT(k))) then
         self%ncoords = self%ncoords + 1_I4P
         self%coord_kind(self%ncoords) = k
         names = names//COORD_SHORT(k)//' '
      endif
   enddo

   rest = expanded
   n = 0_I4P
   do
      call last_operator(rest, op, first, open, close)
      if (op == 0_I4P) exit
      if (close == 0_I4P) then
         call fail('unbalanced parentheses in '//trim(text), iostat, iomsg)
         return
      endif
      n = n + 1_I4P
      rest = rest(1:first - 1)//COMPUTED//int_str(int(n, I8P))//rest(close + 1:)
   enddo
   allocate(self%operators(n))
   rest = expanded
   do k = 1_I4P, n
      call last_operator(rest, op, first, open, close)
      self%operators(k)%op = op
      call split_args(rest(open + 1:close - 1), nargs, arg_lo, arg_hi, iostat, iomsg)
      if (iostat /= 0_I4P) then
         iomsg = trim(OPERATORS(op))//': '//iomsg
         return
      endif
      call check_arity(op, nargs, iostat, iomsg)
      if (iostat /= 0_I4P) return
      self%operators(k)%nargs = nargs
      do m = 1_I4P, nargs
         call self%operators(k)%args(m)%compile(rest(open + arg_lo(m):open + arg_hi(m)), iostat, iomsg, &
                                                symbols=known, sampled=trim(names), degrees=degrees)
         if (iostat /= 0_I4P) then
            iomsg = iomsg//' ('//mesh%names_list()//')'
            return
         endif
      enddo
      names = names//COMPUTED//int_str(int(k, I8P))//' '
      rest = rest(1:first - 1)//COMPUTED//int_str(int(k, I8P))//rest(close + 1:)
   enddo
   call self%expression%compile(rest, iostat, iomsg, symbols=known, sampled=trim(names), degrees=degrees)
   if (iostat /= 0_I4P) iomsg = iomsg//' ('//mesh%names_list()//')'
   endsubroutine compile

   pure function needs(self) result(fields)
   !< The fields of the mesh the expression reads, their indexes.
   class(field_expression), intent(in) :: self      !< Field.
   integer(I4P), allocatable           :: fields(:) !< Indexes.
   logical                             :: read(self%fields) !< Read.
   integer(I4P)                        :: f, k, m, n !< Counters.

   read = .false.
   if (self%plain > 0_I4P) then
      read(self%plain) = .true.
   else
      do f = 1_I4P, self%fields
         read(f) = self%expression%reads_column(f)
         do k = 1_I4P, size(self%operators, kind=I4P)
            do m = 1_I4P, self%operators(k)%nargs
               read(f) = read(f) .or. self%operators(k)%args(m)%reads_column(f)
            enddo
         enddo
      enddo
   endif
   allocate(fields(count(read)))
   n = 0_I4P
   do f = 1_I4P, self%fields
      if (.not. read(f)) cycle
      n = n + 1_I4P
      fields(n) = f
   enddo
   endfunction needs

   pure function is_parallel_safe(self) result(yes)
   !< Whether `self` can execute inside an OpenMP parallel region with zero host callbacks or deferred-length strings.
   class(field_expression), intent(in) :: self
   logical                             :: yes
   integer(I4P)                        :: k, a

   if (self%plain > 0_I4P) then
      yes = .true.
      return
   endif
   yes = (single_column_of(self%expression) > 0_I4P .or. can_vectorize(self%expression))
   if (.not. yes) return
   if (allocated(self%operators)) then
      do k = 1_I4P, size(self%operators, kind=I4P)
         do a = 1_I4P, self%operators(k)%nargs
            if (single_column_of(self%operators(k)%args(a)) <= 0_I4P .and. &
                .not. can_vectorize(self%operators(k)%args(a))) then
               yes = .false.
               return
            endif
         enddo
      enddo
   endif
   endfunction is_parallel_safe

   subroutine on_block_window_numeric(self, mesh, b, window, v, v_lo, layers, iostat, one_sided)
   !< Thread-safe, zero-string numeric evaluation of `self` on block `b` inside `window` (for OpenMP parallel loops).
   class(field_expression), intent(in)  :: self        !< Compiled field (read-only).
   type(mesh_object),       intent(in)  :: mesh        !< Mesh, needed fields in memory.
   integer(I4P),            intent(in)  :: b           !< Block index.
   integer(I4P),            intent(in)  :: window(2,3) !< First and last block cell wanted.
   real(R8P), allocatable,  intent(out) :: v(:,:,:)    !< Compact values `(w_hi - w_lo + 1)`.
   integer(I4P),            intent(out) :: v_lo(3)     !< Block index of `v(1,1,1)`.
   integer(I4P),            intent(out) :: layers(2,3) !< Valid ghost layers.
   integer(I4P),            intent(out) :: iostat      !< 0 on success, 1 if field missing.
   logical,                 intent(out) :: one_sided   !< True if any one-sided stencil was used.
   real(R8P),    allocatable            :: columns(:,:,:,:)
   real(R8P),    allocatable            :: operand(:,:,:), op_v(:,:,:), op_w(:,:,:), op_e(:,:,:)
   integer(I4P), allocatable            :: depth(:,:,:), fields(:)
   integer(I4P)                         :: wreq(2,3), halo_w(2,3), cur_w(2,3)
   integer(I4P)                         :: h_lo(3), c_lo(3), lay_v(2,3), lay_w(2,3), lay_e(2,3)
   integer(I4P)                         :: n(3), nop, nbase, pad, k, sh(3)
   logical                              :: has_w, has_e

   iostat = 0_I4P
   one_sided = .false.
   n = mesh%blocks(b)%stored()
   fields = self%needs()
   do k = 1_I4P, size(fields, kind=I4P)
      if (.not. mesh%blocks(b)%fields(fields(k))%is_loaded()) then
         iostat = 1_I4P
         return
      endif
   enddo
   wreq(1, :) = max(1_I4P, window(1, :))
   wreq(2, :) = min(n, window(2, :))
   v_lo = wreq(1, :)
   if (self%plain > 0_I4P) then
      if (associated(mesh%blocks(b)%fields(self%plain)%v_view)) then
         v = mesh%blocks(b)%fields(self%plain)%v_view(wreq(1, 1):wreq(2, 1), wreq(1, 2):wreq(2, 2), wreq(1, 3):wreq(2, 3))
      else
         v = mesh%blocks(b)%fields(self%plain)%v(wreq(1, 1):wreq(2, 1), wreq(1, 2):wreq(2, 2), wreq(1, 3):wreq(2, 3))
      endif
      layers = mesh%blocks(b)%ghosts
      return
   endif

   nop = size(self%operators, kind=I4P)
   nbase = self%fields + self%ncoords
   pad = merge(max(nop + 1_I4P, 2_I4P), 0_I4P, nop > 0_I4P)
   if (mesh%blocks(b)%kind == BLOCK_CURVILINEAR .and. nop > 0_I4P) pad = max(2_I4P * nop, 2_I4P)
   halo_w(1, :) = max(1_I4P, wreq(1, :) - pad)
   halo_w(2, :) = min(n, wreq(2, :) + pad)
   h_lo = halo_w(1, :)
   sh = halo_w(2, :) - halo_w(1, :) + 1_I4P

   allocate(columns(sh(1), sh(2), sh(3), nop))
   allocate(depth(2, 3, nbase + nop))
   do k = 1_I4P, nbase
      depth(:, :, k) = mesh%blocks(b)%ghosts
   enddo
   do k = 1_I4P, nop
      cur_w = halo_w
      c_lo = cur_w(1, :)
      if (self%operators(k)%op <= OP_GRAD) then
         call evaluate_cells(self%operators(k)%args(1), mesh%blocks(b), self%fields, self%ncoords, self%coord_kind, &
                             self%null_axis, columns, h_lo, depth, k - 1_I4P, cur_w, operand, layers)
         call differences(self%operators(k)%op, mesh%blocks(b), mesh%null_axis, operand, c_lo, layers, cur_w, &
                          columns(:, :, :, k), h_lo, depth(:, :, nbase + k), one_sided)
      else
         call evaluate_cells(self%operators(k)%args(1), mesh%blocks(b), self%fields, self%ncoords, self%coord_kind, &
                             self%null_axis, columns, h_lo, depth, k - 1_I4P, cur_w, operand, layers)
         call evaluate_cells(self%operators(k)%args(2), mesh%blocks(b), self%fields, self%ncoords, self%coord_kind, &
                             self%null_axis, columns, h_lo, depth, k - 1_I4P, cur_w, op_v, lay_v)
         layers = min(layers, lay_v)
         has_w = self%operators(k)%nargs >= 3_I4P
         has_e = self%operators(k)%nargs >= 4_I4P
         if (has_w) then
            call evaluate_cells(self%operators(k)%args(3), mesh%blocks(b), self%fields, self%ncoords, self%coord_kind, &
                                self%null_axis, columns, h_lo, depth, k - 1_I4P, cur_w, op_w, lay_w)
            layers = min(layers, lay_w)
         else
            if (allocated(op_w)) deallocate(op_w)
            allocate(op_w(1, 1, 1)) ; op_w = 0.0_R8P
         endif
         if (has_e) then
            call evaluate_cells(self%operators(k)%args(4), mesh%blocks(b), self%fields, self%ncoords, self%coord_kind, &
                                self%null_axis, columns, h_lo, depth, k - 1_I4P, cur_w, op_e, lay_e)
            layers = min(layers, lay_e)
         else
            if (allocated(op_e)) deallocate(op_e)
            allocate(op_e(1, 1, 1)) ; op_e = OMEGA_EPS_DEF
         endif
         call velocity_gradient_op(self%operators(k)%op, mesh%blocks(b), mesh%null_axis, operand, op_v, has_w, op_w, &
                                   has_e, op_e, c_lo, layers, cur_w, columns(:, :, :, k), h_lo, &
                                   depth(:, :, nbase + k), one_sided)
      endif
   enddo
   call evaluate_cells(self%expression, mesh%blocks(b), self%fields, self%ncoords, self%coord_kind, self%null_axis, &
                       columns, h_lo, depth, nop, wreq, v, layers)
   endsubroutine on_block_window_numeric

   subroutine on_block(self, mesh, b, window, v, layers, iostat, iomsg, host)
   !< Public full-block indexed wrapper around `on_block_window`.
   class(field_expression),       intent(inout)           :: self        !< Field.
   type(mesh_object),             intent(in)              :: mesh        !< Mesh.
   integer(I4P),                  intent(in)              :: b           !< Block.
   integer(I4P),                  intent(in)              :: window(2,3) !< Cells wanted.
   real(R8P), allocatable,        intent(out)             :: v(:,:,:)    !< Values (full stored shape).
   integer(I4P),                  intent(out)             :: layers(2,3) !< Valid ghost layers.
   integer(I4P),                  intent(out)             :: iostat      !< 0 on success.
   character(len=:), allocatable, intent(out)             :: iomsg       !< Error message.
   class(expression_host),        intent(inout), optional :: host        !< Interpreter.
   real(R8P), allocatable                                 :: vw(:,:,:)   !< Windowed values.
   integer(I4P)                                           :: v_lo(3), n(3), w1(3), w2(3) !< Bounds.

   call self%on_block_window(mesh, b, window, vw, v_lo, layers, iostat, iomsg, host)
   if (iostat /= 0_I4P) return
   n = mesh%blocks(b)%stored()
   if (all(v_lo == 1_I4P) .and. all(shape(vw, kind=I4P) == n)) then
      call move_alloc(vw, v)
   else
      allocate(v(n(1), n(2), n(3)))
      v = ieee_value(1.0_R8P, ieee_quiet_nan)
      w1 = v_lo
      w2 = v_lo + shape(vw, kind=I4P) - 1_I4P
      v(w1(1):w2(1), w1(2):w2(2), w1(3):w2(3)) = vw
   endif
   endsubroutine on_block

   subroutine on_block_window(self, mesh, b, window, v, v_lo, layers, iostat, iomsg, host)
   !< Compute the values of the field on block `b` ONLY inside `window`, allocating compact window-sized temporaries.
   class(field_expression),       intent(inout)           :: self        !< Field.
   type(mesh_object),             intent(in)              :: mesh        !< Mesh, needed fields in memory.
   integer(I4P),                  intent(in)              :: b           !< Block.
   integer(I4P),                  intent(in)              :: window(2,3) !< First and last block cell wanted.
   real(R8P), allocatable,        intent(out)             :: v(:,:,:)    !< Compact values `(w_hi - w_lo + 1)`.
   integer(I4P),                  intent(out)             :: v_lo(3)     !< Block index of `v(1,1,1)`.
   integer(I4P),                  intent(out)             :: layers(2,3) !< Valid ghost layers.
   integer(I4P),                  intent(out)             :: iostat      !< 0 on success.
   character(len=:), allocatable, intent(out)             :: iomsg       !< Error message.
   class(expression_host),        intent(inout), optional :: host        !< Interpreter.
   real(R8P),    allocatable                              :: columns(:,:,:,:) !< Windowed operator results.
   real(R8P),    allocatable                              :: operand(:,:,:)   !< Windowed operand (or u).
   real(R8P),    allocatable                              :: op_v(:,:,:), op_w(:,:,:), op_e(:,:,:) !< Vector operands.
   integer(I4P), allocatable                              :: depth(:,:,:)     !< Ghost layers per column.
   integer(I4P), allocatable                              :: fields(:)        !< Needed fields.
   integer(I4P)                                           :: wreq(2,3), halo_w(2,3), cur_w(2,3) !< Windows.
   integer(I4P)                                           :: h_lo(3), c_lo(3), lay_v(2,3), lay_w(2,3), lay_e(2,3) !< Bounds.
   integer(I4P)                                           :: n(3), nop, nbase, pad, k, sh(3) !< Sizes.
   logical                                                :: has_w, has_e     !< Optional vector args present.

   iostat = 0_I4P
   iomsg = ''
   n = mesh%blocks(b)%stored()
   fields = self%needs()
   do k = 1_I4P, size(fields, kind=I4P)
      if (.not. mesh%blocks(b)%fields(fields(k))%is_loaded()) then
         call fail('the field '//trim(mesh%field_names(fields(k)))//' of the block '//trim(mesh%blocks(b)%name)// &
                   ' is not in memory', iostat, iomsg)
         return
      endif
   enddo
   wreq(1, :) = max(1_I4P, window(1, :))
   wreq(2, :) = min(n, window(2, :))
   v_lo = wreq(1, :)
   if (self%plain > 0_I4P) then
      if (associated(mesh%blocks(b)%fields(self%plain)%v_view)) then
         v = mesh%blocks(b)%fields(self%plain)%v_view(wreq(1, 1):wreq(2, 1), wreq(1, 2):wreq(2, 2), wreq(1, 3):wreq(2, 3))
      else
         v = mesh%blocks(b)%fields(self%plain)%v(wreq(1, 1):wreq(2, 1), wreq(1, 2):wreq(2, 2), wreq(1, 3):wreq(2, 3))
      endif
      layers = mesh%blocks(b)%ghosts
      return
   endif

   nop = size(self%operators, kind=I4P)
   nbase = self%fields + self%ncoords
   ! Curvilinear laplacian takes two passes; 3-point one-sided stencils at boundaries need +2 cells.
   pad = merge(max(nop + 1_I4P, 2_I4P), 0_I4P, nop > 0_I4P)
   if (mesh%blocks(b)%kind == BLOCK_CURVILINEAR .and. nop > 0_I4P) pad = max(2_I4P * nop, 2_I4P)
   halo_w(1, :) = max(1_I4P, wreq(1, :) - pad)
   halo_w(2, :) = min(n, wreq(2, :) + pad)
   h_lo = halo_w(1, :)
   sh = halo_w(2, :) - halo_w(1, :) + 1_I4P

   allocate(columns(sh(1), sh(2), sh(3), nop))
   allocate(depth(2, 3, nbase + nop))
   do k = 1_I4P, nbase
      depth(:, :, k) = mesh%blocks(b)%ghosts
   enddo
   do k = 1_I4P, nop
      cur_w = halo_w
      c_lo = cur_w(1, :)
      if (self%operators(k)%op <= OP_GRAD) then
         call evaluate_cells(self%operators(k)%args(1), mesh%blocks(b), self%fields, self%ncoords, self%coord_kind, &
                             self%null_axis, columns, h_lo, depth, k - 1_I4P, cur_w, operand, layers, host)
         call differences(self%operators(k)%op, mesh%blocks(b), mesh%null_axis, operand, c_lo, layers, cur_w, &
                          columns(:, :, :, k), h_lo, depth(:, :, nbase + k), self%one_sided)
      else
         call evaluate_cells(self%operators(k)%args(1), mesh%blocks(b), self%fields, self%ncoords, self%coord_kind, &
                             self%null_axis, columns, h_lo, depth, k - 1_I4P, cur_w, operand, layers, host)
         call evaluate_cells(self%operators(k)%args(2), mesh%blocks(b), self%fields, self%ncoords, self%coord_kind, &
                             self%null_axis, columns, h_lo, depth, k - 1_I4P, cur_w, op_v, lay_v, host)
         layers = min(layers, lay_v)
         has_w = self%operators(k)%nargs >= 3_I4P
         has_e = self%operators(k)%nargs >= 4_I4P
         if (has_w) then
            call evaluate_cells(self%operators(k)%args(3), mesh%blocks(b), self%fields, self%ncoords, self%coord_kind, &
                                self%null_axis, columns, h_lo, depth, k - 1_I4P, cur_w, op_w, lay_w, host)
            layers = min(layers, lay_w)
         else
            if (allocated(op_w)) deallocate(op_w)
            allocate(op_w(1, 1, 1))
            op_w = 0.0_R8P
         endif
         if (has_e) then
            call evaluate_cells(self%operators(k)%args(4), mesh%blocks(b), self%fields, self%ncoords, self%coord_kind, &
                                self%null_axis, columns, h_lo, depth, k - 1_I4P, cur_w, op_e, lay_e, host)
            layers = min(layers, lay_e)
         else
            if (allocated(op_e)) deallocate(op_e)
            allocate(op_e(1, 1, 1))
            op_e = OMEGA_EPS_DEF
         endif
         call velocity_gradient_op(self%operators(k)%op, mesh%blocks(b), mesh%null_axis, operand, op_v, has_w, op_w, &
                                   has_e, op_e, c_lo, layers, cur_w, columns(:, :, :, k), h_lo, &
                                   depth(:, :, nbase + k), self%one_sided)
      endif
   enddo
   call evaluate_cells(self%expression, mesh%blocks(b), self%fields, self%ncoords, self%coord_kind, self%null_axis, &
                       columns, h_lo, depth, nop, wreq, v, layers, host)
   endsubroutine on_block_window

   subroutine evaluate_cells(expression, block, fields, ncoords, coord_kind, null_axis, columns, col_lo, depth, &
                             computed_columns, window, v, layers, host)
   !< Evaluate `expression` on `window` into compact array `v(window(2,:) - window(1,:) + 1)`.
   type(expression_object), intent(in)              :: expression       !< Compiled expression.
   type(mesh_block),        intent(in)              :: block            !< Block.
   integer(I4P),            intent(in)              :: fields           !< Mesh field count.
   integer(I4P),            intent(in)              :: ncoords          !< Synthetic coordinate count.
   integer(I4P),            intent(in)              :: coord_kind(8)    !< Coordinate kind per synthetic column.
   logical,                 intent(in)              :: null_axis(3)     !< Null axes.
   real(R8P),               intent(in)              :: columns(:,:,:,:) !< Windowed operator results.
   integer(I4P),            intent(in)              :: col_lo(3)        !< Block index of `columns(1,1,1,:)`.
   integer(I4P),            intent(in)              :: depth(:,:,:)     !< Valid ghost layers per column.
   integer(I4P),            intent(in)              :: computed_columns !< Operators computed so far.
   integer(I4P),            intent(in)              :: window(2,3)      !< Target block cell range.
   real(R8P), allocatable,  intent(out)             :: v(:,:,:)         !< Compact output array.
   integer(I4P),            intent(out)             :: layers(2,3)      !< Valid ghost layers.
   class(expression_host),  intent(inout), optional :: host             !< Interpreter.
   integer(I4P)                                     :: nbase            !< fields + ncoords.
   real(R8P)                                        :: row(fields + ncoords + computed_columns) !< Scalar fallback row.
   integer(I4P)                                     :: used_idx(fields + ncoords + computed_columns), n_used !< Active cols.
   integer(I4P)                                     :: first(3), last(3), sh(3), off(3), coff(3) !< Index maps.
   integer(I4P)                                     :: i, j, k, c, u, pc, ck !< Counters.
   integer(I4P)                                     :: w1(3), w2(3), c1(3), c2(3) !< Slice bounds.

   nbase = fields + ncoords
   off = window(1, :) - 1_I4P
   coff = col_lo - 1_I4P
   sh = window(2, :) - window(1, :) + 1_I4P
   allocate(v(sh(1), sh(2), sh(3)))
   layers = block%ghosts
   n_used = 0_I4P
   do c = 1_I4P, nbase + computed_columns
      if (expression%reads_column(c)) then
         n_used = n_used + 1_I4P
         used_idx(n_used) = c
         layers = min(layers, depth(:, :, c))
      endif
   enddo
   first = max(window(1, :), block%ghosts(1, :) + 1_I4P - layers(1, :))
   last = min(window(2, :), block%ghosts(1, :) + block%cells + layers(2, :))
   if (any(first > window(1, :)) .or. any(last < window(2, :))) v = ieee_value(1.0_R8P, ieee_quiet_nan)
   if (any(first > last)) return

   ! Fast path 1: expression is a single plain column -> contiguous slice copy, 0 VM calls!
   pc = single_column_of(expression)
   if (pc > 0_I4P) then
      w1 = first - off ; w2 = last - off
      if (pc <= fields) then
         if (associated(block%fields(pc)%v_view)) then
            v(w1(1):w2(1), w1(2):w2(2), w1(3):w2(3)) = &
               block%fields(pc)%v_view(first(1):last(1), first(2):last(2), first(3):last(3))
         else
            v(w1(1):w2(1), w1(2):w2(2), w1(3):w2(3)) = &
               block%fields(pc)%v(first(1):last(1), first(2):last(2), first(3):last(3))
         endif
      elseif (pc <= nbase) then
         ck = coord_kind(pc - fields)
         do k = first(3), last(3)
            do j = first(2), last(2)
               do i = first(1), last(1)
                  v(i - off(1), j - off(2), k - off(3)) = coord_value(block, null_axis, ck, i, j, k)
               enddo
            enddo
         enddo
      else
         c1 = first - coff ; c2 = last - coff
         v(w1(1):w2(1), w1(2):w2(2), w1(3):w2(3)) = &
            columns(c1(1):c2(1), c1(2):c2(2), c1(3):c2(3), pc - nbase)
      endif
      return
   endif

   ! Fast path 2: pure-real arithmetic expression -> 64-wide SIMD vectorized chunk VM!
   if (can_vectorize(expression)) then
      call evaluate_vectorized(expression, block, fields, ncoords, coord_kind, null_axis, columns, coff, first, last, &
                               off, v)
      return
   endif

   ! General fallback: scalar gnuplot expression evaluator with compacted column gather
   row = ieee_value(1.0_R8P, ieee_quiet_nan)
   do k = first(3), last(3)
      do j = first(2), last(2)
         do i = first(1), last(1)
            do u = 1_I4P, n_used
               c = used_idx(u)
               if (c <= fields) then
                  if (associated(block%fields(c)%v_view)) then
                     row(c) = block%fields(c)%v_view(i, j, k)
                  else
                     row(c) = block%fields(c)%v(i, j, k)
                  endif
               elseif (c <= nbase) then
                  row(c) = coord_value(block, null_axis, coord_kind(c - fields), i, j, k)
               else
                  row(c) = columns(i - coff(1), j - coff(2), k - coff(3), c - nbase)
               endif
            enddo
            v(i - off(1), j - off(2), k - off(3)) = expression%evaluate(row, 0_I4P, host=host)
         enddo
      enddo
   enddo
   endsubroutine evaluate_cells

   pure function coord_value(block, null_axis, ck, i, j, k) result(val)
   !< Cell-center coordinate `ck` (1=x, 2=y, 3=z, 4=r) at stored cell `(i, j, k)`.
   type(mesh_block), intent(in) :: block        !< Block.
   logical,          intent(in) :: null_axis(3) !< Null axes.
   integer(I4P),     intent(in) :: ck, i, j, k  !< Coordinate kind and cell indices.
   real(R8P)                    :: val          !< Coordinate value.
   real(R8P)                    :: p(3)         !< Cell center.

   if (block%kind == BLOCK_CURVILINEAR .and. allocated(block%xyz)) then
      p = block%cell_center(i, j, k)
      select case (ck)
      case (1_I4P) ; val = p(1)
      case (2_I4P) ; val = p(2)
      case (3_I4P) ; val = p(3)
      case default
         if (null_axis(3)) then
            val = abs(p(2))
         elseif (null_axis(2)) then
            val = abs(p(3))
         else
            val = hypot(p(2), p(3))
         endif
      endselect
   else
      select case (ck)
      case (1_I4P) ; val = block%center(1_I4P, i)
      case (2_I4P) ; val = block%center(2_I4P, j)
      case (3_I4P) ; val = block%center(3_I4P, k)
      case default
         if (null_axis(3)) then
            val = abs(block%center(2_I4P, j))
         elseif (null_axis(2)) then
            val = abs(block%center(3_I4P, k))
         else
            val = hypot(block%center(2_I4P, j), block%center(3_I4P, k))
         endif
      endselect
   endif
   endfunction coord_value

   pure function single_column_of(expr) result(col)
   !< Return column index `> 0` if `expr` is literally a single `OP_COLUMN` instruction, else `0`.
   type(expression_object), intent(in) :: expr !< Compiled expression.
   integer(I4P)                        :: col  !< Column index or 0.

   col = 0_I4P
   if (.not. allocated(expr%code)) return
   if (size(expr%code) == 1) then
      if (expr%code(1)%op == OP_COLUMN .and. expr%code(1)%arg >= 1_I4P) col = expr%code(1)%arg
   endif
   endfunction single_column_of

   pure function can_vectorize(expr) result(yes)
   !< Whether `expr%code` uses only pure-real SIMD-safe arithmetic opcodes (no strings, branches, recursion, blocks).
   type(expression_object), intent(in) :: expr !< Compiled expression.
   logical                             :: yes  !< Vectorizable.
   integer(I4P)                        :: ip, fn !< Instruction, function index.
   character(len=16)                   :: fname !< Function name.

   yes = .false.
   if (.not. allocated(expr%code) .or. expr%recursive .or. expr%degrees) return
   if (expr%depth < 1_I4P .or. expr%depth > 64_I4P) return
   do ip = 1_I4P, size(expr%code, kind=I4P)
      select case (expr%code(ip)%op)
      case (OP_CONSTANT)
         if (expr%code(ip)%v%is_string .or. expr%code(ip)%v%is_undef .or. expr%code(ip)%v%im /= 0.0_R8P) return
      case (OP_COLUMN)
         if (expr%code(ip)%arg < 1_I4P) return
      case (OP_NEGATE, OP_ADD, OP_SUBTRACT, OP_MULTIPLY, OP_DIVIDE, OP_POWER)
         continue
      case (OP_FUNCTION)
         fn = expr%code(ip)%arg
         if (fn < 1_I4P .or. fn > size(FUNCTIONS, kind=I4P)) return
         fname = trim(FUNCTIONS(fn))
         select case (trim(fname))
         case ('abs', 'sqrt', 'exp', 'log', 'log10', 'sin', 'cos', 'tan', 'sinh', 'cosh', 'tanh')
            continue
         case default
            return
         endselect
      case default
         return
      endselect
   enddo
   yes = .true.
   endfunction can_vectorize

   pure subroutine evaluate_vectorized(expr, block, fields, ncoords, coord_kind, null_axis, columns, coff, &
                                       first, last, off, v)
   !< Evaluate a pure-real expression in contiguous stride-1 `VM_CHUNK`-wide chunks along `i`.
   type(expression_object), intent(in)    :: expr            !< Compiled expression.
   type(mesh_block),        intent(in)    :: block           !< Block.
   integer(I4P),            intent(in)    :: fields          !< Mesh field count.
   integer(I4P),            intent(in)    :: ncoords         !< Synthetic coordinate count.
   integer(I4P),            intent(in)    :: coord_kind(8)   !< Coordinate kind per synthetic column.
   logical,                 intent(in)    :: null_axis(3)    !< Null axes.
   real(R8P),               intent(in)    :: columns(:,:,:,:) !< Windowed operator results.
   integer(I4P),            intent(in)    :: coff(3)         !< Offset `col_lo - 1`.
   integer(I4P),            intent(in)    :: first(3), last(3) !< Active block indices.
   integer(I4P),            intent(in)    :: off(3)          !< Offset `window(1,:) - 1`.
   real(R8P),               intent(inout) :: v(:,:,:)        !< Output compact array.
   real(R8P)                              :: stk(VM_CHUNK, max(expr%depth, 1_I4P)) !< Vector stack.
   real(R8P)                              :: cval, nan_v, base, expo !< Constants, temporaries.
   integer(I4P)                           :: k, j, i0, i1, m, ip, sp, col, ii, kc, jc, ic0, ic1, ncode, nbase, ck !< Counters.
   character(len=16)                      :: fname           !< Math function name.

   nan_v = ieee_value(1.0_R8P, ieee_quiet_nan)
   ncode = size(expr%code, kind=I4P)
   nbase = fields + ncoords
   do k = first(3), last(3)
      kc = k - coff(3)
      do j = first(2), last(2)
         jc = j - coff(2)
         do i0 = first(1), last(1), VM_CHUNK
            i1 = min(i0 + VM_CHUNK - 1_I4P, last(1))
            m = i1 - i0 + 1_I4P
            ic0 = i0 - coff(1) ; ic1 = i1 - coff(1)
            sp = 0_I4P
            do ip = 1_I4P, ncode
               select case (expr%code(ip)%op)
               case (OP_CONSTANT)
                  sp = sp + 1_I4P
                  cval = expr%code(ip)%v%r
                  if (expr%code(ip)%v%is_int) cval = real(expr%code(ip)%v%i, R8P)
                  stk(1:m, sp) = cval
               case (OP_COLUMN)
                  sp = sp + 1_I4P
                  col = expr%code(ip)%arg
                  if (col <= fields) then
                     if (associated(block%fields(col)%v_view)) then
                        stk(1:m, sp) = block%fields(col)%v_view(i0:i1, j, k)
                     else
                        stk(1:m, sp) = block%fields(col)%v(i0:i1, j, k)
                     endif
                  elseif (col <= nbase) then
                     ck = coord_kind(col - fields)
                     do ii = 1_I4P, m
                        stk(ii, sp) = coord_value(block, null_axis, ck, i0 + ii - 1_I4P, j, k)
                     enddo
                  else
                     stk(1:m, sp) = columns(ic0:ic1, jc, kc, col - nbase)
                  endif
               case (OP_NEGATE)
                  stk(1:m, sp) = -stk(1:m, sp)
               case (OP_ADD)
                  stk(1:m, sp - 1_I4P) = stk(1:m, sp - 1_I4P) + stk(1:m, sp)
                  sp = sp - 1_I4P
               case (OP_SUBTRACT)
                  stk(1:m, sp - 1_I4P) = stk(1:m, sp - 1_I4P) - stk(1:m, sp)
                  sp = sp - 1_I4P
               case (OP_MULTIPLY)
                  stk(1:m, sp - 1_I4P) = stk(1:m, sp - 1_I4P) * stk(1:m, sp)
                  sp = sp - 1_I4P
               case (OP_DIVIDE)
                  do ii = 1_I4P, m
                     if (stk(ii, sp) == 0.0_R8P .or. .not. ieee_is_finite(stk(ii, sp))) then
                        stk(ii, sp - 1_I4P) = nan_v
                     else
                        stk(ii, sp - 1_I4P) = stk(ii, sp - 1_I4P) / stk(ii, sp)
                     endif
                  enddo
                  sp = sp - 1_I4P
               case (OP_POWER)
                  do ii = 1_I4P, m
                     base = stk(ii, sp - 1_I4P)
                     expo = stk(ii, sp)
                     if (expo == 2.0_R8P) then
                        stk(ii, sp - 1_I4P) = base * base
                     elseif (expo == 0.5_R8P) then
                        stk(ii, sp - 1_I4P) = merge(sqrt(max(base, 0.0_R8P)), nan_v, base >= 0.0_R8P)
                     elseif (base > 0.0_R8P) then
                        stk(ii, sp - 1_I4P) = base**expo
                     elseif (base == 0.0_R8P .and. expo > 0.0_R8P) then
                        stk(ii, sp - 1_I4P) = 0.0_R8P
                     elseif (abs(expo - anint(expo)) == 0.0_R8P .and. abs(expo) <= 100.0_R8P) then
                        stk(ii, sp - 1_I4P) = base**nint(expo, I4P)
                     else
                        stk(ii, sp - 1_I4P) = nan_v
                     endif
                  enddo
                  sp = sp - 1_I4P
               case (OP_FUNCTION)
                  fname = trim(FUNCTIONS(expr%code(ip)%arg))
                  select case (trim(fname))
                  case ('abs')
                     stk(1:m, sp) = abs(stk(1:m, sp))
                  case ('sqrt')
                     do ii = 1_I4P, m
                        if (stk(ii, sp) >= 0.0_R8P) then
                           stk(ii, sp) = sqrt(stk(ii, sp))
                        else
                           stk(ii, sp) = nan_v
                        endif
                     enddo
                  case ('exp')
                     do ii = 1_I4P, m
                        if (stk(ii, sp) < 700.0_R8P) then
                           stk(ii, sp) = exp(stk(ii, sp))
                        else
                           stk(ii, sp) = nan_v
                        endif
                     enddo
                  case ('log')
                     do ii = 1_I4P, m
                        if (stk(ii, sp) > 0.0_R8P) then
                           stk(ii, sp) = log(stk(ii, sp))
                        else
                           stk(ii, sp) = nan_v
                        endif
                     enddo
                  case ('log10')
                     do ii = 1_I4P, m
                        if (stk(ii, sp) > 0.0_R8P) then
                           stk(ii, sp) = log10(stk(ii, sp))
                        else
                           stk(ii, sp) = nan_v
                        endif
                     enddo
                  case ('sin')
                     stk(1:m, sp) = sin(stk(1:m, sp))
                  case ('cos')
                     stk(1:m, sp) = cos(stk(1:m, sp))
                  case ('tan')
                     stk(1:m, sp) = tan(stk(1:m, sp))
                  case ('sinh')
                     stk(1:m, sp) = sinh(stk(1:m, sp))
                  case ('cosh')
                     stk(1:m, sp) = cosh(stk(1:m, sp))
                  case ('tanh')
                     stk(1:m, sp) = tanh(stk(1:m, sp))
                  endselect
               endselect
            enddo
            v(i0 - off(1):i1 - off(1), j - off(2), k - off(3)) = stk(1:m, 1)
         enddo
      enddo
   enddo
   endsubroutine evaluate_vectorized

   !--- Differential operators (stride-1 uniform/rectilinear + curvilinear metric Jacobian) -----------------------------

   pure subroutine differences(op, block, null_axis, f, f_lo, layers, window, d, d_lo, left, one_sided)
   !< Apply operator `op` to compact array `f` (starting at block index `f_lo`) and write into `d` (starting at `d_lo`).
   integer(I4P),     intent(in)    :: op           !< Operator.
   type(mesh_block), intent(in)    :: block        !< Block.
   logical,          intent(in)    :: null_axis(3) !< Null axes.
   real(R8P),        intent(in)    :: f(:,:,:)     !< Operand values.
   integer(I4P),     intent(in)    :: f_lo(3)      !< Block index of `f(1,1,1)`.
   integer(I4P),     intent(in)    :: layers(2,3)  !< Valid ghost layers of `f`.
   integer(I4P),     intent(in)    :: window(2,3)  !< Active block cell range.
   real(R8P),        intent(out)   :: d(:,:,:)     !< Result array.
   integer(I4P),     intent(in)    :: d_lo(3)      !< Block index of `d(1,1,1)`.
   integer(I4P),     intent(out)   :: left(2,3)    !< Remaining valid ghost layers.
   logical,          intent(inout) :: one_sided    !< Set if a difference was one-sided.
   integer(I4P)                    :: low(3), high(3), first(3), last(3) !< Block index ranges.
   integer(I4P)                    :: foff(3), doff(3), order, a, m, i, j, k !< Indexing.
   integer(I4P)                    :: i_int0, i_int1, s(3), s_x(3) !< Stencils.
   real(R8P)                       :: w(3), w_x(3), inv2h, invh2, t !< Weights.
   real(R8P), allocatable          :: sum_of(:,:,:) !< Compact accumulator `(first:last)`.
   integer(I4P)                    :: sh(3), soff(3) !< Accumulator bounds.

   if (block%kind == BLOCK_CURVILINEAR .and. allocated(block%xyz)) then
      call differences_curvilinear(op, block, null_axis, f, f_lo, layers, window, d, d_lo, left, one_sided)
      return
   endif

   foff = f_lo - 1_I4P
   doff = d_lo - 1_I4P
   left = layers
   do a = 1_I4P, 3_I4P
      if (.not. null_axis(a)) left(:, a) = max(layers(:, a) - 1_I4P, 0_I4P)
   enddo
   low = max(window(1, :), block%ghosts(1, :) + 1_I4P - layers(1, :))
   high = min(window(2, :), block%ghosts(1, :) + block%cells + layers(2, :))
   first = max(window(1, :), block%ghosts(1, :) + 1_I4P - left(1, :))
   last = min(window(2, :), block%ghosts(1, :) + block%cells + left(2, :))

   if (any(first > d_lo) .or. any(last < d_lo + shape(d, kind=I4P) - 1_I4P)) d = ieee_value(1.0_R8P, ieee_quiet_nan)
   if (any(first > last)) return

   order = merge(2_I4P, 1_I4P, op == OP_LAPLACIAN)
   sh = last - first + 1_I4P
   soff = first - 1_I4P
   allocate(sum_of(sh(1), sh(2), sh(3)))
   sum_of = 0.0_R8P

   do a = 1_I4P, 3_I4P
      if (op >= OP_DDX .and. op < OP_LAPLACIAN .and. a /= op - OP_DDX + 1_I4P) cycle
      if (null_axis(a)) cycle
      if (first(a) - 1_I4P < block%ghosts(1, a) + 1_I4P - layers(1, a) .or. &
          last(a) + 1_I4P > block%ghosts(1, a) + block%cells(a) + layers(2, a)) one_sided = .true.

      select case (a)
      case (1_I4P)
         ! Stride-1 inner `i` loop! Fast path for uniform interior cells.
         if (block%kind /= BLOCK_RECTILINEAR) then
            i_int0 = max(first(1), low(1) + 1_I4P)
            i_int1 = min(last(1), high(1) - 1_I4P)
            inv2h = 0.5_R8P / block%spacing(1)
            invh2 = 1.0_R8P / (block%spacing(1)**2)
            do k = first(3), last(3)
               do j = first(2), last(2)
                  ! Left boundary (if one-sided)
                  do i = first(1), min(i_int0 - 1_I4P, last(1))
                     call stencil(block, 1_I4P, i, low(1), high(1), order, s_x, w_x)
                     t = w_x(1) * f(s_x(1) - foff(1), j - foff(2), k - foff(3)) + &
                         w_x(2) * f(s_x(2) - foff(1), j - foff(2), k - foff(3)) + &
                         w_x(3) * f(s_x(3) - foff(1), j - foff(2), k - foff(3))
                     sum_of(i - soff(1), j - soff(2), k - soff(3)) = sum_of(i - soff(1), j - soff(2), k - soff(3)) + &
                                                                     merge(t * t, t, op == OP_GRAD)
                  enddo
                  ! Interior stride-1 vectorized loop
                  if (op == OP_GRAD) then
                     do i = i_int0, i_int1
                        t = inv2h * (f(i + 1_I4P - foff(1), j - foff(2), k - foff(3)) - &
                                     f(i - 1_I4P - foff(1), j - foff(2), k - foff(3)))
                        sum_of(i - soff(1), j - soff(2), k - soff(3)) = sum_of(i - soff(1), j - soff(2), k - soff(3)) + t * t
                     enddo
                  elseif (op == OP_LAPLACIAN) then
                     do i = i_int0, i_int1
                        t = invh2 * (f(i + 1_I4P - foff(1), j - foff(2), k - foff(3)) - &
                                     2.0_R8P * f(i - foff(1), j - foff(2), k - foff(3)) + &
                                     f(i - 1_I4P - foff(1), j - foff(2), k - foff(3)))
                        sum_of(i - soff(1), j - soff(2), k - soff(3)) = sum_of(i - soff(1), j - soff(2), k - soff(3)) + t
                     enddo
                  else
                     do i = i_int0, i_int1
                        t = inv2h * (f(i + 1_I4P - foff(1), j - foff(2), k - foff(3)) - &
                                     f(i - 1_I4P - foff(1), j - foff(2), k - foff(3)))
                        sum_of(i - soff(1), j - soff(2), k - soff(3)) = sum_of(i - soff(1), j - soff(2), k - soff(3)) + t
                     enddo
                  endif
                  ! Right boundary (if one-sided)
                  do i = max(i_int1 + 1_I4P, first(1)), last(1)
                     call stencil(block, 1_I4P, i, low(1), high(1), order, s_x, w_x)
                     t = w_x(1) * f(s_x(1) - foff(1), j - foff(2), k - foff(3)) + &
                         w_x(2) * f(s_x(2) - foff(1), j - foff(2), k - foff(3)) + &
                         w_x(3) * f(s_x(3) - foff(1), j - foff(2), k - foff(3))
                     sum_of(i - soff(1), j - soff(2), k - soff(3)) = sum_of(i - soff(1), j - soff(2), k - soff(3)) + &
                                                                     merge(t * t, t, op == OP_GRAD)
                  enddo
               enddo
            enddo
         else
            block
               integer(I4P) :: sx(3, sh(1))
               real(R8P)    :: wx(3, sh(1))
               do i = first(1), last(1)
                  call stencil(block, 1_I4P, i, low(1), high(1), order, sx(:, i - soff(1)), wx(:, i - soff(1)))
               enddo
               sx = sx - foff(1)
               do k = first(3), last(3)
                  do j = first(2), last(2)
                     do i = 1_I4P, sh(1)
                        t = wx(1, i) * f(sx(1, i), j - foff(2), k - foff(3)) + &
                            wx(2, i) * f(sx(2, i), j - foff(2), k - foff(3)) + &
                            wx(3, i) * f(sx(3, i), j - foff(2), k - foff(3))
                        sum_of(i, j - soff(2), k - soff(3)) = sum_of(i, j - soff(2), k - soff(3)) + &
                                                              merge(t * t, t, op == OP_GRAD)
                     enddo
                  enddo
               enddo
            endblock
         endif
      case (2_I4P)
         do m = first(2), last(2)
            call stencil(block, 2_I4P, m, low(2), high(2), order, s, w)
            s = s - foff(2)
            if (op == OP_GRAD) then
               do k = first(3), last(3)
                  do i = first(1), last(1)
                     t = w(1) * f(i - foff(1), s(1), k - foff(3)) + &
                         w(2) * f(i - foff(1), s(2), k - foff(3)) + &
                         w(3) * f(i - foff(1), s(3), k - foff(3))
                     sum_of(i - soff(1), m - soff(2), k - soff(3)) = sum_of(i - soff(1), m - soff(2), k - soff(3)) + t * t
                  enddo
               enddo
            else
               do k = first(3), last(3)
                  do i = first(1), last(1)
                     t = w(1) * f(i - foff(1), s(1), k - foff(3)) + &
                         w(2) * f(i - foff(1), s(2), k - foff(3)) + &
                         w(3) * f(i - foff(1), s(3), k - foff(3))
                     sum_of(i - soff(1), m - soff(2), k - soff(3)) = sum_of(i - soff(1), m - soff(2), k - soff(3)) + t
                  enddo
               enddo
            endif
         enddo
      case default
         do m = first(3), last(3)
            call stencil(block, 3_I4P, m, low(3), high(3), order, s, w)
            s = s - foff(3)
            if (op == OP_GRAD) then
               do j = first(2), last(2)
                  do i = first(1), last(1)
                     t = w(1) * f(i - foff(1), j - foff(2), s(1)) + &
                         w(2) * f(i - foff(1), j - foff(2), s(2)) + &
                         w(3) * f(i - foff(1), j - foff(2), s(3))
                     sum_of(i - soff(1), j - soff(2), m - soff(3)) = sum_of(i - soff(1), j - soff(2), m - soff(3)) + t * t
                  enddo
               enddo
            else
               do j = first(2), last(2)
                  do i = first(1), last(1)
                     t = w(1) * f(i - foff(1), j - foff(2), s(1)) + &
                         w(2) * f(i - foff(1), j - foff(2), s(2)) + &
                         w(3) * f(i - foff(1), j - foff(2), s(3))
                     sum_of(i - soff(1), j - soff(2), m - soff(3)) = sum_of(i - soff(1), j - soff(2), m - soff(3)) + t
                  enddo
               enddo
            endif
         enddo
      endselect
   enddo

   if (op == OP_GRAD) then
      do k = first(3), last(3)
         do j = first(2), last(2)
            do i = first(1), last(1)
               d(i - doff(1), j - doff(2), k - doff(3)) = sqrt(sum_of(i - soff(1), j - soff(2), k - soff(3)))
            enddo
         enddo
      enddo
   else
      do k = first(3), last(3)
         do j = first(2), last(2)
            do i = first(1), last(1)
               d(i - doff(1), j - doff(2), k - doff(3)) = sum_of(i - soff(1), j - soff(2), k - soff(3))
            enddo
         enddo
      enddo
   endif
   endsubroutine differences

   pure subroutine differences_curvilinear(op, block, null_axis, f, f_lo, layers, window, d, d_lo, left, one_sided)
   !< Curvilinear physical derivatives via computational-space 2nd-order differences + metric Jacobian inversion `J^{-T}`.
   integer(I4P),     intent(in)    :: op           !< Operator.
   type(mesh_block), intent(in)    :: block        !< Curvilinear block.
   logical,          intent(in)    :: null_axis(3) !< Null axes.
   real(R8P),        intent(in)    :: f(:,:,:)     !< Operand values.
   integer(I4P),     intent(in)    :: f_lo(3)      !< Block index of `f(1,1,1)`.
   integer(I4P),     intent(in)    :: layers(2,3)  !< Valid ghost layers.
   integer(I4P),     intent(in)    :: window(2,3)  !< Target block cells.
   real(R8P),        intent(out)   :: d(:,:,:)     !< Output array.
   integer(I4P),     intent(in)    :: d_lo(3)      !< Block index of `d(1,1,1)`.
   integer(I4P),     intent(out)   :: left(2,3)    !< Remaining ghost layers.
   logical,          intent(inout) :: one_sided    !< One-sided flag.
   integer(I4P)                    :: low(3), high(3), first(3), last(3), a, i, j, k !< Bounds.
   integer(I4P)                    :: doff(3), l1(2,3), sh(3) !< Offsets.
   real(R8P), allocatable          :: gx(:,:,:), gy(:,:,:), gz(:,:,:), gxx(:,:,:), gyy(:,:,:), gzz(:,:,:) !< Gradients.

   doff = d_lo - 1_I4P
   low = max(window(1, :), block%ghosts(1, :) + 1_I4P - layers(1, :))
   high = min(window(2, :), block%ghosts(1, :) + block%cells + layers(2, :))
   left = layers
   do a = 1_I4P, 3_I4P
      if (.not. null_axis(a)) left(:, a) = max(layers(:, a) - 1_I4P, 0_I4P)
   enddo
   first = max(window(1, :), block%ghosts(1, :) + 1_I4P - left(1, :))
   last = min(window(2, :), block%ghosts(1, :) + block%cells + left(2, :))
   d = ieee_value(1.0_R8P, ieee_quiet_nan)
   if (any(first > last)) return

   do a = 1_I4P, 3_I4P
      if (.not. null_axis(a)) then
         if (first(a) - 1_I4P < block%ghosts(1, a) + 1_I4P - layers(1, a) .or. &
             last(a) + 1_I4P > block%ghosts(1, a) + block%cells(a) + layers(2, a)) one_sided = .true.
      endif
   enddo

   sh = last - first + 1_I4P
   allocate(gx(sh(1), sh(2), sh(3)), gy(sh(1), sh(2), sh(3)), gz(sh(1), sh(2), sh(3)))
   call curvilinear_gradient(block, null_axis, f, f_lo, low, high, first, last, gx, gy, gz)

   select case (op)
   case (OP_DDX)
      d(first(1)-doff(1):last(1)-doff(1), first(2)-doff(2):last(2)-doff(2), first(3)-doff(3):last(3)-doff(3)) = gx
   case (OP_DDY)
      d(first(1)-doff(1):last(1)-doff(1), first(2)-doff(2):last(2)-doff(2), first(3)-doff(3):last(3)-doff(3)) = gy
   case (OP_DDZ)
      d(first(1)-doff(1):last(1)-doff(1), first(2)-doff(2):last(2)-doff(2), first(3)-doff(3):last(3)-doff(3)) = gz
   case (OP_GRAD)
      do k = 1_I4P, sh(3)
         do j = 1_I4P, sh(2)
            do i = 1_I4P, sh(1)
               d(first(1) + i - 1_I4P - doff(1), first(2) + j - 1_I4P - doff(2), first(3) + k - 1_I4P - doff(3)) = &
                  sqrt(gx(i, j, k)**2 + gy(i, j, k)**2 + gz(i, j, k)**2)
            enddo
         enddo
      enddo
   case (OP_LAPLACIAN)
      ! Physical divergence of the physical gradient: div(grad(f))
      l1 = left
      do a = 1_I4P, 3_I4P
         if (.not. null_axis(a)) left(:, a) = max(l1(:, a) - 1_I4P, 0_I4P)
      enddo
      allocate(gxx(sh(1), sh(2), sh(3)), gyy(sh(1), sh(2), sh(3)), gzz(sh(1), sh(2), sh(3)))
      call curvilinear_gradient_comp(block, null_axis, gx, first, first, last, first, last, 1_I4P, gxx)
      call curvilinear_gradient_comp(block, null_axis, gy, first, first, last, first, last, 2_I4P, gyy)
      call curvilinear_gradient_comp(block, null_axis, gz, first, first, last, first, last, 3_I4P, gzz)
      do k = 1_I4P, sh(3)
         do j = 1_I4P, sh(2)
            do i = 1_I4P, sh(1)
               d(first(1) + i - 1_I4P - doff(1), first(2) + j - 1_I4P - doff(2), first(3) + k - 1_I4P - doff(3)) = &
                  gxx(i, j, k) + gyy(i, j, k) + gzz(i, j, k)
            enddo
         enddo
      enddo
   endselect
   endsubroutine differences_curvilinear

   pure subroutine curvilinear_gradient(block, null_axis, f, f_lo, low, high, first, last, gx, gy, gz)
   !< Compute physical gradient `(gx, gy, gz)` on `first:last` via index-space differences and metric Jacobian inversion.
   type(mesh_block), intent(in)  :: block              !< Curvilinear block.
   logical,          intent(in)  :: null_axis(3)       !< Null axes.
   real(R8P),        intent(in)  :: f(:,:,:)           !< Field on window starting at `f_lo`.
   integer(I4P),     intent(in)  :: f_lo(3), low(3), high(3), first(3), last(3) !< Bounds.
   real(R8P),        intent(out) :: gx(:,:,:), gy(:,:,:), gz(:,:,:) !< Physical derivatives.
   integer(I4P)                  :: i, j, k, foff(3), s1(3), s2(3), s3(3), l !< Indexing.
   real(R8P)                     :: w1(3), w2(3), w3(3), df(3), jac(3, 3), g(3), det !< Stencils & Jacobian.
   real(R8P)                     :: p1(3), p2(3), p3(3) !< Cell centers.

   foff = f_lo - 1_I4P
   do k = first(3), last(3)
      call idx_stencil(k, low(3), high(3), s3, w3)
      do j = first(2), last(2)
         call idx_stencil(j, low(2), high(2), s2, w2)
         do i = first(1), last(1)
            call idx_stencil(i, low(1), high(1), s1, w1)
            df = 0.0_R8P
            jac = 0.0_R8P
            if (.not. null_axis(1)) then
               df(1) = w1(1) * f(s1(1)-foff(1), j-foff(2), k-foff(3)) + &
                       w1(2) * f(s1(2)-foff(1), j-foff(2), k-foff(3)) + &
                       w1(3) * f(s1(3)-foff(1), j-foff(2), k-foff(3))
               p1 = block%cell_center(s1(1), j, k) ; p2 = block%cell_center(s1(2), j, k) ; p3 = block%cell_center(s1(3), j, k)
               jac(1, :) = w1(1) * p1 + w1(2) * p2 + w1(3) * p3
            else
               jac(1, 1) = 1.0_R8P
            endif
            if (.not. null_axis(2)) then
               df(2) = w2(1) * f(i-foff(1), s2(1)-foff(2), k-foff(3)) + &
                       w2(2) * f(i-foff(1), s2(2)-foff(2), k-foff(3)) + &
                       w2(3) * f(i-foff(1), s2(3)-foff(2), k-foff(3))
               p1 = block%cell_center(i, s2(1), k) ; p2 = block%cell_center(i, s2(2), k) ; p3 = block%cell_center(i, s2(3), k)
               jac(2, :) = w2(1) * p1 + w2(2) * p2 + w2(3) * p3
            else
               jac(2, 2) = 1.0_R8P
            endif
            if (.not. null_axis(3)) then
               df(3) = w3(1) * f(i-foff(1), j-foff(2), s3(1)-foff(3)) + &
                       w3(2) * f(i-foff(1), j-foff(2), s3(2)-foff(3)) + &
                       w3(3) * f(i-foff(1), j-foff(2), s3(3)-foff(3))
               p1 = block%cell_center(i, j, s3(1)) ; p2 = block%cell_center(i, j, s3(2)) ; p3 = block%cell_center(i, j, s3(3))
               jac(3, :) = w3(1) * p1 + w3(2) * p2 + w3(3) * p3
            else
               jac(3, 3) = 1.0_R8P
            endif
            ! Note: jac(m, :) = dx/dxi_m, so jac * grad_x(f) = df/dxi
            call solve_3x3(jac, df, g, det)
            do l = 1_I4P, 3_I4P
               if (null_axis(l)) g(l) = 0.0_R8P
            enddo
            gx(i - first(1) + 1_I4P, j - first(2) + 1_I4P, k - first(3) + 1_I4P) = g(1)
            gy(i - first(1) + 1_I4P, j - first(2) + 1_I4P, k - first(3) + 1_I4P) = g(2)
            gz(i - first(1) + 1_I4P, j - first(2) + 1_I4P, k - first(3) + 1_I4P) = g(3)
         enddo
      enddo
   enddo
   endsubroutine curvilinear_gradient

   pure subroutine curvilinear_gradient_comp(block, null_axis, f, f_lo, low, high, first, last, comp, out_c)
   !< Compute a single physical derivative component `comp` (1=x, 2=y, 3=z) on a curvilinear block.
   type(mesh_block), intent(in)  :: block
   logical,          intent(in)  :: null_axis(3)
   real(R8P),        intent(in)  :: f(:,:,:)
   integer(I4P),     intent(in)  :: f_lo(3), low(3), high(3), first(3), last(3), comp
   real(R8P),        intent(out) :: out_c(:,:,:)
   real(R8P), allocatable        :: gx(:,:,:), gy(:,:,:), gz(:,:,:)

   if (null_axis(comp)) then
      out_c = 0.0_R8P
      return
   endif
   allocate(gx(size(out_c, 1), size(out_c, 2), size(out_c, 3)))
   allocate(gy(size(out_c, 1), size(out_c, 2), size(out_c, 3)))
   allocate(gz(size(out_c, 1), size(out_c, 2), size(out_c, 3)))
   call curvilinear_gradient(block, null_axis, f, f_lo, low, high, first, last, gx, gy, gz)
   select case (comp)
   case (1_I4P)
      out_c = gx
   case (2_I4P)
      out_c = gy
   case default
      out_c = gz
   endselect
   endsubroutine curvilinear_gradient_comp

   pure subroutine idx_stencil(m, low, high, s, w)
   !< Second-order computational-space 1st-derivative stencil (`d/dxi` with unit index spacing).
   integer(I4P), intent(in)  :: m, low, high !< Index and available bounds.
   integer(I4P), intent(out) :: s(3)         !< Stencil indices.
   real(R8P),    intent(out) :: w(3)         !< Stencil weights.

   if (m > low .and. m < high) then
      s = [m - 1_I4P, m, m + 1_I4P]
      w = [-0.5_R8P, 0.0_R8P, 0.5_R8P]
   elseif (high - low >= 2_I4P) then
      if (m <= low) then
         s = [low, low + 1_I4P, low + 2_I4P]
         w = [-1.5_R8P, 2.0_R8P, -0.5_R8P]
      else
         s = [high - 2_I4P, high - 1_I4P, high]
         w = [0.5_R8P, -2.0_R8P, 1.5_R8P]
      endif
   elseif (high > low) then
      s = [low, high, m]
      w = [-1.0_R8P, 1.0_R8P, 0.0_R8P]
   else
      s = m
      w = 0.0_R8P
   endif
   endsubroutine idx_stencil

   pure subroutine solve_3x3(a, b, x, det)
   !< Solve 3x3 linear system `a * x = b`.
   real(R8P), intent(in)  :: a(3, 3), b(3)
   real(R8P), intent(out) :: x(3), det
   real(R8P)              :: c11, c12, c13, c21, c22, c23, c31, c32, c33

   c11 =  (a(2,2)*a(3,3) - a(2,3)*a(3,2))
   c12 = -(a(2,1)*a(3,3) - a(2,3)*a(3,1))
   c13 =  (a(2,1)*a(3,2) - a(2,2)*a(3,1))
   c21 = -(a(1,2)*a(3,3) - a(1,3)*a(3,2))
   c22 =  (a(1,1)*a(3,3) - a(1,3)*a(3,1))
   c23 = -(a(1,1)*a(3,2) - a(1,2)*a(3,1))
   c31 =  (a(1,2)*a(2,3) - a(1,3)*a(2,2))
   c32 = -(a(1,1)*a(2,3) - a(1,3)*a(2,1))
   c33 =  (a(1,1)*a(2,2) - a(1,2)*a(2,1))
   det = a(1,1)*c11 + a(1,2)*c12 + a(1,3)*c13
   if (abs(det) <= 1.0e-30_R8P) then
      x = ieee_value(1.0_R8P, ieee_quiet_nan)
      return
   endif
   x(1) = (c11*b(1) + c21*b(2) + c31*b(3)) / det
   x(2) = (c12*b(1) + c22*b(2) + c32*b(3)) / det
   x(3) = (c13*b(1) + c23*b(2) + c33*b(3)) / det
   endsubroutine solve_3x3

   pure subroutine stencil(block, axis, m, low, high, order, s, w)
   !< The three cells and weights of the derivative of `order` 1 or 2 at cell `m` along `axis`.
   type(mesh_block), intent(in)  :: block  !< Block.
   integer(I4P),     intent(in)  :: axis   !< Axis.
   integer(I4P),     intent(in)  :: m      !< Cell.
   integer(I4P),     intent(in)  :: low    !< First cell with a value.
   integer(I4P),     intent(in)  :: high   !< Last one.
   integer(I4P),     intent(in)  :: order  !< Order of the derivative.
   integer(I4P),     intent(out) :: s(3)   !< Cells.
   real(R8P),        intent(out) :: w(3)   !< Weights.
   logical                       :: sided  !< One-sided.
   real(R8P)                     :: h      !< Spacing.
   real(R8P)                     :: x(3)   !< Centres, from the cell's.
   integer(I4P)                  :: k      !< Counter.

   sided = m - 1_I4P < low .or. m + 1_I4P > high
   h = block%spacing(axis)
   if (.not. sided .and. block%kind /= BLOCK_RECTILINEAR) then
      s = [m - 1_I4P, m, m + 1_I4P]
      if (order == 1_I4P) then
         w = [-1.0_R8P, 0.0_R8P, 1.0_R8P] / (2.0_R8P * h)
      else
         w = [1.0_R8P, -2.0_R8P, 1.0_R8P] / h**2
      endif
      return
   endif
   if (high - low < 2_I4P) then
      s = m
      w = ieee_value(1.0_R8P, ieee_quiet_nan)
      if (high == low .or. order == 2_I4P) return
      s = [low, high, m]
      w = [-1.0_R8P, 1.0_R8P, 0.0_R8P] / (block%center(axis, high) - block%center(axis, low))
      return
   endif
   k = min(max(m - 1_I4P, low), high - 2_I4P)
   s = [k, k + 1_I4P, k + 2_I4P]
   do k = 1_I4P, 3_I4P
      x(k) = block%center(axis, s(k)) - block%center(axis, m)
   enddo
   if (order == 1_I4P) then
      w(1) = -(x(2) + x(3)) / ((x(1) - x(2)) * (x(1) - x(3)))
      w(2) = -(x(1) + x(3)) / ((x(2) - x(1)) * (x(2) - x(3)))
      w(3) = -(x(1) + x(2)) / ((x(3) - x(1)) * (x(3) - x(2)))
   else
      w(1) = 2.0_R8P / ((x(1) - x(2)) * (x(1) - x(3)))
      w(2) = 2.0_R8P / ((x(2) - x(1)) * (x(2) - x(3)))
      w(3) = 2.0_R8P / ((x(3) - x(1)) * (x(3) - x(2)))
   endif
   endsubroutine stencil

   subroutine slice_field(mesh, field, plane, normal, position, points, iostat, iomsg)
   !< The values on a plane of a field in memory, or of an expression of fields.
   type(mesh_object),             intent(in)           :: mesh       !< Mesh.
   character(len=*),              intent(in)           :: field      !< Field or expression.
   type(mesh_plane),              intent(inout)        :: plane      !< Plane, its values.
   integer(I4P),                  intent(in), optional :: normal     !< Axis normal to it.
   real(R8P),                     intent(in), optional :: position   !< Position along it.
   integer(I4P),                  intent(in), optional :: points     !< Most points along an axis.
   integer(I4P),                  intent(out)          :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg      !< What is wrong.
   type(field_expression)                              :: expression !< Compiled field.

   call plane%plan(mesh, normal, position, points, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call expression%compile(field, mesh, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call paint_plane(mesh, expression, plane, iostat, iomsg)
   endsubroutine slice_field

   subroutine line_field(mesh, field, line, from, to, points, iostat, iomsg)
   !< The values along a line of a field in memory, or of an expression of fields.
   type(mesh_object),             intent(in)           :: mesh       !< Mesh.
   character(len=*),              intent(in)           :: field      !< Field or expression.
   type(mesh_line),               intent(inout)        :: line       !< Line, its values.
   real(R8P),                     intent(in)           :: from(3)    !< First point.
   real(R8P),                     intent(in)           :: to(3)      !< Last point.
   integer(I4P),                  intent(in), optional :: points     !< Points.
   integer(I4P),                  intent(out)          :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg      !< What is wrong.
   type(field_expression)                              :: expression !< Compiled field.

   call line%plan(mesh, from, to, points, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call expression%compile(field, mesh, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call sample_line(mesh, expression, line, iostat, iomsg)
   endsubroutine line_field

   subroutine sample_line(mesh, expression, line, iostat, iomsg, host)
   !< Sample a compiled field along a line already planned using compact window-sized buffers.
   type(mesh_object),             intent(in)              :: mesh       !< Mesh.
   type(field_expression),        intent(inout)           :: expression !< Field.
   type(mesh_line),               intent(inout)           :: line       !< Line.
   integer(I4P),                  intent(out)             :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)             :: iomsg      !< Error message.
   class(expression_host),        intent(inout), optional :: host       !< Interpreter.
   real(R8P), allocatable                                 :: v(:,:,:)   !< Windowed values.
   integer(I4P)                                           :: v_lo(3), layers(2,3), b !< Window origin, ghosts, block.

   iostat = 0_I4P
   iomsg = ''
   do b = 1_I4P, size(mesh%blocks, kind=I4P)
      if (.not. line%cut(b)) cycle
      call expression%on_block_window(mesh, b, line%window(mesh%blocks(b), b), v, v_lo, layers, iostat, iomsg, host)
      if (iostat /= 0_I4P) return
      call line%paint(mesh%blocks(b), b, v, layers, v_lo=v_lo)
   enddo
   endsubroutine sample_line

   subroutine paint_plane(mesh, expression, plane, iostat, iomsg, host)
   !< Paint a compiled field onto a plane using compact window-sized buffers, painting coarse blocks before fine ones.
   type(mesh_object),             intent(in)              :: mesh       !< Mesh.
   type(field_expression),        intent(inout)           :: expression !< Field.
   type(mesh_plane),              intent(inout)           :: plane      !< Plane.
   integer(I4P),                  intent(out)             :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)             :: iomsg      !< Error message.
   class(expression_host),        intent(inout), optional :: host       !< Interpreter.
   real(R8P), allocatable                                 :: v(:,:,:)   !< Windowed values.
   integer(I4P)                                           :: v_lo(3), layers(2,3), win(2,3) !< Window origin, ghosts.
   integer(I4P), allocatable                              :: order(:), act(:) !< Coarse-to-fine & active blocks.
   type(block_eval_buf), allocatable                      :: bufs(:)    !< Parallel block buffers.
   integer(I4P)                                           :: nb, nact, idx, b, pass !< Counters.

   iostat = 0_I4P
   iomsg = ''
   nb = size(mesh%blocks, kind=I4P)
   call sort_coarse_to_fine(mesh, order)
   do pass = 1_I4P, 2_I4P
      allocate(act(nb))
      nact = 0_I4P
      do idx = 1_I4P, nb
         b = order(idx)
         if (.not. plane%cut(b)) cycle
         if (plane%below(b) .neqv. pass == 1_I4P) cycle
         nact = nact + 1_I4P
         act(nact) = b
      enddo
      if (nact >= 2_I4P .and. (.not. present(host)) .and. expression%is_parallel_safe()) then
         allocate(bufs(nact))
         !$omp parallel do default(none) shared(nact, act, mesh, expression, plane, bufs) &
         !$omp private(idx, b, win) schedule(dynamic, 1)
         do idx = 1_I4P, nact
            b = act(idx)
            win = plane%window(mesh%blocks(b))
            call expression%on_block_window_numeric(mesh, b, win, bufs(idx)%v, bufs(idx)%v_lo, bufs(idx)%layers, &
                                                    bufs(idx)%iostat, bufs(idx)%one_sided)
         enddo
         !$omp end parallel do
         do idx = 1_I4P, nact
            b = act(idx)
            if (bufs(idx)%one_sided) expression%one_sided = .true.
            if (bufs(idx)%iostat /= 0_I4P) then
               call expression%on_block_window(mesh, b, plane%window(mesh%blocks(b)), v, v_lo, layers, iostat, iomsg)
               deallocate(bufs, act)
               return
            endif
            call plane%paint(mesh%blocks(b), bufs(idx)%v, bufs(idx)%layers, v_lo=bufs(idx)%v_lo)
         enddo
         deallocate(bufs)
      else
         do idx = 1_I4P, nact
            b = act(idx)
            call expression%on_block_window(mesh, b, plane%window(mesh%blocks(b)), v, v_lo, layers, iostat, iomsg, host)
            if (iostat /= 0_I4P) then
               deallocate(act)
               return
            endif
            call plane%paint(mesh%blocks(b), v, layers, v_lo=v_lo)
         enddo
      endif
      deallocate(act)
   enddo
   endsubroutine paint_plane

   subroutine los_field(mesh, field, plane, axis, points, mirror_axis, mirror_odd, iostat, iomsg)
   !< Integrate `field` along line-of-sight `axis` across all AMR blocks (rank-invariant), optionally mirroring.
   type(mesh_object),             intent(in)           :: mesh        !< Mesh.
   character(len=*),              intent(in)           :: field       !< Field or expression.
   type(mesh_plane),              intent(inout)        :: plane       !< Output LOS plane.
   integer(I4P),                  intent(in), optional :: axis        !< Integration axis (1..3); optional for 2D.
   integer(I4P),                  intent(in), optional :: points      !< Optional cap on pixels per axis.
   integer(I4P),                  intent(in), optional :: mirror_axis !< Optional axis (1..3) to mirror about low face.
   logical,                       intent(in), optional :: mirror_odd  !< Odd mirror symmetry (.false. = even).
   integer(I4P),                  intent(out)          :: iostat      !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg       !< Error message.
   type(field_expression)                              :: expression  !< Compiled field.

   call plane%plan_los(mesh, axis, points, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call expression%compile(field, mesh, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call accumulate_plane_los(mesh, expression, plane, iostat, iomsg)
   if (iostat /= 0_I4P) return
   if (present(mirror_axis)) then
      if (mirror_axis > 0_I4P) call plane%mirror(mirror_axis, mirror_odd, iostat, iomsg)
   endif
   endsubroutine los_field

   subroutine accumulate_plane_los(mesh, expression, plane, iostat, iomsg, host)
   !< Accumulate a compiled field onto a planned LOS plane in deterministic geometric block order (rank-invariant).
   type(mesh_object),             intent(in)              :: mesh       !< Mesh.
   type(field_expression),        intent(inout)           :: expression !< Compiled field.
   type(mesh_plane),              intent(inout)           :: plane      !< Planned LOS plane.
   integer(I4P),                  intent(out)             :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)             :: iomsg      !< Error message.
   class(expression_host),        intent(inout), optional :: host       !< Interpreter.
   real(R8P), allocatable                                 :: v(:,:,:)   !< Windowed block values.
   integer(I4P)                                           :: v_lo(3), layers(2,3), win(2,3) !< Bounds, ghosts.
   integer(I4P), allocatable                              :: order(:), act(:) !< Deterministic block order.
   type(block_eval_buf), allocatable                      :: bufs(:)    !< Parallel per-block slabs.
   integer(I4P)                                           :: nb, nact, idx, b !< Counters.

   iostat = 0_I4P
   iomsg = ''
   nb = size(mesh%blocks, kind=I4P)
   call sort_by_origin(mesh, order)
   allocate(act(nb))
   nact = 0_I4P
   do idx = 1_I4P, nb
      b = order(idx)
      if (.not. plane%cut(b)) cycle
      nact = nact + 1_I4P
      act(nact) = b
   enddo
   if (nact >= 2_I4P .and. (.not. present(host)) .and. expression%is_parallel_safe()) then
      allocate(bufs(nact))
      !$omp parallel do default(none) shared(nact, act, mesh, expression, plane, bufs) &
      !$omp private(idx, b, win, v) schedule(dynamic, 1)
      do idx = 1_I4P, nact
         b = act(idx)
         win = plane%window_los(mesh%blocks(b))
         call expression%on_block_window_numeric(mesh, b, win, v, bufs(idx)%v_lo, bufs(idx)%layers, &
                                                 bufs(idx)%iostat, bufs(idx)%one_sided)
         if (bufs(idx)%iostat == 0_I4P) then
            call plane%compute_los_slab(mesh%blocks(b), v, bufs(idx)%layers, bufs(idx)%v_lo, bufs(idx)%slab)
         endif
         if (allocated(v)) deallocate(v)
      enddo
      !$omp end parallel do
      do idx = 1_I4P, nact
         b = act(idx)
         if (bufs(idx)%one_sided) expression%one_sided = .true.
         if (bufs(idx)%iostat /= 0_I4P) then
            call expression%on_block_window(mesh, b, plane%window_los(mesh%blocks(b)), v, v_lo, layers, iostat, iomsg)
            return
         endif
         call plane%add_los_slab(mesh%blocks(b), bufs(idx)%layers, bufs(idx)%slab)
      enddo
   else
      do idx = 1_I4P, nact
         b = act(idx)
         call expression%on_block_window(mesh, b, plane%window_los(mesh%blocks(b)), v, v_lo, layers, iostat, iomsg, host)
         if (iostat /= 0_I4P) return
         call plane%accumulate_los(mesh%blocks(b), v, layers, v_lo=v_lo)
      enddo
   endif
   endsubroutine accumulate_plane_los

   pure subroutine sort_by_origin(mesh, order)
   !< Deterministic lexicographic sort of blocks by `(lo(3), lo(2), lo(1))` for bitwise rank-invariant LOS summation.
   type(mesh_object),         intent(in)  :: mesh     !< Mesh.
   integer(I4P), allocatable, intent(out) :: order(:) !< Sorted block indices.
   integer(I4P)                           :: nb, i, j, key !< Counters.

   nb = size(mesh%blocks, kind=I4P)
   allocate(order(nb))
   do i = 1_I4P, nb
      order(i) = i
   enddo
   do i = 2_I4P, nb
      key = order(i)
      j = i - 1_I4P
      do while (j >= 1_I4P)
         if (origin_le(mesh%blocks(order(j))%lo, mesh%blocks(key)%lo)) exit
         order(j + 1_I4P) = order(j)
         j = j - 1_I4P
      enddo
      order(j + 1_I4P) = key
   enddo
   endsubroutine sort_by_origin

   pure function origin_le(a, b) result(le)
   !< Lexicographic `(z, y, x)` comparison with 1e-12 tie tolerance.
   real(R8P), intent(in) :: a(3), b(3) !< Block corners.
   logical               :: le         !< `a <= b`.
   real(R8P), parameter  :: TOL = 1.0e-12_R8P

   if (abs(a(3) - b(3)) > TOL) then
      le = a(3) < b(3)
   elseif (abs(a(2) - b(2)) > TOL) then
      le = a(2) < b(2)
   else
      le = a(1) <= b(1) + TOL
   endif
   endfunction origin_le

   pure subroutine sort_coarse_to_fine(mesh, order)
   !< Order blocks by decreasing minimum spacing (coarse first, fine last) so OverlappingAMR fine patches always win.
   type(mesh_object),         intent(in)  :: mesh     !< Mesh.
   integer(I4P), allocatable, intent(out) :: order(:) !< Block indices.
   integer(I4P)                           :: nb, i, j, key !< Counters.
   real(R8P)                              :: skey     !< Key spacing.

   nb = size(mesh%blocks, kind=I4P)
   allocate(order(nb))
   do i = 1_I4P, nb
      order(i) = i
   enddo
   ! Insertion sort (stable; O(nb) when already ordered by level)
   do i = 2_I4P, nb
      key = order(i)
      skey = minval(mesh%blocks(key)%spacing)
      j = i - 1_I4P
      do while (j >= 1_I4P)
         if (minval(mesh%blocks(order(j))%spacing) >= skey) exit
         order(j + 1_I4P) = order(j)
         j = j - 1_I4P
      enddo
      order(j + 1_I4P) = key
   enddo
   endsubroutine sort_coarse_to_fine

   pure subroutine last_operator(text, op, first, open, close)
   !< The last operator of `text` outside strings, `name(`.
   character(len=*), intent(in)  :: text  !< Text.
   integer(I4P),     intent(out) :: op    !< Operator.
   integer(I4P),     intent(out) :: first !< First character.
   integer(I4P),     intent(out) :: open  !< Opening parenthesis.
   integer(I4P),     intent(out) :: close !< Closing one.
   character(len=1)              :: quote !< Quote.
   integer(I4P)                  :: i, k, q, level !< Counters.

   op = 0_I4P ; first = 0_I4P ; open = 0_I4P ; close = 0_I4P
   quote = ' ' ; i = 1_I4P
   do while (i <= len(text))
      if (quote /= ' ') then
         if (text(i:i) == quote) quote = ' '
         i = i + 1_I4P
         cycle
      endif
      if (text(i:i) == '"' .or. text(i:i) == "'") quote = text(i:i)
      if (index(NAME_CHARS, text(i:i)) == 0) then
         i = i + 1_I4P
         cycle
      endif
      q = i
      do while (q < len(text))
         if (index(NAME_CHARS, text(q + 1:q + 1)) == 0) exit
         q = q + 1_I4P
      enddo
      do k = 1_I4P, size(OPERATORS, kind=I4P)
         if (text(i:q) /= trim(OPERATORS(k))) cycle
         level = q + verify(text(q + 1:)//'|', ' ')
         if (level > len(text)) cycle
         if (text(level:level) /= '(') cycle
         op = k ; first = i ; open = level
      enddo
      i = q + 1_I4P
   enddo
   if (op == 0_I4P) return
   level = 0_I4P
   do i = open, len(text, kind=I4P)
      if (quote /= ' ') then
         if (text(i:i) == quote) quote = ' '
         cycle
      endif
      select case (text(i:i))
      case ('"', "'")
         quote = text(i:i)
      case ('(')
         level = level + 1_I4P
      case (')')
         level = level - 1_I4P
         if (level == 0_I4P) then
            close = i
            return
         endif
      endselect
   enddo
   endsubroutine last_operator

   pure function is_name(text) result(yes)
   !< Whether `text` is a valid expression identifier.
   character(len=*), intent(in) :: text !< Text.
   logical                      :: yes  !< Valid identifier.

   yes = .false.
   if (len(text) == 0) return
   yes = index(LETTERS, text(1:1)) > 0 .and. verify(text, NAME_CHARS) == 0
   endfunction is_name

   pure subroutine fail(message, iostat, iomsg)
   !< Set an error.
   character(len=*),              intent(in)  :: message !< Message.
   integer(I4P),                  intent(out) :: iostat  !< 1.
   character(len=:), allocatable, intent(out) :: iomsg   !< Message.

   iostat = 1_I4P
   iomsg = message
   endsubroutine fail

   !--- Single-pass velocity-gradient & vortex operators (Phase 4, step 4.1) -------------------------------------------

   pure subroutine velocity_gradient_op(op, block, null_axis, u, v, has_w, w, has_e, eps_arr, f_lo, layers, window, &
                                        d, d_lo, left, one_sided)
   !< Compute velocity-gradient invariants in a single pass over `window` (uniform, rectilinear, or curvilinear).
   integer(I4P),     intent(in)    :: op            !< Operator OP_DIV .. OP_STRAIN_RATE.
   type(mesh_block), intent(in)    :: block         !< Block.
   logical,          intent(in)    :: null_axis(3)  !< Null axes.
   real(R8P),        intent(in)    :: u(:,:,:), v(:,:,:), w(:,:,:), eps_arr(:,:,:) !< Velocity & optional eps arrays.
   logical,          intent(in)    :: has_w, has_e  !< Whether `w` and `eps_arr` are active.
   integer(I4P),     intent(in)    :: f_lo(3)       !< Block index of `u(1,1,1)`.
   integer(I4P),     intent(in)    :: layers(2,3)   !< Valid ghost layers of operands.
   integer(I4P),     intent(in)    :: window(2,3)   !< Active block cell range.
   real(R8P),        intent(out)   :: d(:,:,:)      !< Output compact array.
   integer(I4P),     intent(in)    :: d_lo(3)       !< Block index of `d(1,1,1)`.
   integer(I4P),     intent(out)   :: left(2,3)     !< Remaining valid ghost layers.
   logical,          intent(inout) :: one_sided     !< Set if any difference was one-sided.
   integer(I4P)                    :: low(3), high(3), first(3), last(3), foff(3), doff(3), a, i, j, k !< Bounds.
   integer(I4P), allocatable       :: sx(:,:), sy(:,:), sz(:,:) !< Precomputed 1D stencils (3, first:last).
   real(R8P),    allocatable       :: wx(:,:), wy(:,:), wz(:,:) !< Precomputed 1D weights.
   integer(I4P)                    :: s1(3), s2(3), s3(3), ii, jj, kk, il, jl, kl !< Local stencils & indices.
   real(R8P)                       :: w1(3), w2(3), w3(3), jac(3, 3), p1(3), p2(3), p3(3), pc(3), det !< Curvilinear.
   real(R8P)                       :: du(3), dv(3), dw(3), gu(3), gv(3), gw(3) !< Gradient vectors.
   real(R8P)                       :: ux, uy, uz, vx, vy, vz, wxv, wyv, wzv, u0, v0, w0, r_cyl, eps_v !< Local values.

   foff = f_lo - 1_I4P
   doff = d_lo - 1_I4P
   left = layers
   do a = 1_I4P, 3_I4P
      if (.not. null_axis(a)) left(:, a) = max(layers(:, a) - 1_I4P, 0_I4P)
   enddo
   low = max(window(1, :), block%ghosts(1, :) + 1_I4P - layers(1, :))
   high = min(window(2, :), block%ghosts(1, :) + block%cells + layers(2, :))
   first = max(window(1, :), block%ghosts(1, :) + 1_I4P - left(1, :))
   last = min(window(2, :), block%ghosts(1, :) + block%cells + left(2, :))

   if (any(first > d_lo) .or. any(last < d_lo + shape(d, kind=I4P) - 1_I4P)) d = ieee_value(1.0_R8P, ieee_quiet_nan)
   if (any(first > last)) return
   do a = 1_I4P, 3_I4P
      if (null_axis(a)) cycle
      if (first(a) - 1_I4P < block%ghosts(1, a) + 1_I4P - layers(1, a) .or. &
          last(a) + 1_I4P > block%ghosts(1, a) + block%cells(a) + layers(2, a)) one_sided = .true.
   enddo

   if (block%kind == BLOCK_CURVILINEAR .and. allocated(block%xyz)) then
      do k = first(3), last(3)
         call idx_stencil(k, low(3), high(3), s3, w3)
         kl = k - foff(3)
         do j = first(2), last(2)
            call idx_stencil(j, low(2), high(2), s2, w2)
            jl = j - foff(2)
            do i = first(1), last(1)
               call idx_stencil(i, low(1), high(1), s1, w1)
               il = i - foff(1)
               du = 0.0_R8P ; dv = 0.0_R8P ; dw = 0.0_R8P ; jac = 0.0_R8P
               if (.not. null_axis(1)) then
                  du(1) = w1(1)*u(s1(1)-foff(1), jl, kl) + w1(2)*u(s1(2)-foff(1), jl, kl) + w1(3)*u(s1(3)-foff(1), jl, kl)
                  dv(1) = w1(1)*v(s1(1)-foff(1), jl, kl) + w1(2)*v(s1(2)-foff(1), jl, kl) + w1(3)*v(s1(3)-foff(1), jl, kl)
                  if (has_w) dw(1) = w1(1)*w(s1(1)-foff(1), jl, kl) + w1(2)*w(s1(2)-foff(1), jl, kl) + &
                                     w1(3)*w(s1(3)-foff(1), jl, kl)
                  p1 = block%cell_center(s1(1), j, k) ; p2 = block%cell_center(s1(2), j, k) ; p3 = block%cell_center(s1(3), j, k)
                  jac(1, :) = w1(1)*p1 + w1(2)*p2 + w1(3)*p3
               else
                  jac(1, 1) = 1.0_R8P
               endif
               if (.not. null_axis(2)) then
                  du(2) = w2(1)*u(il, s2(1)-foff(2), kl) + w2(2)*u(il, s2(2)-foff(2), kl) + w2(3)*u(il, s2(3)-foff(2), kl)
                  dv(2) = w2(1)*v(il, s2(1)-foff(2), kl) + w2(2)*v(il, s2(2)-foff(2), kl) + w2(3)*v(il, s2(3)-foff(2), kl)
                  if (has_w) dw(2) = w2(1)*w(il, s2(1)-foff(2), kl) + w2(2)*w(il, s2(2)-foff(2), kl) + &
                                     w2(3)*w(il, s2(3)-foff(2), kl)
                  p1 = block%cell_center(i, s2(1), k) ; p2 = block%cell_center(i, s2(2), k) ; p3 = block%cell_center(i, s2(3), k)
                  jac(2, :) = w2(1)*p1 + w2(2)*p2 + w2(3)*p3
               else
                  jac(2, 2) = 1.0_R8P
               endif
               if (.not. null_axis(3)) then
                  du(3) = w3(1)*u(il, jl, s3(1)-foff(3)) + w3(2)*u(il, jl, s3(2)-foff(3)) + w3(3)*u(il, jl, s3(3)-foff(3))
                  dv(3) = w3(1)*v(il, jl, s3(1)-foff(3)) + w3(2)*v(il, jl, s3(2)-foff(3)) + w3(3)*v(il, jl, s3(3)-foff(3))
                  if (has_w) dw(3) = w3(1)*w(il, jl, s3(1)-foff(3)) + w3(2)*w(il, jl, s3(2)-foff(3)) + &
                                     w3(3)*w(il, jl, s3(3)-foff(3))
                  p1 = block%cell_center(i, j, s3(1)) ; p2 = block%cell_center(i, j, s3(2)) ; p3 = block%cell_center(i, j, s3(3))
                  jac(3, :) = w3(1)*p1 + w3(2)*p2 + w3(3)*p3
               else
                  jac(3, 3) = 1.0_R8P
               endif
               call solve_3x3(jac, du, gu, det)
               call solve_3x3(jac, dv, gv, det)
               if (has_w) then
                  call solve_3x3(jac, dw, gw, det)
               else
                  gw = 0.0_R8P
               endif
               do a = 1_I4P, 3_I4P
                  if (null_axis(a)) then
                     gu(a) = 0.0_R8P ; gv(a) = 0.0_R8P ; gw(a) = 0.0_R8P
                  endif
               enddo
               u0 = u(il, jl, kl) ; v0 = v(il, jl, kl)
               if (has_w) then
                  w0 = w(il, jl, kl)
               else
                  w0 = 0.0_R8P
               endif
               if (has_e) then
                  eps_v = eps_arr(il, jl, kl)
               else
                  eps_v = OMEGA_EPS_DEF
               endif
               pc = block%cell_center(i, j, k)
               r_cyl = merge(pc(2), hypot(pc(2), pc(3)), null_axis(3))
               d(i - doff(1), j - doff(2), k - doff(3)) = &
                  eval_vortex_op(op, gu(1), gu(2), gu(3), gv(1), gv(2), gv(3), gw(1), gw(2), gw(3), &
                                 u0, v0, w0, r_cyl, eps_v)
            enddo
         enddo
      enddo
      return
   endif

   ! Uniform / rectilinear single-pass stride-1 kernel
   allocate(sx(3, first(1):last(1)), wx(3, first(1):last(1)))
   allocate(sy(3, first(2):last(2)), wy(3, first(2):last(2)))
   allocate(sz(3, first(3):last(3)), wz(3, first(3):last(3)))
   if (.not. null_axis(1)) then
      do i = first(1), last(1)
         call stencil(block, 1_I4P, i, low(1), high(1), 1_I4P, sx(:, i), wx(:, i))
         sx(:, i) = sx(:, i) - foff(1)
      enddo
   else
      sx = 1_I4P ; wx = 0.0_R8P
   endif
   if (.not. null_axis(2)) then
      do j = first(2), last(2)
         call stencil(block, 2_I4P, j, low(2), high(2), 1_I4P, sy(:, j), wy(:, j))
         sy(:, j) = sy(:, j) - foff(2)
      enddo
   else
      sy = 1_I4P ; wy = 0.0_R8P
   endif
   if (.not. null_axis(3)) then
      do k = first(3), last(3)
         call stencil(block, 3_I4P, k, low(3), high(3), 1_I4P, sz(:, k), wz(:, k))
         sz(:, k) = sz(:, k) - foff(3)
      enddo
   else
      sz = 1_I4P ; wz = 0.0_R8P
   endif

   do k = first(3), last(3)
      kl = k - foff(3) ; kk = k - doff(3)
      do j = first(2), last(2)
         jl = j - foff(2) ; jj = j - doff(2)
         r_cyl = merge(block%center(2_I4P, j), hypot(block%center(2_I4P, j), block%center(3_I4P, k)), null_axis(3))
         do i = first(1), last(1)
            il = i - foff(1) ; ii = i - doff(1)
            ux = wx(1,i)*u(sx(1,i), jl, kl) + wx(2,i)*u(sx(2,i), jl, kl) + wx(3,i)*u(sx(3,i), jl, kl)
            uy = wy(1,j)*u(il, sy(1,j), kl) + wy(2,j)*u(il, sy(2,j), kl) + wy(3,j)*u(il, sy(3,j), kl)
            uz = wz(1,k)*u(il, jl, sz(1,k)) + wz(2,k)*u(il, jl, sz(2,k)) + wz(3,k)*u(il, jl, sz(3,k))
            vx = wx(1,i)*v(sx(1,i), jl, kl) + wx(2,i)*v(sx(2,i), jl, kl) + wx(3,i)*v(sx(3,i), jl, kl)
            vy = wy(1,j)*v(il, sy(1,j), kl) + wy(2,j)*v(il, sy(2,j), kl) + wy(3,j)*v(il, sy(3,j), kl)
            vz = wz(1,k)*v(il, jl, sz(1,k)) + wz(2,k)*v(il, jl, sz(2,k)) + wz(3,k)*v(il, jl, sz(3,k))
            if (has_w) then
               wxv = wx(1,i)*w(sx(1,i), jl, kl) + wx(2,i)*w(sx(2,i), jl, kl) + wx(3,i)*w(sx(3,i), jl, kl)
               wyv = wy(1,j)*w(il, sy(1,j), kl) + wy(2,j)*w(il, sy(2,j), kl) + wy(3,j)*w(il, sy(3,j), kl)
               wzv = wz(1,k)*w(il, jl, sz(1,k)) + wz(2,k)*w(il, jl, sz(2,k)) + wz(3,k)*w(il, jl, sz(3,k))
               w0 = w(il, jl, kl)
            else
               wxv = 0.0_R8P ; wyv = 0.0_R8P ; wzv = 0.0_R8P ; w0 = 0.0_R8P
            endif
            u0 = u(il, jl, kl) ; v0 = v(il, jl, kl)
            if (has_e) then
               eps_v = eps_arr(il, jl, kl)
            else
               eps_v = OMEGA_EPS_DEF
            endif
            d(ii, jj, kk) = eval_vortex_op(op, ux, uy, uz, vx, vy, vz, wxv, wyv, wzv, u0, v0, w0, r_cyl, eps_v)
         enddo
      enddo
   enddo
   endsubroutine velocity_gradient_op

   pure function eval_vortex_op(op, ux, uy, uz, vx, vy, vz, wx, wy, wz, u0, v0, w0, r_cyl, eps) result(res)
   !< Evaluate velocity-gradient invariant `op` from the 9 components of grad(u) at one cell.
   integer(I4P), intent(in) :: op !< Operator code OP_DIV .. OP_STRAIN_RATE.
   real(R8P),    intent(in) :: ux, uy, uz, vx, vy, vz, wx, wy, wz !< Velocity gradient components.
   real(R8P),    intent(in) :: u0, v0, w0, r_cyl, eps !< Velocity, cylindrical radius, Omega eps.
   real(R8P)                :: res !< Scalar invariant.
   real(R8P)                :: ox, oy, oz !< Vorticity components.
   real(R8P)                :: s11, s22, s33, s12, s13, s23, o12, o13, o23, s2, o2 !< S and Omega tensors.
   real(R8P)                :: m11, m22, m33, m12, m13, m23 !< Symmetric M = S^2 + Omega^2.
   real(R8P)                :: q, b11, b22, b33, p2, p, inv_p, c11, c22, c33, c12, c13, c23, rv, phi, l1, l3 !< Eigen.
   real(R8P), parameter     :: TWO_PI_3 = 2.0_R8P * acos(-1.0_R8P) / 3.0_R8P

   select case (op)
   case (OP_DIV)
      res = ux + vy + wz
   case (OP_DIV_AXI)
      if (abs(r_cyl) <= 1.0e-14_R8P) then
         res = ux + 2.0_R8P * vy
      else
         res = ux + vy + v0 / r_cyl
      endif
   case (OP_CURL_X)
      res = wy - vz
   case (OP_CURL_Y)
      res = uz - wx
   case (OP_CURL_Z)
      res = vx - uy
   case (OP_VORTICITY)
      ox = wy - vz ; oy = uz - wx ; oz = vx - uy
      res = sqrt(ox*ox + oy*oy + oz*oz)
   case (OP_ENSTROPHY)
      ox = wy - vz ; oy = uz - wx ; oz = vx - uy
      res = 0.5_R8P * (ox*ox + oy*oy + oz*oz)
   case (OP_HELICITY)
      ox = wy - vz ; oy = uz - wx ; oz = vx - uy
      res = u0*ox + v0*oy + w0*oz
   case (OP_STRAIN_RATE, OP_Q_CRITERION, OP_OMEGA_CRIT, OP_LAMBDA2)
      s11 = ux ; s22 = vy ; s33 = wz
      s12 = 0.5_R8P * (uy + vx) ; s13 = 0.5_R8P * (uz + wx) ; s23 = 0.5_R8P * (vz + wy)
      o12 = 0.5_R8P * (uy - vx) ; o13 = 0.5_R8P * (uz - wx) ; o23 = 0.5_R8P * (vz - wy)
      if (op == OP_LAMBDA2) then
         m11 = s11*s11 + s12*s12 + s13*s13 - o12*o12 - o13*o13
         m22 = s12*s12 + s22*s22 + s23*s23 - o12*o12 - o23*o23
         m33 = s13*s13 + s23*s23 + s33*s33 - o13*o13 - o23*o23
         m12 = s12*(s11 + s22) + s13*s23 - o13*o23
         m13 = s13*(s11 + s33) + s12*s23 + o12*o23
         m23 = s23*(s22 + s33) + s12*s13 - o12*o13
         q = (m11 + m22 + m33) / 3.0_R8P
         b11 = m11 - q ; b22 = m22 - q ; b33 = m33 - q
         p2 = (b11*b11 + b22*b22 + b33*b33 + 2.0_R8P*(m12*m12 + m13*m13 + m23*m23)) / 6.0_R8P
         if (p2 <= 1.0e-60_R8P) then
            res = q
         else
            p = sqrt(p2)
            inv_p = 1.0_R8P / p
            c11 = b11 * inv_p ; c22 = b22 * inv_p ; c33 = b33 * inv_p
            c12 = m12 * inv_p ; c13 = m13 * inv_p ; c23 = m23 * inv_p
            rv = 0.5_R8P * (c11*(c22*c33 - c23*c23) - c12*(c12*c33 - c23*c13) + c13*(c12*c23 - c22*c13))
            rv = max(-1.0_R8P, min(1.0_R8P, rv))
            phi = acos(rv) / 3.0_R8P
            l1 = q + 2.0_R8P * p * cos(phi)
            l3 = q + 2.0_R8P * p * cos(phi + TWO_PI_3)
            res = 3.0_R8P * q - l1 - l3
         endif
      else
         s2 = s11*s11 + s22*s22 + s33*s33 + 2.0_R8P*(s12*s12 + s13*s13 + s23*s23)
         o2 = 2.0_R8P * (o12*o12 + o13*o13 + o23*o23)
         if (op == OP_STRAIN_RATE) then
            res = sqrt(2.0_R8P * s2)
         elseif (op == OP_Q_CRITERION) then
            res = 0.5_R8P * (o2 - s2)
         else
            res = o2 / (s2 + o2 + max(eps, 0.0_R8P))
         endif
      endif
   case default
      res = 0.0_R8P
   endselect
   endfunction eval_vortex_op

   pure subroutine split_args(text, nargs, arg_lo, arg_hi, iostat, iomsg)
   !< Split comma-separated operator arguments (respecting parentheses and quotes) into 1-based spans inside `text`.
   character(len=*),              intent(in)  :: text      !< Argument list text.
   integer(I4P),                  intent(out) :: nargs     !< Number of arguments.
   integer(I4P),                  intent(out) :: arg_lo(4) !< Start offset per argument.
   integer(I4P),                  intent(out) :: arg_hi(4) !< End offset per argument.
   integer(I4P),                  intent(out) :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg     !< Error message.
   character(len=1)                           :: quote     !< Active quote.
   integer(I4P)                               :: i, s, lvl !< Counters.

   iostat = 0_I4P ; iomsg = '' ; nargs = 0_I4P ; arg_lo = 0_I4P ; arg_hi = 0_I4P
   if (len_trim(text) == 0) then
      call fail('empty argument list', iostat, iomsg)
      return
   endif
   quote = ' ' ; lvl = 0_I4P ; s = 1_I4P
   do i = 1_I4P, len(text, kind=I4P)
      if (quote /= ' ') then
         if (text(i:i) == quote) quote = ' '
         cycle
      endif
      select case (text(i:i))
      case ('"', "'")
         quote = text(i:i)
      case ('(')
         lvl = lvl + 1_I4P
      case (')')
         lvl = lvl - 1_I4P
      case (',')
         if (lvl == 0_I4P) then
            if (nargs >= 4_I4P) then
               call fail('at most 4 arguments supported', iostat, iomsg)
               return
            endif
            nargs = nargs + 1_I4P
            arg_lo(nargs) = s
            arg_hi(nargs) = i - 1_I4P
            if (len_trim(text(s:i - 1)) == 0) then
               call fail('empty argument', iostat, iomsg)
               return
            endif
            s = i + 1_I4P
         endif
      endselect
   enddo
   if (nargs >= 4_I4P) then
      call fail('at most 4 arguments supported', iostat, iomsg)
      return
   endif
   nargs = nargs + 1_I4P
   arg_lo(nargs) = s
   arg_hi(nargs) = len(text, kind=I4P)
   if (len_trim(text(s:arg_hi(nargs))) == 0) call fail('empty argument', iostat, iomsg)
   endsubroutine split_args

   pure subroutine check_arity(op, nargs, iostat, iomsg)
   !< Verify that operator `op` received a valid number of arguments.
   integer(I4P),                  intent(in)  :: op, nargs !< Operator and argument count.
   integer(I4P),                  intent(out) :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg     !< Error message.
   integer(I4P)                               :: lo_a, hi_a !< Allowed range.

   iostat = 0_I4P ; iomsg = ''
   select case (op)
   case (OP_DDX:OP_GRAD)
      lo_a = 1_I4P ; hi_a = 1_I4P
   case (OP_DIV_AXI)
      lo_a = 2_I4P ; hi_a = 2_I4P
   case (OP_CURL_X, OP_CURL_Y, OP_HELICITY)
      lo_a = 3_I4P ; hi_a = 3_I4P
   case (OP_OMEGA_CRIT)
      lo_a = 2_I4P ; hi_a = 4_I4P
   case default
      lo_a = 2_I4P ; hi_a = 3_I4P
   endselect
   if (nargs < lo_a .or. nargs > hi_a) then
      if (lo_a == hi_a) then
         call fail(trim(OPERATORS(op))//' expects '//int_str(int(lo_a, I8P))//' argument(s), got '// &
                   int_str(int(nargs, I8P)), iostat, iomsg)
      else
         call fail(trim(OPERATORS(op))//' expects '//int_str(int(lo_a, I8P))//' to '//int_str(int(hi_a, I8P))// &
                   ' arguments, got '//int_str(int(nargs, I8P)), iostat, iomsg)
      endif
   endif
   endsubroutine check_arity

   subroutine expand_macros(text, mesh, known, use_symbols, out_text, iostat, iomsg)
   !< Expand reusable field macros from `mesh%macro_names` (and script string variables in `known`) up to depth 16.
   character(len=*),              intent(in)  :: text        !< Raw expression.
   type(mesh_object),             intent(in)  :: mesh        !< Mesh with macros.
   type(symbols_object),          intent(in)  :: known       !< Script symbols.
   logical,                       intent(in)  :: use_symbols !< Whether script symbols were supplied.
   character(len=:), allocatable, intent(out) :: out_text    !< Expanded expression.
   integer(I4P),                  intent(out) :: iostat      !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg       !< Error message.
   character(len=:), allocatable              :: cur, nxt, tok, rep !< Buffers.
   character(len=1)                           :: quote       !< Active quote.
   logical                                    :: changed, found, is_call !< Flags.
   integer(I4P)                               :: pass, i, q, nx, m, nmac !< Counters.

   iostat = 0_I4P ; iomsg = ''
   cur = trim(text)
   nmac = 0_I4P
   if (allocated(mesh%macro_names)) nmac = size(mesh%macro_names, kind=I4P)
   if (nmac == 0_I4P .and. .not. use_symbols) then
      out_text = cur
      return
   endif
   do pass = 1_I4P, 16_I4P
      changed = .false.
      nxt = ''
      quote = ' '
      i = 1_I4P
      do while (i <= len(cur))
         if (quote /= ' ') then
            if (cur(i:i) == quote) quote = ' '
            nxt = nxt//cur(i:i)
            i = i + 1_I4P
            cycle
         endif
         if (cur(i:i) == '"' .or. cur(i:i) == "'") then
            quote = cur(i:i)
            nxt = nxt//cur(i:i)
            i = i + 1_I4P
            cycle
         endif
         if (index(LETTERS, cur(i:i)) == 0) then
            nxt = nxt//cur(i:i)
            i = i + 1_I4P
            cycle
         endif
         q = i
         do while (q < len(cur))
            if (index(NAME_CHARS, cur(q + 1:q + 1)) == 0) exit
            q = q + 1_I4P
         enddo
         tok = cur(i:q)
         nx = q + verify(cur(q + 1:)//'|', ' ')
         is_call = .false.
         if (nx <= len(cur)) is_call = cur(nx:nx) == '('
         found = .false.
         if (.not. is_call) then
            do m = 1_I4P, nmac
               if (trim(mesh%macro_names(m)) == tok) then
                  rep = trim(mesh%macro_exprs(m))
                  found = len_trim(rep) > 0
                  exit
               endif
            enddo
            if (.not. found .and. use_symbols) then
               if (mesh%field_index(tok) == 0_I4P .and. .not. is_operator_name(tok)) then
                  call known%string_of(tok, rep, found)
                  if (found) found = len_trim(rep) > 0
               endif
            endif
         endif
         if (found) then
            nxt = nxt//'('//trim(rep)//')'
            changed = .true.
         else
            nxt = nxt//tok
         endif
         i = q + 1_I4P
      enddo
      cur = nxt
      if (.not. changed) then
         out_text = cur
         return
      endif
   enddo
   call fail('cyclic field macro expansion in '//trim(text), iostat, iomsg)
   out_text = cur
   endsubroutine expand_macros

   pure function is_operator_name(tok) result(yes)
   !< Whether `tok` is one of the built-in mesh operators.
   character(len=*), intent(in) :: tok !< Identifier.
   logical                      :: yes !< Match.
   integer(I4P)                 :: k   !< Counter.

   yes = .false.
   do k = 1_I4P, size(OPERATORS, kind=I4P)
      if (tok == trim(OPERATORS(k))) then
         yes = .true.
         return
      endif
   enddo
   endfunction is_operator_name

   subroutine slice_oblique_field(mesh, text, origin, normal, plane, iostat, iomsg, nu, nv, u_hint, width, height, &
                                  symbols, degrees, host)
   !< Evaluate `text` on an arbitrary oblique 3D plane defined by `origin` and `normal`.
   type(mesh_object),             intent(in)              :: mesh      !< Mesh.
   character(len=*),              intent(in)              :: text      !< Field name or expression.
   real(R8P),                     intent(in)              :: origin(3) !< Plane center.
   real(R8P),                     intent(in)              :: normal(3) !< Plane normal.
   type(mesh_oblique_plane),      intent(out)             :: plane     !< Output oblique slice.
   integer(I4P),                  intent(out)             :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)             :: iomsg     !< Error message.
   integer(I4P),                  intent(in),    optional :: nu, nv    !< Grid resolution.
   real(R8P),                     intent(in),    optional :: u_hint(3) !< Optional u-axis hint.
   real(R8P),                     intent(in),    optional :: width     !< Extent along u_axis.
   real(R8P),                     intent(in),    optional :: height    !< Extent along v_axis.
   type(symbols_object),          intent(in),    optional :: symbols   !< User symbols.
   logical,                       intent(in),    optional :: degrees   !< Angles in degrees.
   class(expression_host),        intent(inout), optional :: host      !< Expression host.
   type(field_expression)                                 :: field     !< Compiled field.
   real(R8P), allocatable                                 :: v(:,:,:)  !< Block values.
   integer(I4P), allocatable                              :: act(:)    !< Active blocks.
   type(block_eval_buf), allocatable                      :: bufs(:)   !< Parallel block buffers.
   integer(I4P)                                           :: nb, nact, idx, b, v_lo(3), layers(2,3), win(2,3) !< Block loop.

   call field%compile(text, mesh, iostat, iomsg, symbols=symbols, degrees=degrees)
   if (iostat /= 0_I4P) return
   call plane%plan(mesh, origin, normal, iostat, iomsg, nu=nu, nv=nv, u_hint=u_hint, width=width, height=height)
   if (iostat /= 0_I4P) return
   nb = size(mesh%blocks, kind=I4P)
   allocate(act(nb))
   nact = 0_I4P
   do b = 1_I4P, nb
      if (.not. plane%cut(b)) cycle
      nact = nact + 1_I4P
      act(nact) = b
   enddo
   if (nact >= 2_I4P .and. (.not. present(host)) .and. field%is_parallel_safe()) then
      allocate(bufs(nact))
      !$omp parallel do default(none) shared(nact, act, mesh, field, plane, bufs) &
      !$omp private(idx, b, win) schedule(dynamic, 1)
      do idx = 1_I4P, nact
         b = act(idx)
         win = plane%window(mesh%blocks(b))
         call field%on_block_window_numeric(mesh, b, win, bufs(idx)%v, bufs(idx)%v_lo, bufs(idx)%layers, &
                                            bufs(idx)%iostat, bufs(idx)%one_sided)
      enddo
      !$omp end parallel do
      do idx = 1_I4P, nact
         b = act(idx)
         if (bufs(idx)%iostat /= 0_I4P) then
            call field%on_block_window(mesh, b, plane%window(mesh%blocks(b)), v, v_lo, layers, iostat, iomsg)
            return
         endif
         call plane%paint(mesh%blocks(b), bufs(idx)%v, bufs(idx)%layers, v_lo=bufs(idx)%v_lo)
      enddo
   else
      do idx = 1_I4P, nact
         b = act(idx)
         call field%on_block_window(mesh, b, plane%window(mesh%blocks(b)), v, v_lo, layers, iostat, iomsg, host)
         if (iostat /= 0_I4P) return
         call plane%paint(mesh%blocks(b), v, layers, v_lo=v_lo)
      enddo
   endif
   endsubroutine slice_oblique_field

   subroutine ortho_slices(mesh, text, center, px, py, pz, iostat, iomsg, points)
   !< Extract three orthogonal axis-aligned slices (`x=center(1)`, `y=center(2)`, `z=center(3)`) in one call.
   type(mesh_object),             intent(in)           :: mesh      !< 3D mesh.
   character(len=*),              intent(in)           :: text      !< Field name or expression.
   real(R8P),                     intent(in)           :: center(3) !< Intersection point `(x0, y0, z0)`.
   type(mesh_plane),              intent(out)          :: px, py, pz !< Slices normal to X, Y, Z.
   integer(I4P),                  intent(out)          :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg     !< Error message.
   integer(I4P),                  intent(in), optional :: points    !< Max points along an axis.

   call slice_field(mesh, text, px, normal=1_I4P, position=center(1), points=points, iostat=iostat, iomsg=iomsg)
   if (iostat /= 0_I4P) return
   call slice_field(mesh, text, py, normal=2_I4P, position=center(2), points=points, iostat=iostat, iomsg=iomsg)
   if (iostat /= 0_I4P) return
   call slice_field(mesh, text, pz, normal=3_I4P, position=center(3), points=points, iostat=iostat, iomsg=iomsg)
   endsubroutine ortho_slices
endmodule foresight_mesh_fields
