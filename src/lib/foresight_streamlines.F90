!< foresight_streamlines, 2D RK4 streamline integration on uniform and AMR mesh slices.
module foresight_streamlines
!< foresight_streamlines, 2D RK4 streamline integration on uniform and AMR mesh slices.
!<
!< Integrates 2D streamlines using normalized arc-length 4th-order Runge-Kutta (RK4) with
!< C1 bicubic Catmull-Rom velocity interpolation (falling back to bilinear near boundaries
!< and solid masks). Supports:
!< - Explicit seed lists (`trace_streamlines`)
!< - Power-clustered inflow rakes (`seed_inflow_rake`, matching IRIS `album3d_render.py`)
!< - Jobard-Lefer (1997) minimum-separation evenly spaced streamlines (`trace_streamlines_even`)
!< - Strict solid-body mask stopping (zero streamline points inside a mask)
!< - Direct slicing and tracing from a `mesh_object` (`mesh_streamlines`)
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_quiet_nan, ieee_value
use foresight_isosurface, only : isosurface_object
use foresight_mesh, only : mesh_block, mesh_object
use foresight_mesh_fields, only : field_expression, slice_field
use foresight_mesh_slice, only : find_cell, mesh_plane
use foresight_surface, only : surface_object
use foresight_unstructured, only : unstructured_mesh_object
use foresight_unstructured_ops, only : eval_unstructured_field
use penf, only : I4P, R8P

implicit none
private
public :: mesh_streamlines
public :: mesh_streamlines_3d
public :: seed_inflow_rake
public :: streamline_set
public :: streamline3d_set
public :: streamlines_to_tubes
public :: trace_streamlines
public :: trace_streamlines_3d
public :: trace_streamlines_even
public :: trace_unstructured_streamlines
public :: trace_unstructured_streamlines_3d

type :: streamline_set
   !< Collection of 2D streamlines stored as NaN-separated `(x, y)` arrays ready for `fig%plot`.
   real(R8P),    allocatable :: x(:)       !< NaN-separated x coordinates.
   real(R8P),    allocatable :: y(:)       !< NaN-separated y coordinates.
   integer(I4P), allocatable :: starts(:)  !< 1-based start index of each streamline in `x`, `y`.
   integer(I4P), allocatable :: lengths(:) !< Point count of each streamline.
   integer(I4P)              :: count = 0_I4P !< Number of streamlines.
   integer(I4P)              :: npts  = 0_I4P !< Used entries in `x`, `y` (including NaN separators).
   contains
      procedure, pass(self) :: clear       !< Reset streamline storage.
      procedure, pass(self) :: append_line !< Append one streamline `(lx, ly)` with NaN separator.
      procedure, pass(self) :: trim_arrays !< Trim internal capacity to exact used length.
endtype streamline_set

type :: streamline3d_set
   !< Collection of 3D streamlines stored as NaN-separated `p(3, :)` curves with per-point scalar `s(:)`.
   real(R8P),    allocatable :: p(:,:)     !< NaN-separated 3D positions `(3, npts)`.
   real(R8P),    allocatable :: s(:)       !< Per-point scalar (e.g. speed `|u|`), NaN at separators.
   integer(I4P), allocatable :: starts(:)  !< 1-based start index of each streamline.
   integer(I4P), allocatable :: lengths(:) !< Point count of each streamline.
   integer(I4P)              :: count = 0_I4P !< Number of 3D streamlines.
   integer(I4P)              :: npts  = 0_I4P !< Used entries in `p`, `s`.
   contains
      procedure, pass(self) :: clear       => clear_3d       !< Reset 3D streamline storage.
      procedure, pass(self) :: append_line => append_line_3d !< Append one 3D curve `lp(3, n)` + `ls(n)`.
      procedure, pass(self) :: trim_arrays => trim_arrays_3d !< Trim internal capacity to exact length.
      procedure, pass(self) :: length      => length_3d      !< Arc length of 3D streamline `idx`.
endtype streamline3d_set

type :: occ_grid
   !< Jobard-Lefer minimum-separation spatial occupancy grid (flat linked lists).
   real(R8P)                 :: xmin = 0.0_R8P !< Domain lower x.
   real(R8P)                 :: ymin = 0.0_R8P !< Domain lower y.
   real(R8P)                 :: h    = 1.0_R8P !< Cell size (= d_sep).
   integer(I4P)              :: nx   = 0_I4P   !< Grid columns.
   integer(I4P)              :: ny   = 0_I4P   !< Grid rows.
   integer(I4P)              :: n    = 0_I4P   !< Stored sample points.
   integer(I4P), allocatable :: head(:,:)      !< Head index per cell (0 = empty).
   integer(I4P), allocatable :: next_pt(:)     !< Next point index in cell linked list.
   integer(I4P), allocatable :: line_id(:)     !< Owning streamline ID (0 = pre-existing).
   real(R8P),    allocatable :: px(:)          !< Sample x coordinates.
   real(R8P),    allocatable :: py(:)          !< Sample y coordinates.
endtype occ_grid

contains

   pure subroutine clear(self)
   !< Reset streamline storage.
   class(streamline_set), intent(inout) :: self !< Streamline collection.

   if (allocated(self%x)) deallocate(self%x)
   if (allocated(self%y)) deallocate(self%y)
   if (allocated(self%starts)) deallocate(self%starts)
   if (allocated(self%lengths)) deallocate(self%lengths)
   self%count = 0_I4P
   self%npts = 0_I4P
   endsubroutine clear

   pure subroutine append_line(self, lx, ly)
   !< Append a streamline curve `(lx, ly)` to the collection with a NaN separator before it if non-empty.
   class(streamline_set), intent(inout) :: self  !< Streamline collection.
   real(R8P),             intent(in)    :: lx(:) !< Streamline x points.
   real(R8P),             intent(in)    :: ly(:) !< Streamline y points.
   integer(I4P)                         :: n, need, cap, start_idx
   real(R8P)                            :: nan_v

   n = min(size(lx, kind=I4P), size(ly, kind=I4P))
   if (n < 2_I4P) return
   nan_v = ieee_value(1.0_R8P, ieee_quiet_nan)

   need = self%npts + n + merge(1_I4P, 0_I4P, self%count > 0_I4P)
   if (.not. allocated(self%x)) then
      cap = max(256_I4P, need)
      allocate(self%x(cap), self%y(cap))
   elseif (need > size(self%x, kind=I4P)) then
      cap = max(2_I4P * size(self%x, kind=I4P), need)
      call grow_real(self%x, self%npts, cap)
      call grow_real(self%y, self%npts, cap)
   endif

   if (self%count > 0_I4P) then
      self%npts = self%npts + 1_I4P
      self%x(self%npts) = nan_v
      self%y(self%npts) = nan_v
   endif
   start_idx = self%npts + 1_I4P
   self%x(start_idx:start_idx + n - 1_I4P) = lx(1:n)
   self%y(start_idx:start_idx + n - 1_I4P) = ly(1:n)
   self%npts = self%npts + n

   if (.not. allocated(self%starts)) then
      allocate(self%starts(32), self%lengths(32))
   elseif (self%count + 1_I4P > size(self%starts, kind=I4P)) then
      cap = 2_I4P * size(self%starts, kind=I4P)
      call grow_int(self%starts, self%count, cap)
      call grow_int(self%lengths, self%count, cap)
   endif
   self%count = self%count + 1_I4P
   self%starts(self%count) = start_idx
   self%lengths(self%count) = n
   endsubroutine append_line

   pure subroutine trim_arrays(self)
   !< Trim internal buffers to exact used length (`npts` and `count`).
   class(streamline_set), intent(inout) :: self !< Streamline collection.
   real(R8P),    allocatable            :: rx(:), ry(:)
   integer(I4P), allocatable            :: rs(:), rl(:)

   if (self%npts == 0_I4P) then
      call self%clear
      allocate(self%x(0), self%y(0), self%starts(0), self%lengths(0))
      return
   endif
   allocate(rx(self%npts), ry(self%npts))
   rx = self%x(1:self%npts)
   ry = self%y(1:self%npts)
   call move_alloc(rx, self%x)
   call move_alloc(ry, self%y)

   allocate(rs(self%count), rl(self%count))
   rs = self%starts(1:self%count)
   rl = self%lengths(1:self%count)
   call move_alloc(rs, self%starts)
   call move_alloc(rl, self%lengths)
   endsubroutine trim_arrays

   pure subroutine seed_inflow_rake(x_start, y0, y1, n, seeds, cluster)
   !< Generate `n` inflow seed points along `x = x_start` on `[y0, y1]` with optional power clustering towards `y0`.
   !<
   !< Matches IRIS `album3d_render.py`: `r_i = y0 + (y1 - y0) * ((i - 0.5) / n)**cluster`.
   real(R8P),              intent(in)           :: x_start    !< Inflow x coordinate.
   real(R8P),              intent(in)           :: y0         !< Lower y bound (cluster focus).
   real(R8P),              intent(in)           :: y1         !< Upper y bound.
   integer(I4P),           intent(in)           :: n          !< Number of seeds.
   real(R8P), allocatable, intent(out)          :: seeds(:,:) !< Seed coordinates `(2, n)`.
   real(R8P),              intent(in), optional :: cluster    !< Power exponent (>1 clusters toward `y0`, default 1.0).
   real(R8P)                                    :: p, t
   integer(I4P)                                 :: i

   p = 1.0_R8P
   if (present(cluster)) p = max(cluster, 0.05_R8P)
   if (n <= 0_I4P) then
      allocate(seeds(2, 0))
      return
   endif
   allocate(seeds(2, n))
   do i = 1_I4P, n
      t = (real(i, R8P) - 0.5_R8P) / real(n, R8P)
      seeds(1, i) = x_start
      seeds(2, i) = y0 + (y1 - y0) * (t**p)
   enddo
   endsubroutine seed_inflow_rake

   subroutine trace_streamlines(u, v, extent, seeds, lines, direction, step, max_steps, max_length, min_speed, &
                                mask, append)
   !< Integrate 2D streamlines from explicit `seeds(2, :)` using arc-length RK4 on a uniform grid.
   real(R8P),             intent(in)           :: u(:,:)     !< x-velocity `(nx, ny)`.
   real(R8P),             intent(in)           :: v(:,:)     !< y-velocity `(nx, ny)`.
   real(R8P),             intent(in)           :: extent(4)  !< Domain `[xmin, xmax, ymin, ymax]`.
   real(R8P),             intent(in)           :: seeds(:,:) !< Seed positions `(2, n_seeds)`.
   type(streamline_set),  intent(inout)        :: lines      !< Output streamlines.
   character(len=*),      intent(in), optional :: direction  !< `'forward'` (default), `'backward'`, or `'both'`.
   real(R8P),             intent(in), optional :: step       !< RK4 arc-length step (default `0.25 * min(dx, dy)`).
   integer(I4P),          intent(in), optional :: max_steps  !< Max RK4 steps per branch (default 4000).
   real(R8P),             intent(in), optional :: max_length !< Max arc-length per branch (default `4*diag`).
   real(R8P),             intent(in), optional :: min_speed  !< Stagnation threshold (default `1e-12`).
   logical,               intent(in), optional :: mask(:,:)  !< Solid mask `.true.` inside solid `(nx, ny)`.
   logical,               intent(in), optional :: append     !< Append to existing `lines` (default `.false.`).
   real(R8P)                                   :: ds, max_len, vmin, dx, dy, diag
   integer(I4P)                                :: nx, ny, nmax, s, dir_mode, nf, nb, nt
   real(R8P), allocatable                      :: fx(:), fy(:), bx(:), by(:), cx(:), cy(:)
   logical                                     :: do_append, has_mask
   logical, allocatable                        :: mask_loc(:,:)

   do_append = .false.
   if (present(append)) do_append = append
   if (.not. do_append) call lines%clear

   nx = size(u, 1, kind=I4P)
   ny = size(u, 2, kind=I4P)
   if (nx < 2_I4P .or. ny < 2_I4P .or. size(v, 1, kind=I4P) /= nx .or. size(v, 2, kind=I4P) /= ny) then
      call lines%trim_arrays
      return
   endif
   dx = (extent(2) - extent(1)) / real(nx, R8P)
   dy = (extent(4) - extent(3)) / real(ny, R8P)
   if (dx <= 0.0_R8P .or. dy <= 0.0_R8P) then
      call lines%trim_arrays
      return
   endif
   diag = hypot(extent(2) - extent(1), extent(4) - extent(3))

   ds = 0.25_R8P * min(dx, dy)
   if (present(step)) then
      if (step > 0.0_R8P) ds = step
   endif
   nmax = 4000_I4P
   if (present(max_steps)) nmax = max(max_steps, 1_I4P)
   max_len = 4.0_R8P * diag
   if (present(max_length)) then
      if (max_length > 0.0_R8P) max_len = max_length
   endif
   vmin = 1.0e-12_R8P
   if (present(min_speed)) vmin = max(min_speed, 0.0_R8P)

   dir_mode = 1_I4P ! 1 = forward, -1 = backward, 0 = both
   if (present(direction)) then
      select case (trim(direction))
      case ('backward', 'back')
         dir_mode = -1_I4P
      case ('both', 'bidirectional')
         dir_mode = 0_I4P
      case default
         dir_mode = 1_I4P
      endselect
   endif

   has_mask = present(mask)
   if (has_mask) then
      if (size(mask, 1, kind=I4P) == nx .and. size(mask, 2, kind=I4P) == ny) then
         allocate(mask_loc(nx, ny))
         mask_loc = mask
      else
         has_mask = .false.
      endif
   endif
   if (.not. has_mask) allocate(mask_loc(1, 1), source=.false.)

   allocate(fx(nmax + 1_I4P), fy(nmax + 1_I4P))
   allocate(bx(nmax + 1_I4P), by(nmax + 1_I4P))

   do s = 1_I4P, size(seeds, 2, kind=I4P)
      if (dir_mode == 1_I4P) then
         call integrate_branch(u, v, extent, nx, ny, dx, dy, seeds(1, s), seeds(2, s), 1.0_R8P, ds, nmax, max_len, &
                               vmin, has_mask, mask_loc, .false., mask_loc, fx, fy, nf)
         if (nf >= 2_I4P) call lines%append_line(fx(1:nf), fy(1:nf))
      elseif (dir_mode == -1_I4P) then
         call integrate_branch(u, v, extent, nx, ny, dx, dy, seeds(1, s), seeds(2, s), -1.0_R8P, ds, nmax, max_len, &
                               vmin, has_mask, mask_loc, .false., mask_loc, bx, by, nb)
         if (nb >= 2_I4P) call lines%append_line(bx(nb:1:-1), by(nb:1:-1))
      else
         call integrate_branch(u, v, extent, nx, ny, dx, dy, seeds(1, s), seeds(2, s), -1.0_R8P, ds, nmax, &
                               0.5_R8P * max_len, vmin, has_mask, mask_loc, .false., mask_loc, bx, by, nb)
         call integrate_branch(u, v, extent, nx, ny, dx, dy, seeds(1, s), seeds(2, s), 1.0_R8P, ds, nmax, &
                               0.5_R8P * max_len, vmin, has_mask, mask_loc, .false., mask_loc, fx, fy, nf)
         if (nb > 0_I4P .and. nf > 0_I4P) then
            nt = nb + nf - 1_I4P
            if (nt >= 2_I4P) then
               allocate(cx(nt), cy(nt))
               cx(1:nb) = bx(nb:1:-1)
               cy(1:nb) = by(nb:1:-1)
               if (nf > 1_I4P) then
                  cx(nb + 1_I4P:nt) = fx(2:nf)
                  cy(nb + 1_I4P:nt) = fy(2:nf)
               endif
               call lines%append_line(cx, cy)
               deallocate(cx, cy)
            endif
         endif
      endif
   enddo
   call lines%trim_arrays
   endsubroutine trace_streamlines

   subroutine trace_streamlines_even(u, v, extent, spacing, lines, d_test, step, max_steps, max_length, min_length, &
                                     min_speed, mask, active_mask, existing, append)
   !< Jobard-Lefer (1997) evenly spaced 2D streamlines with minimum separation `spacing` (`d_sep`).
   !<
   !< Suitable for wake filling (`active_mask` restricting streamlines to `x > x_base .and. M < wake_mach`)
   !< or full-domain evenly spaced flow topology.
   real(R8P),             intent(in)           :: u(:,:)           !< x-velocity `(nx, ny)`.
   real(R8P),             intent(in)           :: v(:,:)           !< y-velocity `(nx, ny)`.
   real(R8P),             intent(in)           :: extent(4)        !< Domain `[xmin, xmax, ymin, ymax]`.
   real(R8P),             intent(in)           :: spacing          !< Minimum seed separation `d_sep`.
   type(streamline_set),  intent(inout)        :: lines            !< Output streamlines.
   real(R8P),             intent(in), optional :: d_test           !< Stop separation (default `0.5 * spacing`).
   real(R8P),             intent(in), optional :: step             !< RK4 arc-length step.
   integer(I4P),          intent(in), optional :: max_steps        !< Max steps per branch (default 2000).
   real(R8P),             intent(in), optional :: max_length       !< Max arc-length per streamline.
   real(R8P),             intent(in), optional :: min_length       !< Min accepted streamline length (default `0.5*spacing`).
   real(R8P),             intent(in), optional :: min_speed        !< Stagnation threshold (default `1e-12`).
   logical,               intent(in), optional :: mask(:,:)        !< Solid mask `.true.` inside solid `(nx, ny)`.
   logical,               intent(in), optional :: active_mask(:,:) !< Optional active region `.true.` where tracing is allowed.
   type(streamline_set),  intent(in), optional :: existing         !< Optional pre-existing streamlines to avoid.
   logical,               intent(in), optional :: append           !< Append to `lines` (default `.false.`).
   type(occ_grid)                              :: occ
   real(R8P)                                   :: dsep, dstop, ds, max_len, min_len, vmin, dx, dy, diag
   real(R8P)                                   :: sx, sy, tdx, tdy, tlen, curve_len
   integer(I4P)                                :: nx, ny, nmax, k, q_head, q_tail, q_cap, lid, self_skip
   integer(I4P)                                :: nf, nb, nt, ix, iy, nqx, nqy, stride, p0, p1, m
   real(R8P), allocatable                      :: qx(:), qy(:), fx(:), fy(:), bx(:), by(:), cx(:), cy(:)
   logical                                     :: do_append, has_mask, has_active
   logical, allocatable                        :: mask_loc(:,:), active_loc(:,:)

   do_append = .false.
   if (present(append)) do_append = append
   if (.not. do_append) call lines%clear

   nx = size(u, 1, kind=I4P)
   ny = size(u, 2, kind=I4P)
   if (nx < 2_I4P .or. ny < 2_I4P .or. size(v, 1, kind=I4P) /= nx .or. size(v, 2, kind=I4P) /= ny .or. &
       spacing <= 0.0_R8P) then
      call lines%trim_arrays
      return
   endif
   dx = (extent(2) - extent(1)) / real(nx, R8P)
   dy = (extent(4) - extent(3)) / real(ny, R8P)
   if (dx <= 0.0_R8P .or. dy <= 0.0_R8P) then
      call lines%trim_arrays
      return
   endif
   diag = hypot(extent(2) - extent(1), extent(4) - extent(3))

   dsep = spacing
   dstop = 0.5_R8P * dsep
   if (present(d_test)) then
      if (d_test > 0.0_R8P) dstop = min(d_test, dsep)
   endif
   ds = min(0.25_R8P * min(dx, dy), 0.25_R8P * dstop)
   if (present(step)) then
      if (step > 0.0_R8P) ds = step
   endif
   nmax = 2000_I4P
   if (present(max_steps)) nmax = max(max_steps, 1_I4P)
   max_len = 3.0_R8P * diag
   if (present(max_length)) then
      if (max_length > 0.0_R8P) max_len = max_length
   endif
   min_len = 0.5_R8P * dsep
   if (present(min_length)) min_len = max(min_length, ds)
   vmin = 1.0e-12_R8P
   if (present(min_speed)) vmin = max(min_speed, 0.0_R8P)

   has_mask = present(mask)
   if (has_mask) then
      if (size(mask, 1, kind=I4P) == nx .and. size(mask, 2, kind=I4P) == ny) then
         allocate(mask_loc(nx, ny))
         mask_loc = mask
      else
         has_mask = .false.
      endif
   endif
   if (.not. has_mask) allocate(mask_loc(1, 1), source=.false.)

   has_active = present(active_mask)
   if (has_active) then
      if (size(active_mask, 1, kind=I4P) == nx .and. size(active_mask, 2, kind=I4P) == ny) then
         allocate(active_loc(nx, ny))
         active_loc = active_mask
      else
         has_active = .false.
      endif
   endif
   if (.not. has_active) allocate(active_loc(1, 1), source=.true.)

   call occ_init(occ, extent, dsep)
   q_cap = 1024_I4P
   allocate(qx(q_cap), qy(q_cap))
   q_head = 1_I4P
   q_tail = 0_I4P

   ! Seed occupancy grid from existing streamlines if provided
   if (present(existing)) then
      do k = 1_I4P, existing%count
         p0 = existing%starts(k)
         p1 = p0 + existing%lengths(k) - 1_I4P
         do m = p0, p1
            call occ_add(occ, existing%x(m), existing%y(m), 0_I4P)
         enddo
      enddo
   endif

   ! Deterministic coarse background seed scan so disconnected regions (e.g. wakes) are always seeded
   nqx = max(1_I4P, int(ceiling((extent(2) - extent(1)) / (0.6_R8P * dsep)), I4P))
   nqy = max(1_I4P, int(ceiling((extent(4) - extent(3)) / (0.6_R8P * dsep)), I4P))
   do iy = 1_I4P, nqy
      sy = extent(3) + (real(iy, R8P) - 0.5_R8P) * (extent(4) - extent(3)) / real(nqy, R8P)
      do ix = 1_I4P, nqx
         sx = extent(1) + (real(ix, R8P) - 0.5_R8P) * (extent(2) - extent(1)) / real(nqx, R8P)
         call enqueue_seed(qx, qy, q_tail, q_cap, sx, sy)
      enddo
   enddo

   allocate(fx(nmax + 1_I4P), fy(nmax + 1_I4P))
   allocate(bx(nmax + 1_I4P), by(nmax + 1_I4P))
   self_skip = max(4_I4P, int(ceiling(2.2_R8P * dsep / max(ds, 1.0e-12_R8P)), I4P))
   stride = max(1_I4P, int(ceiling(dsep / max(ds, 1.0e-12_R8P)), I4P))
   lid = 0_I4P

   do while (q_head <= q_tail)
      sx = qx(q_head)
      sy = qy(q_head)
      q_head = q_head + 1_I4P
      if (sx < extent(1) .or. sx > extent(2) .or. sy < extent(3) .or. sy > extent(4)) cycle
      if (.not. point_allowed(sx, sy, extent, nx, ny, dx, dy, has_mask, mask_loc, has_active, active_loc)) cycle
      if (occ_too_close(occ, sx, sy, dsep, -1_I4P, 0_I4P)) cycle

      lid = lid + 1_I4P
      call integrate_branch_even(u, v, extent, nx, ny, dx, dy, sx, sy, -1.0_R8P, ds, nmax, 0.5_R8P * max_len, &
                                 vmin, has_mask, mask_loc, has_active, active_loc, occ, dstop, self_skip, bx, by, nb)
      call integrate_branch_even(u, v, extent, nx, ny, dx, dy, sx, sy, 1.0_R8P, ds, nmax, 0.5_R8P * max_len, &
                                 vmin, has_mask, mask_loc, has_active, active_loc, occ, dstop, self_skip, fx, fy, nf)
      if (nb <= 0_I4P .or. nf <= 0_I4P) cycle
      nt = nb + nf - 1_I4P
      if (nt < 2_I4P) cycle

      allocate(cx(nt), cy(nt))
      cx(1:nb) = bx(nb:1:-1)
      cy(1:nb) = by(nb:1:-1)
      if (nf > 1_I4P) then
         cx(nb + 1_I4P:nt) = fx(2:nf)
         cy(nb + 1_I4P:nt) = fy(2:nf)
      endif

      curve_len = 0.0_R8P
      do m = 2_I4P, nt
         curve_len = curve_len + hypot(cx(m) - cx(m - 1_I4P), cy(m) - cy(m - 1_I4P))
      enddo

      if (curve_len >= min_len) then
         call lines%append_line(cx, cy)
         do m = 1_I4P, nt
            call occ_add(occ, cx(m), cy(m), lid)
         enddo
         ! Jobard-Lefer lateral candidate seeds at +/- d_sep along the streamline normal
         do m = 1_I4P, nt, stride
            if (m < nt) then
               tdx = cx(m + 1_I4P) - cx(m)
               tdy = cy(m + 1_I4P) - cy(m)
            else
               tdx = cx(m) - cx(m - 1_I4P)
               tdy = cy(m) - cy(m - 1_I4P)
            endif
            tlen = hypot(tdx, tdy)
            if (tlen > 1.0e-15_R8P) then
               tdx = tdx / tlen
               tdy = tdy / tlen
               call enqueue_seed(qx, qy, q_tail, q_cap, cx(m) - dsep * tdy, cy(m) + dsep * tdx)
               call enqueue_seed(qx, qy, q_tail, q_cap, cx(m) + dsep * tdy, cy(m) - dsep * tdx)
            endif
         enddo
      endif
      deallocate(cx, cy)
   enddo
   call lines%trim_arrays
   endsubroutine trace_streamlines_even

   subroutine mesh_streamlines(mesh, u_expr, v_expr, lines, normal, position, points, seeds, x_start, y_range, &
                               n_inflow, cluster, spacing, direction, step, max_steps, min_speed, surface, &
                               mask_pad, iostat, iomsg)
   !< Slice velocity components `(u_expr, v_expr)` from `mesh` and trace 2D streamlines.
   type(mesh_object),             intent(in)            :: mesh       !< Source mesh.
   character(len=*),              intent(in)            :: u_expr     !< In-plane horizontal velocity expression.
   character(len=*),              intent(in)            :: v_expr     !< In-plane vertical velocity expression.
   type(streamline_set),          intent(inout)         :: lines      !< Output streamlines.
   integer(I4P),                  intent(in),  optional :: normal     !< Plane normal axis (1..3); auto for 2D.
   real(R8P),                     intent(in),  optional :: position   !< Plane position along `normal`.
   integer(I4P),                  intent(in),  optional :: points     !< Max samples along longest axis.
   real(R8P),                     intent(in),  optional :: seeds(:,:) !< Explicit seeds `(2, n)`.
   real(R8P),                     intent(in),  optional :: x_start    !< Inflow rake x coordinate.
   real(R8P),                     intent(in),  optional :: y_range(2) !< Inflow rake `[y0, y1]`.
   integer(I4P),                  intent(in),  optional :: n_inflow   !< Number of inflow rake seeds.
   real(R8P),                     intent(in),  optional :: cluster    !< Inflow rake power exponent.
   real(R8P),                     intent(in),  optional :: spacing    !< Even Jobard-Lefer spacing (optional).
   character(len=*),              intent(in),  optional :: direction  !< `'forward'`, `'backward'`, or `'both'`.
   real(R8P),                     intent(in),  optional :: step       !< RK4 step size.
   integer(I4P),                  intent(in),  optional :: max_steps  !< Max RK4 steps per branch.
   real(R8P),                     intent(in),  optional :: min_speed  !< Stagnation threshold.
   type(surface_object),          intent(in),  optional :: surface    !< Optional solid body surface for masking.
   real(R8P),                     intent(in),  optional :: mask_pad   !< Solid mask inflation radius.
   integer(I4P),                  intent(out), optional :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out), optional :: iomsg      !< Error message.
   type(mesh_plane)                                     :: pu, pv
   real(R8P)                                            :: ext(4), x0, y0, y1, pad_v
   real(R8P), allocatable                               :: xs(:), ys(:), rake(:,:)
   logical,   allocatable                               :: smask(:,:)
   character(len=:), allocatable                        :: msg
   integer(I4P)                                         :: ios, n_rake, nx, ny

   call lines%clear
   call slice_field(mesh, u_expr, pu, normal, position, points, ios, msg)
   if (ios == 0_I4P) call slice_field(mesh, v_expr, pv, normal, position, points, ios, msg)
   if (ios /= 0_I4P) then
      if (present(iostat)) iostat = ios
      if (present(iomsg)) iomsg = msg
      return
   endif

   nx = pu%n(1)
   ny = pu%n(2)
   ext = [pu%lo(1), pu%lo(1) + real(nx, R8P) * pu%spacing(1), &
          pu%lo(2), pu%lo(2) + real(ny, R8P) * pu%spacing(2)]

   if (present(surface)) then
      xs = pu%x(1_I4P)
      ys = pu%x(2_I4P)
      pad_v = 0.0_R8P
      if (present(mask_pad)) pad_v = mask_pad
      allocate(smask(nx, ny))
      call surface%mask_grid(xs, ys, pu%normal, pu%position, pad_v, smask)
   endif

   if (present(seeds)) then
      if (allocated(smask)) then
         call trace_streamlines(pu%values, pv%values, ext, seeds, lines, direction=direction, step=step, &
                                max_steps=max_steps, min_speed=min_speed, mask=smask)
      else
         call trace_streamlines(pu%values, pv%values, ext, seeds, lines, direction=direction, step=step, &
                                max_steps=max_steps, min_speed=min_speed)
      endif
   elseif (present(spacing) .and. .not. present(n_inflow)) then
      if (allocated(smask)) then
         call trace_streamlines_even(pu%values, pv%values, ext, spacing, lines, step=step, max_steps=max_steps, &
                                     min_speed=min_speed, mask=smask)
      else
         call trace_streamlines_even(pu%values, pv%values, ext, spacing, lines, step=step, max_steps=max_steps, &
                                     min_speed=min_speed)
      endif
   else
      n_rake = 18_I4P
      if (present(n_inflow)) n_rake = n_inflow
      x0 = ext(1) + 0.5_R8P * pu%spacing(1)
      if (present(x_start)) x0 = x_start
      y0 = ext(3) + 0.5_R8P * pu%spacing(2)
      y1 = ext(4) - 0.5_R8P * pu%spacing(2)
      if (present(y_range)) then
         y0 = y_range(1)
         y1 = y_range(2)
      endif
      call seed_inflow_rake(x0, y0, y1, n_rake, rake, cluster=cluster)
      if (allocated(smask)) then
         call trace_streamlines(pu%values, pv%values, ext, rake, lines, direction=direction, step=step, &
                                max_steps=max_steps, min_speed=min_speed, mask=smask)
      else
         call trace_streamlines(pu%values, pv%values, ext, rake, lines, direction=direction, step=step, &
                                max_steps=max_steps, min_speed=min_speed)
      endif
      if (present(spacing)) then
         if (allocated(smask)) then
            call trace_streamlines_even(pu%values, pv%values, ext, spacing, lines, step=step, max_steps=max_steps, &
                                        min_speed=min_speed, mask=smask, existing=lines, append=.true.)
         else
            call trace_streamlines_even(pu%values, pv%values, ext, spacing, lines, step=step, max_steps=max_steps, &
                                        min_speed=min_speed, existing=lines, append=.true.)
         endif
      endif
   endif

   if (present(iostat)) iostat = 0_I4P
   if (present(iomsg)) iomsg = ''
   endsubroutine mesh_streamlines

   !--- Internal RK4 & interpolation kernels ---------------------------------------------------------------------------

   pure function point_allowed(x, y, ext, nx, ny, dx, dy, has_mask, mask, has_active, active) result(ok)
   !< True when `(x, y)` lies inside `ext`, outside `mask` (if present), and inside `active` (if present).
   real(R8P),    intent(in) :: x, y, ext(4), dx, dy
   integer(I4P), intent(in) :: nx, ny
   logical,      intent(in) :: has_mask, mask(:,:), has_active, active(:,:)
   logical                  :: ok
   integer(I4P)             :: ic, jc

   ok = .false.
   if (x < ext(1) .or. x > ext(2) .or. y < ext(3) .or. y > ext(4)) return
   ic = min(max(int(floor((x - ext(1)) / dx), I4P) + 1_I4P, 1_I4P), nx)
   jc = min(max(int(floor((y - ext(3)) / dy), I4P) + 1_I4P, 1_I4P), ny)
   if (has_mask) then
      if (mask(ic, jc)) return
   endif
   if (has_active) then
      if (.not. active(ic, jc)) return
   endif
   ok = .true.
   endfunction point_allowed

   pure subroutine sample_velocity(u, v, ext, nx, ny, dx, dy, x, y, has_mask, mask, has_active, active, ux, vy, ok)
   !< Evaluate velocity `(ux, vy)` at `(x, y)` using C1 bicubic Catmull-Rom (fallback bilinear near edges/mask).
   integer(I4P), intent(in)  :: nx, ny
   real(R8P),    intent(in)  :: u(nx, ny), v(nx, ny), ext(4), dx, dy, x, y
   logical,      intent(in)  :: has_mask, mask(:,:), has_active, active(:,:)
   real(R8P),    intent(out) :: ux, vy
   logical,      intent(out) :: ok
   real(R8P)                 :: fx, fy, tx, ty, wx(4), wy(4), ru, rv
   integer(I4P)              :: i0, j0, ii, jj, a, b
   logical                   :: use_cubic

   ux = 0.0_R8P ; vy = 0.0_R8P ; ok = .false.
   if (.not. point_allowed(x, y, ext, nx, ny, dx, dy, has_mask, mask, has_active, active)) return

   fx = (x - (ext(1) + 0.5_R8P * dx)) / dx
   fy = (y - (ext(3) + 0.5_R8P * dy)) / dy
   fx = min(max(fx, 0.0_R8P), real(nx - 1_I4P, R8P))
   fy = min(max(fy, 0.0_R8P), real(ny - 1_I4P, R8P))
   i0 = min(max(int(floor(fx), I4P) + 1_I4P, 1_I4P), nx - 1_I4P)
   j0 = min(max(int(floor(fy), I4P) + 1_I4P, 1_I4P), ny - 1_I4P)
   tx = min(max(fx - real(i0 - 1_I4P, R8P), 0.0_R8P), 1.0_R8P)
   ty = min(max(fy - real(j0 - 1_I4P, R8P), 0.0_R8P), 1.0_R8P)

   ! Verify 2x2 bilinear cell has finite velocities
   if (.not. (ieee_is_finite(u(i0, j0)) .and. ieee_is_finite(u(i0 + 1_I4P, j0)) .and. &
              ieee_is_finite(u(i0, j0 + 1_I4P)) .and. ieee_is_finite(u(i0 + 1_I4P, j0 + 1_I4P)) .and. &
              ieee_is_finite(v(i0, j0)) .and. ieee_is_finite(v(i0 + 1_I4P, j0)) .and. &
              ieee_is_finite(v(i0, j0 + 1_I4P)) .and. ieee_is_finite(v(i0 + 1_I4P, j0 + 1_I4P)))) return

   use_cubic = (i0 >= 2_I4P .and. i0 <= nx - 2_I4P .and. j0 >= 2_I4P .and. j0 <= ny - 2_I4P)
   if (use_cubic) then
      outer: do b = -1_I4P, 2_I4P
         jj = j0 + b
         do a = -1_I4P, 2_I4P
            ii = i0 + a
            if (.not. (ieee_is_finite(u(ii, jj)) .and. ieee_is_finite(v(ii, jj)))) then
               use_cubic = .false.
               exit outer
            endif
            if (has_mask) then
               if (mask(ii, jj)) then
                  use_cubic = .false.
                  exit outer
               endif
            endif
         enddo
      enddo outer
   endif

   if (use_cubic) then
      call catmull_weights(tx, wx)
      call catmull_weights(ty, wy)
      ux = 0.0_R8P
      vy = 0.0_R8P
      do b = 1_I4P, 4_I4P
         jj = j0 + b - 2_I4P
         ru = 0.0_R8P
         rv = 0.0_R8P
         do a = 1_I4P, 4_I4P
            ii = i0 + a - 2_I4P
            ru = ru + wx(a) * u(ii, jj)
            rv = rv + wx(a) * v(ii, jj)
         enddo
         ux = ux + wy(b) * ru
         vy = vy + wy(b) * rv
      enddo
   else
      ux = (1.0_R8P - tx) * ((1.0_R8P - ty) * u(i0, j0) + ty * u(i0, j0 + 1_I4P)) + &
           tx * ((1.0_R8P - ty) * u(i0 + 1_I4P, j0) + ty * u(i0 + 1_I4P, j0 + 1_I4P))
      vy = (1.0_R8P - tx) * ((1.0_R8P - ty) * v(i0, j0) + ty * v(i0, j0 + 1_I4P)) + &
           tx * ((1.0_R8P - ty) * v(i0 + 1_I4P, j0) + ty * v(i0 + 1_I4P, j0 + 1_I4P))
   endif
   ok = ieee_is_finite(ux) .and. ieee_is_finite(vy)
   endsubroutine sample_velocity

   pure subroutine catmull_weights(t, w)
   !< Catmull-Rom cubic interpolation weights for `t in [0, 1]`.
   real(R8P), intent(in)  :: t
   real(R8P), intent(out) :: w(4)
   real(R8P)              :: t2, t3

   t2 = t * t
   t3 = t2 * t
   w(1) = 0.5_R8P * (-t + 2.0_R8P * t2 - t3)
   w(2) = 0.5_R8P * (2.0_R8P - 5.0_R8P * t2 + 3.0_R8P * t3)
   w(3) = 0.5_R8P * (t + 4.0_R8P * t2 - 3.0_R8P * t3)
   w(4) = 0.5_R8P * (-t2 + t3)
   endsubroutine catmull_weights

   pure subroutine eval_tangent(u, v, ext, nx, ny, dx, dy, x, y, sgn, vmin, has_mask, mask, has_active, active, &
                                tx, ty, ok)
   !< Unit tangent vector `sgn * (u, v) / |V|` at `(x, y)`.
   integer(I4P), intent(in)  :: nx, ny
   real(R8P),    intent(in)  :: u(nx, ny), v(nx, ny), ext(4), dx, dy, x, y, sgn, vmin
   logical,      intent(in)  :: has_mask, mask(:,:), has_active, active(:,:)
   real(R8P),    intent(out) :: tx, ty
   logical,      intent(out) :: ok
   real(R8P)                 :: ux, vy, spd

   tx = 0.0_R8P ; ty = 0.0_R8P
   call sample_velocity(u, v, ext, nx, ny, dx, dy, x, y, has_mask, mask, has_active, active, ux, vy, ok)
   if (.not. ok) return
   spd = hypot(ux, vy)
   if (spd <= vmin .or. .not. ieee_is_finite(spd)) then
      ok = .false.
      return
   endif
   tx = sgn * ux / spd
   ty = sgn * vy / spd
   endsubroutine eval_tangent

   pure subroutine integrate_branch(u, v, ext, nx, ny, dx, dy, x0, y0, sgn, ds, nmax, max_len, vmin, &
                                    has_mask, mask, has_active, active, out_x, out_y, npts)
   !< Integrate one streamline branch (forward or backward) using arc-length RK4.
   integer(I4P), intent(in)  :: nx, ny, nmax
   real(R8P),    intent(in)  :: u(nx, ny), v(nx, ny), ext(4), dx, dy, x0, y0, sgn, ds, max_len, vmin
   logical,      intent(in)  :: has_mask, mask(:,:), has_active, active(:,:)
   real(R8P),    intent(out) :: out_x(:), out_y(:)
   integer(I4P), intent(out) :: npts
   real(R8P)                 :: x, y, xn, yn, k1x, k1y, k2x, k2y, k3x, k3y, k4x, k4y, total_len, step_len
   integer(I4P)              :: k
   logical                   :: ok

   npts = 0_I4P
   call eval_tangent(u, v, ext, nx, ny, dx, dy, x0, y0, sgn, vmin, has_mask, mask, has_active, active, k1x, k1y, ok)
   if (.not. ok) return
   npts = 1_I4P
   out_x(1) = x0
   out_y(1) = y0
   x = x0 ; y = y0
   total_len = 0.0_R8P

   do k = 1_I4P, nmax
      if (k > 1_I4P) then
         call eval_tangent(u, v, ext, nx, ny, dx, dy, x, y, sgn, vmin, has_mask, mask, has_active, active, k1x, k1y, ok)
         if (.not. ok) exit
      endif
      call eval_tangent(u, v, ext, nx, ny, dx, dy, x + 0.5_R8P * ds * k1x, y + 0.5_R8P * ds * k1y, sgn, vmin, &
                        has_mask, mask, has_active, active, k2x, k2y, ok)
      if (.not. ok) exit
      call eval_tangent(u, v, ext, nx, ny, dx, dy, x + 0.5_R8P * ds * k2x, y + 0.5_R8P * ds * k2y, sgn, vmin, &
                        has_mask, mask, has_active, active, k3x, k3y, ok)
      if (.not. ok) exit
      call eval_tangent(u, v, ext, nx, ny, dx, dy, x + ds * k3x, y + ds * k3y, sgn, vmin, &
                        has_mask, mask, has_active, active, k4x, k4y, ok)
      if (.not. ok) exit

      xn = x + (ds / 6.0_R8P) * (k1x + 2.0_R8P * k2x + 2.0_R8P * k3x + k4x)
      yn = y + (ds / 6.0_R8P) * (k1y + 2.0_R8P * k2y + 2.0_R8P * k3y + k4y)
      if (.not. point_allowed(0.5_R8P * (x + xn), 0.5_R8P * (y + yn), ext, nx, ny, dx, dy, &
                              has_mask, mask, has_active, active)) exit
      if (.not. point_allowed(xn, yn, ext, nx, ny, dx, dy, has_mask, mask, has_active, active)) exit

      step_len = hypot(xn - x, yn - y)
      if (step_len <= 1.0e-15_R8P) exit
      total_len = total_len + step_len
      npts = npts + 1_I4P
      out_x(npts) = xn
      out_y(npts) = yn
      x = xn ; y = yn
      if (total_len >= max_len) exit
   enddo
   endsubroutine integrate_branch

   pure subroutine integrate_branch_even(u, v, ext, nx, ny, dx, dy, x0, y0, sgn, ds, nmax, max_len, vmin, &
                                         has_mask, mask, has_active, active, occ, dstop, self_skip, out_x, out_y, npts)
   !< Integrate one branch with Jobard-Lefer proximity termination against `occ` and self-loop guard.
   integer(I4P),   intent(in)  :: nx, ny, nmax, self_skip
   real(R8P),      intent(in)  :: u(nx, ny), v(nx, ny), ext(4), dx, dy, x0, y0, sgn, ds, max_len, vmin, dstop
   logical,        intent(in)  :: has_mask, mask(:,:), has_active, active(:,:)
   type(occ_grid), intent(in)  :: occ
   real(R8P),      intent(out) :: out_x(:), out_y(:)
   integer(I4P),   intent(out) :: npts
   real(R8P)                   :: x, y, xn, yn, k1x, k1y, k2x, k2y, k3x, k3y, k4x, k4y, total_len, step_len, d2
   integer(I4P)                :: k, m
   logical                     :: ok, hit_self

   npts = 0_I4P
   call eval_tangent(u, v, ext, nx, ny, dx, dy, x0, y0, sgn, vmin, has_mask, mask, has_active, active, k1x, k1y, ok)
   if (.not. ok) return
   npts = 1_I4P
   out_x(1) = x0
   out_y(1) = y0
   x = x0 ; y = y0
   total_len = 0.0_R8P
   d2 = dstop * dstop

   do k = 1_I4P, nmax
      if (k > 1_I4P) then
         call eval_tangent(u, v, ext, nx, ny, dx, dy, x, y, sgn, vmin, has_mask, mask, has_active, active, k1x, k1y, ok)
         if (.not. ok) exit
      endif
      call eval_tangent(u, v, ext, nx, ny, dx, dy, x + 0.5_R8P * ds * k1x, y + 0.5_R8P * ds * k1y, sgn, vmin, &
                        has_mask, mask, has_active, active, k2x, k2y, ok)
      if (.not. ok) exit
      call eval_tangent(u, v, ext, nx, ny, dx, dy, x + 0.5_R8P * ds * k2x, y + 0.5_R8P * ds * k2y, sgn, vmin, &
                        has_mask, mask, has_active, active, k3x, k3y, ok)
      if (.not. ok) exit
      call eval_tangent(u, v, ext, nx, ny, dx, dy, x + ds * k3x, y + ds * k3y, sgn, vmin, &
                        has_mask, mask, has_active, active, k4x, k4y, ok)
      if (.not. ok) exit

      xn = x + (ds / 6.0_R8P) * (k1x + 2.0_R8P * k2x + 2.0_R8P * k3x + k4x)
      yn = y + (ds / 6.0_R8P) * (k1y + 2.0_R8P * k2y + 2.0_R8P * k3y + k4y)
      if (.not. point_allowed(0.5_R8P * (x + xn), 0.5_R8P * (y + yn), ext, nx, ny, dx, dy, &
                              has_mask, mask, has_active, active)) exit
      if (.not. point_allowed(xn, yn, ext, nx, ny, dx, dy, has_mask, mask, has_active, active)) exit
      if (occ_too_close(occ, xn, yn, dstop, -1_I4P, 0_I4P)) exit

      ! Detect closed recirculation loops against earlier points of this branch
      if (npts > self_skip) then
         hit_self = .false.
         do m = 1_I4P, npts - self_skip
            if ((xn - out_x(m))**2 + (yn - out_y(m))**2 < d2) then
               hit_self = .true.
               exit
            endif
         enddo
         if (hit_self) exit
      endif

      step_len = hypot(xn - x, yn - y)
      if (step_len <= 1.0e-15_R8P) exit
      total_len = total_len + step_len
      npts = npts + 1_I4P
      out_x(npts) = xn
      out_y(npts) = yn
      x = xn ; y = yn
      if (total_len >= max_len) exit
   enddo
   endsubroutine integrate_branch_even

   !--- Occupancy grid & dynamic buffer helpers ------------------------------------------------------------------------

   pure subroutine occ_init(occ, ext, h)
   type(occ_grid), intent(out) :: occ
   real(R8P),      intent(in)  :: ext(4), h

   occ%xmin = ext(1)
   occ%ymin = ext(3)
   occ%h = max(h, 1.0e-12_R8P)
   occ%nx = max(1_I4P, int(ceiling((ext(2) - ext(1)) / occ%h), I4P))
   occ%ny = max(1_I4P, int(ceiling((ext(4) - ext(3)) / occ%h), I4P))
   occ%n = 0_I4P
   allocate(occ%head(occ%nx, occ%ny), source=0_I4P)
   allocate(occ%px(256), occ%py(256), occ%next_pt(256), occ%line_id(256))
   endsubroutine occ_init

   pure subroutine occ_add(occ, x, y, lid)
   type(occ_grid), intent(inout) :: occ
   real(R8P),      intent(in)    :: x, y
   integer(I4P),   intent(in)    :: lid
   integer(I4P)                  :: ix, iy, cap

   ix = min(max(int(floor((x - occ%xmin) / occ%h), I4P) + 1_I4P, 1_I4P), occ%nx)
   iy = min(max(int(floor((y - occ%ymin) / occ%h), I4P) + 1_I4P, 1_I4P), occ%ny)
   if (occ%n + 1_I4P > size(occ%px, kind=I4P)) then
      cap = 2_I4P * size(occ%px, kind=I4P)
      call grow_real(occ%px, occ%n, cap)
      call grow_real(occ%py, occ%n, cap)
      call grow_int(occ%next_pt, occ%n, cap)
      call grow_int(occ%line_id, occ%n, cap)
   endif
   occ%n = occ%n + 1_I4P
   occ%px(occ%n) = x
   occ%py(occ%n) = y
   occ%line_id(occ%n) = lid
   occ%next_pt(occ%n) = occ%head(ix, iy)
   occ%head(ix, iy) = occ%n
   endsubroutine occ_add

   pure function occ_too_close(occ, x, y, d_min, skip_id, skip_from) result(hit)
   type(occ_grid), intent(in) :: occ
   real(R8P),      intent(in) :: x, y, d_min
   integer(I4P),   intent(in) :: skip_id, skip_from
   logical                    :: hit
   integer(I4P)               :: ix, iy, cx, cy, m, r
   real(R8P)                  :: d2

   hit = .false.
   if (occ%n == 0_I4P) return
   ix = min(max(int(floor((x - occ%xmin) / occ%h), I4P) + 1_I4P, 1_I4P), occ%nx)
   iy = min(max(int(floor((y - occ%ymin) / occ%h), I4P) + 1_I4P, 1_I4P), occ%ny)
   r = max(1_I4P, int(ceiling(d_min / occ%h), I4P))
   d2 = d_min * d_min
   do cy = max(1_I4P, iy - r), min(occ%ny, iy + r)
      do cx = max(1_I4P, ix - r), min(occ%nx, ix + r)
         m = occ%head(cx, cy)
         do while (m > 0_I4P)
            if (.not. (occ%line_id(m) == skip_id .and. m >= skip_from)) then
               if ((x - occ%px(m))**2 + (y - occ%py(m))**2 < d2) then
                  hit = .true.
                  return
               endif
            endif
            m = occ%next_pt(m)
         enddo
      enddo
   enddo
   endfunction occ_too_close

   pure subroutine enqueue_seed(qx, qy, q_tail, q_cap, x, y)
   real(R8P), allocatable, intent(inout) :: qx(:), qy(:)
   integer(I4P),           intent(inout) :: q_tail, q_cap
   real(R8P),              intent(in)    :: x, y

   if (q_tail + 1_I4P > q_cap) then
      q_cap = 2_I4P * q_cap
      call grow_real(qx, q_tail, q_cap)
      call grow_real(qy, q_tail, q_cap)
   endif
   q_tail = q_tail + 1_I4P
   qx(q_tail) = x
   qy(q_tail) = y
   endsubroutine enqueue_seed

   pure subroutine grow_real(a, used, cap)
   real(R8P), allocatable, intent(inout) :: a(:)
   integer(I4P),           intent(in)    :: used, cap
   real(R8P), allocatable                :: tmp(:)

   allocate(tmp(cap))
   if (used > 0_I4P) tmp(1:used) = a(1:used)
   call move_alloc(tmp, a)
   endsubroutine grow_real

   pure subroutine grow_int(a, used, cap)
   integer(I4P), allocatable, intent(inout) :: a(:)
   integer(I4P),              intent(in)    :: used, cap
   integer(I4P), allocatable                :: tmp(:)

   allocate(tmp(cap))
   if (used > 0_I4P) tmp(1:used) = a(1:used)
   call move_alloc(tmp, a)
   endsubroutine grow_int

   !--- 3D RK4 Streamlines and Bishop-Frame Streamtubes ----------------------------------------------------------------

   pure subroutine clear_3d(self)
   !< Reset 3D streamline storage.
   class(streamline3d_set), intent(inout) :: self !< Collection.

   if (allocated(self%p)) deallocate(self%p)
   if (allocated(self%s)) deallocate(self%s)
   if (allocated(self%starts)) deallocate(self%starts)
   if (allocated(self%lengths)) deallocate(self%lengths)
   self%count = 0_I4P
   self%npts = 0_I4P
   endsubroutine clear_3d

   pure subroutine append_line_3d(self, lp, ls)
   !< Append a 3D streamline `lp(3, n)` with per-point scalar `ls(n)`.
   class(streamline3d_set), intent(inout) :: self    !< Collection.
   real(R8P),               intent(in)    :: lp(:,:) !< Points `(3, n)`.
   real(R8P),               intent(in)    :: ls(:)   !< Scalars `(n)`.
   integer(I4P)                           :: n, need, cap, start_idx !< Sizes.
   real(R8P)                              :: nan_v   !< Quiet NaN.
   real(R8P), allocatable                 :: gp(:,:) !< Growth scratch.

   n = min(size(lp, 2, kind=I4P), size(ls, kind=I4P))
   if (n < 2_I4P) return
   nan_v = ieee_value(1.0_R8P, ieee_quiet_nan)

   need = self%npts + n + merge(1_I4P, 0_I4P, self%count > 0_I4P)
   if (.not. allocated(self%p)) then
      cap = max(256_I4P, need)
      allocate(self%p(3, cap), self%s(cap))
   elseif (need > size(self%s, kind=I4P)) then
      cap = max(2_I4P * size(self%s, kind=I4P), need)
      allocate(gp(3, cap))
      if (self%npts > 0_I4P) gp(:, 1:self%npts) = self%p(:, 1:self%npts)
      call move_alloc(gp, self%p)
      call grow_real(self%s, self%npts, cap)
   endif

   if (self%count > 0_I4P) then
      self%npts = self%npts + 1_I4P
      self%p(:, self%npts) = nan_v
      self%s(self%npts) = nan_v
   endif
   start_idx = self%npts + 1_I4P
   self%p(:, start_idx:start_idx + n - 1_I4P) = lp(:, 1:n)
   self%s(start_idx:start_idx + n - 1_I4P) = ls(1:n)
   self%npts = self%npts + n

   if (.not. allocated(self%starts)) then
      allocate(self%starts(32), self%lengths(32))
   elseif (self%count + 1_I4P > size(self%starts, kind=I4P)) then
      cap = 2_I4P * size(self%starts, kind=I4P)
      call grow_int(self%starts, self%count, cap)
      call grow_int(self%lengths, self%count, cap)
   endif
   self%count = self%count + 1_I4P
   self%starts(self%count) = start_idx
   self%lengths(self%count) = n
   endsubroutine append_line_3d

   pure subroutine trim_arrays_3d(self)
   !< Trim internal 3D streamline arrays to exact used length.
   class(streamline3d_set), intent(inout) :: self !< Collection.
   real(R8P),    allocatable              :: rp(:,:), rs(:)
   integer(I4P), allocatable              :: st(:), ln(:)

   if (self%npts == 0_I4P) then
      call self%clear()
      allocate(self%p(3, 0), self%s(0), self%starts(0), self%lengths(0))
      return
   endif
   allocate(rp(3, self%npts), rs(self%npts))
   rp = self%p(:, 1:self%npts)
   rs = self%s(1:self%npts)
   call move_alloc(rp, self%p)
   call move_alloc(rs, self%s)
   allocate(st(self%count), ln(self%count))
   st = self%starts(1:self%count)
   ln = self%lengths(1:self%count)
   call move_alloc(st, self%starts)
   call move_alloc(ln, self%lengths)
   endsubroutine trim_arrays_3d

   pure function length_3d(self, idx) result(arc)
   !< Euclidean polyline arc length of 3D streamline `idx`.
   class(streamline3d_set), intent(in) :: self !< Collection.
   integer(I4P),            intent(in) :: idx  !< 1-based streamline index.
   real(R8P)                           :: arc  !< Arc length.
   integer(I4P)                        :: i0, n, k !< Indices.
   real(R8P)                           :: d(3) !< Segment vector.

   arc = 0.0_R8P
   if (idx < 1_I4P .or. idx > self%count) return
   i0 = self%starts(idx)
   n = self%lengths(idx)
   do k = i0, i0 + n - 2_I4P
      d = self%p(:, k + 1_I4P) - self%p(:, k)
      arc = arc + sqrt(dot_product(d, d))
   enddo
   endfunction length_3d

   subroutine trace_streamlines_3d(u, v, w, lo, spacing, seeds, lines, direction, step, max_steps, max_length, &
                                   min_speed, mask, append)
   !< Integrate 3D streamlines from `seeds(3, :)` using normalized arc-length RK4 on a uniform 3D velocity grid.
   !< Cell `(1, 1, 1)` sits at `lo + 0.5 * spacing` (matching `mesh_block` / `volume_object` conventions).
   real(R8P),               intent(in)           :: u(:,:,:), v(:,:,:), w(:,:,:) !< Velocity `(nx, ny, nz)`.
   real(R8P),               intent(in)           :: lo(3)        !< Low corner of domain.
   real(R8P),               intent(in)           :: spacing(3)   !< Cell spacing `(dx, dy, dz)`.
   real(R8P),               intent(in)           :: seeds(:,:)   !< Seed positions `(3, n_seeds)`.
   type(streamline3d_set),  intent(inout)        :: lines        !< Output 3D streamlines.
   character(len=*),        intent(in), optional :: direction    !< `'forward'` (default), `'backward'`, or `'both'`.
   real(R8P),               intent(in), optional :: step         !< RK4 arc-length step (default `0.25 * minval(spacing)`).
   integer(I4P),            intent(in), optional :: max_steps    !< Max RK4 steps per branch (default 4000).
   real(R8P),               intent(in), optional :: max_length   !< Max arc-length per branch (default `4*diag`).
   real(R8P),               intent(in), optional :: min_speed    !< Stagnation threshold (default `1e-12`).
   logical,                 intent(in), optional :: mask(:,:,:)  !< Solid mask `.true.` inside solid `(nx, ny, nz)`.
   logical,                 intent(in), optional :: append       !< Append to `lines` (default `.false.`).
   integer(I4P)                                  :: nx, ny, nz, nmax, s, dir_mode, nf, nb, nt !< Counts.
   real(R8P)                                     :: hi(3), ds, max_len, vmin, diag !< Bounds & params.
   real(R8P), allocatable                        :: fp(:,:), fs(:), bp(:,:), bs(:), cp(:,:), cs(:) !< Branches.
   logical                                       :: do_append, has_mask !< Flags.

   do_append = .false.
   if (present(append)) do_append = append
   if (.not. do_append) call lines%clear()

   nx = size(u, 1, kind=I4P) ; ny = size(u, 2, kind=I4P) ; nz = size(u, 3, kind=I4P)
   if (nx < 2_I4P .or. ny < 2_I4P .or. nz < 2_I4P .or. any(spacing <= 0.0_R8P)) then
      call lines%trim_arrays()
      return
   endif
   hi = lo + real([nx, ny, nz], R8P) * spacing
   diag = sqrt(sum((hi - lo)**2))
   ds = 0.25_R8P * minval(spacing)
   if (present(step)) ds = max(step, 1.0e-9_R8P * diag)
   nmax = 4000_I4P
   if (present(max_steps)) nmax = max(max_steps, 1_I4P)
   max_len = 4.0_R8P * diag
   if (present(max_length)) max_len = max(max_length, ds)
   vmin = 1.0e-12_R8P
   if (present(min_speed)) vmin = max(min_speed, 0.0_R8P)

   dir_mode = 1_I4P
   if (present(direction)) then
      select case (trim(adjustl(direction)))
      case ('backward', 'back', 'BACKWARD') ; dir_mode = -1_I4P
      case ('both', 'BOTH')                 ; dir_mode = 0_I4P
      case default                          ; dir_mode = 1_I4P
      endselect
   endif
   has_mask = present(mask)

   allocate(fp(3, nmax + 1_I4P), fs(nmax + 1_I4P))
   allocate(bp(3, nmax + 1_I4P), bs(nmax + 1_I4P))
   allocate(cp(3, 2_I4P * nmax + 2_I4P), cs(2_I4P * nmax + 2_I4P))

   do s = 1_I4P, size(seeds, 2, kind=I4P)
      if (dir_mode == 1_I4P) then
         call integrate_3d_grid(u, v, w, lo, hi, spacing, seeds(:, s), 1.0_R8P, ds, nmax, max_len, vmin, &
                                has_mask, mask, fp, fs, nf)
         if (nf >= 2_I4P) call lines%append_line(fp(:, 1:nf), fs(1:nf))
      elseif (dir_mode == -1_I4P) then
         call integrate_3d_grid(u, v, w, lo, hi, spacing, seeds(:, s), -1.0_R8P, ds, nmax, max_len, vmin, &
                                has_mask, mask, bp, bs, nb)
         if (nb >= 2_I4P) call lines%append_line(bp(:, nb:1:-1), bs(nb:1:-1))
      else
         call integrate_3d_grid(u, v, w, lo, hi, spacing, seeds(:, s), -1.0_R8P, ds, nmax, max_len, vmin, &
                                has_mask, mask, bp, bs, nb)
         call integrate_3d_grid(u, v, w, lo, hi, spacing, seeds(:, s), 1.0_R8P, ds, nmax, max_len, vmin, &
                                has_mask, mask, fp, fs, nf)
         nt = 0_I4P
         if (nb >= 1_I4P) then
            cp(:, 1:nb) = bp(:, nb:1:-1)
            cs(1:nb) = bs(nb:1:-1)
            nt = nb
         endif
         if (nf >= 2_I4P) then
            if (nt > 0_I4P) then
               cp(:, nt + 1_I4P:nt + nf - 1_I4P) = fp(:, 2:nf)
               cs(nt + 1_I4P:nt + nf - 1_I4P) = fs(2:nf)
               nt = nt + nf - 1_I4P
            else
               cp(:, 1:nf) = fp(:, 1:nf)
               cs(1:nf) = fs(1:nf)
               nt = nf
            endif
         endif
         if (nt >= 2_I4P) call lines%append_line(cp(:, 1:nt), cs(1:nt))
      endif
   enddo
   call lines%trim_arrays()
   endsubroutine trace_streamlines_3d

   subroutine integrate_3d_grid(u, v, w, lo, hi, sp, seed, sgn, ds, nmax, max_len, vmin, has_mask, mask, op, os, nout)
   !< Integrate one 3D RK4 branch on a uniform velocity grid.
   real(R8P),    intent(in)           :: u(:,:,:), v(:,:,:), w(:,:,:)
   real(R8P),    intent(in)           :: lo(3), hi(3), sp(3), seed(3), sgn, ds, max_len, vmin
   integer(I4P), intent(in)           :: nmax
   logical,      intent(in)           :: has_mask
   logical,      intent(in), optional :: mask(:,:,:)
   real(R8P),    intent(out)          :: op(:,:), os(:)
   integer(I4P), intent(out)          :: nout
   real(R8P)                          :: p(3), p1(3), p2(3), p3(3), pn(3), k1(3), k2(3), k3(3), k4(3), step_v(3)
   real(R8P)                          :: spd, arc, step_len, rem
   integer(I4P)                       :: it
   logical                            :: ok

   nout = 0_I4P
   p = seed
   call sample_vel_3d_grid(u, v, w, lo, hi, sp, has_mask, mask, p, k1, spd, ok)
   if (.not. ok .or. spd <= vmin) return
   nout = 1_I4P
   op(:, 1) = p
   os(1) = spd
   arc = 0.0_R8P

   do it = 1_I4P, nmax
      rem = max_len - arc
      if (rem <= 1.0e-12_R8P * ds) exit
      step_len = min(ds, rem)
      call sample_vel_3d_grid(u, v, w, lo, hi, sp, has_mask, mask, p, k1, spd, ok)
      if (.not. ok .or. spd <= vmin) exit
      k1 = sgn * k1 / spd

      p1 = p + 0.5_R8P * step_len * k1
      call sample_vel_3d_grid(u, v, w, lo, hi, sp, has_mask, mask, p1, k2, spd, ok)
      if (.not. ok .or. spd <= vmin) exit
      k2 = sgn * k2 / spd

      p2 = p + 0.5_R8P * step_len * k2
      call sample_vel_3d_grid(u, v, w, lo, hi, sp, has_mask, mask, p2, k3, spd, ok)
      if (.not. ok .or. spd <= vmin) exit
      k3 = sgn * k3 / spd

      p3 = p + step_len * k3
      call sample_vel_3d_grid(u, v, w, lo, hi, sp, has_mask, mask, p3, k4, spd, ok)
      if (.not. ok .or. spd <= vmin) exit
      k4 = sgn * k4 / spd

      step_v = (step_len / 6.0_R8P) * (k1 + 2.0_R8P * k2 + 2.0_R8P * k3 + k4)
      pn = p + step_v
      call sample_vel_3d_grid(u, v, w, lo, hi, sp, has_mask, mask, pn, k1, spd, ok)
      if (.not. ok) exit
      p = pn
      arc = arc + sqrt(dot_product(step_v, step_v))
      nout = nout + 1_I4P
      op(:, nout) = p
      os(nout) = spd
      if (spd <= vmin) exit
   enddo
   endsubroutine integrate_3d_grid

   pure subroutine sample_vel_3d_grid(u, v, w, lo, hi, sp, has_mask, mask, p, vel, spd, ok)
   !< Trilinear velocity sample at 3D point `p`, checking domain bounds and optional solid mask.
   real(R8P),    intent(in)           :: u(:,:,:), v(:,:,:), w(:,:,:)
   real(R8P),    intent(in)           :: lo(3), hi(3), sp(3), p(3)
   logical,      intent(in)           :: has_mask
   logical,      intent(in), optional :: mask(:,:,:)
   real(R8P),    intent(out)          :: vel(3), spd
   logical,      intent(out)          :: ok
   integer(I4P)                       :: nx, ny, nz, i0, j0, k0, i1, j1, k1, ic, jc, kc
   real(R8P)                          :: fx, fy, fz, tx, ty, tz

   ok = .false.
   vel = 0.0_R8P
   spd = 0.0_R8P
   if (any(.not. ieee_is_finite(p)) .or. any(p < lo) .or. any(p > hi)) return
   nx = size(u, 1, kind=I4P) ; ny = size(u, 2, kind=I4P) ; nz = size(u, 3, kind=I4P)
   fx = (p(1) - lo(1)) / sp(1) + 0.5_R8P
   fy = (p(2) - lo(2)) / sp(2) + 0.5_R8P
   fz = (p(3) - lo(3)) / sp(3) + 0.5_R8P
   if (has_mask .and. present(mask)) then
      ic = min(max(int(floor((p(1) - lo(1)) / sp(1)), I4P) + 1_I4P, 1_I4P), nx)
      jc = min(max(int(floor((p(2) - lo(2)) / sp(2)), I4P) + 1_I4P, 1_I4P), ny)
      kc = min(max(int(floor((p(3) - lo(3)) / sp(3)), I4P) + 1_I4P, 1_I4P), nz)
      if (mask(ic, jc, kc)) return
   endif
   i0 = min(max(int(floor(fx), I4P), 1_I4P), nx) ; i1 = min(i0 + 1_I4P, nx) ; tx = min(max(fx - real(i0, R8P), 0.0_R8P), 1.0_R8P)
   j0 = min(max(int(floor(fy), I4P), 1_I4P), ny) ; j1 = min(j0 + 1_I4P, ny) ; ty = min(max(fy - real(j0, R8P), 0.0_R8P), 1.0_R8P)
   k0 = min(max(int(floor(fz), I4P), 1_I4P), nz) ; k1 = min(k0 + 1_I4P, nz) ; tz = min(max(fz - real(k0, R8P), 0.0_R8P), 1.0_R8P)

   vel(1) = trilin(u, i0, j0, k0, i1, j1, k1, tx, ty, tz)
   vel(2) = trilin(v, i0, j0, k0, i1, j1, k1, tx, ty, tz)
   vel(3) = trilin(w, i0, j0, k0, i1, j1, k1, tx, ty, tz)
   if (any(.not. ieee_is_finite(vel))) return
   spd = sqrt(dot_product(vel, vel))
   ok = .true.
   endsubroutine sample_vel_3d_grid

   pure function trilin(a, i0, j0, k0, i1, j1, k1, tx, ty, tz) result(val)
   !< Trilinear interpolation on a 3D array.
   real(R8P),    intent(in) :: a(:,:,:)
   integer(I4P), intent(in) :: i0, j0, k0, i1, j1, k1
   real(R8P),    intent(in) :: tx, ty, tz
   real(R8P)                :: val, c00, c10, c01, c11, c0, c1

   c00 = (1.0_R8P - tx) * a(i0, j0, k0) + tx * a(i1, j0, k0)
   c10 = (1.0_R8P - tx) * a(i0, j1, k0) + tx * a(i1, j1, k0)
   c01 = (1.0_R8P - tx) * a(i0, j0, k1) + tx * a(i1, j0, k1)
   c11 = (1.0_R8P - tx) * a(i0, j1, k1) + tx * a(i1, j1, k1)
   c0 = (1.0_R8P - ty) * c00 + ty * c10
   c1 = (1.0_R8P - ty) * c01 + ty * c11
   val = (1.0_R8P - tz) * c0 + tz * c1
   endfunction trilin

   subroutine mesh_streamlines_3d(mesh, u_expr, v_expr, w_expr, seeds, lines, iostat, iomsg, direction, step, &
                                  max_steps, max_length, min_speed, body, body_skin)
   !< Integrate 3D RK4 streamlines directly across all blocks of a 3D AMR `mesh_object`.
   type(mesh_object),             intent(in)           :: mesh           !< 3D AMR mesh.
   character(len=*),              intent(in)           :: u_expr, v_expr, w_expr !< Velocity field expressions.
   real(R8P),                     intent(in)           :: seeds(:,:)     !< Seed points `(3, n_seeds)`.
   type(streamline3d_set),        intent(out)          :: lines          !< Output 3D streamlines.
   integer(I4P),                  intent(out)          :: iostat         !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg          !< Error message.
   character(len=*),              intent(in), optional :: direction      !< `'forward'`, `'backward'`, `'both'`.
   real(R8P),                     intent(in), optional :: step           !< RK4 arc-length step.
   integer(I4P),                  intent(in), optional :: max_steps      !< Max steps per branch.
   real(R8P),                     intent(in), optional :: max_length     !< Max arc length per branch.
   real(R8P),                     intent(in), optional :: min_speed      !< Stagnation threshold.
   type(surface_object),          intent(in), optional :: body           !< Optional solid STL body for masking.
   real(R8P),                     intent(in), optional :: body_skin      !< Body clearance (default 0).
   type :: blk_vel
      real(R8P), allocatable :: u(:,:,:), v(:,:,:), w(:,:,:)
      integer(I4P)           :: layers(2,3) = 0_I4P
   endtype blk_vel
   type(field_expression)        :: fu, fv, fw
   type(blk_vel), allocatable    :: bvel(:)
   integer(I4P)                  :: nb, b, n(3), win(2,3), nmax, s, dir_mode, nf, nbk, nt
   real(R8P)                     :: lo(3), hi(3), min_sp, diag, ds, max_len, vmin, skin
   real(R8P), allocatable        :: fp(:,:), fs(:), bp(:,:), bs(:), cp(:,:), cs(:)
   logical                       :: has_body

   iostat = 0_I4P
   iomsg = ''
   call lines%clear()
   if (.not. allocated(mesh%blocks)) then
      iostat = 1_I4P ; iomsg = 'mesh_streamlines_3d: mesh has no blocks' ; return
   endif
   nb = size(mesh%blocks, kind=I4P)
   if (nb < 1_I4P) then
      iostat = 1_I4P ; iomsg = 'mesh_streamlines_3d: mesh has no blocks' ; return
   endif

   call fu%compile(u_expr, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call fv%compile(v_expr, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call fw%compile(w_expr, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return

   allocate(bvel(nb))
   min_sp = huge(1.0_R8P)
   do b = 1_I4P, nb
      n = mesh%blocks(b)%stored()
      win(1, :) = 1_I4P ; win(2, :) = n
      min_sp = min(min_sp, minval(mesh%blocks(b)%spacing))
      call fu%on_block(mesh, b, win, bvel(b)%u, bvel(b)%layers, iostat, iomsg) ; if (iostat /= 0_I4P) return
      call fv%on_block(mesh, b, win, bvel(b)%v, bvel(b)%layers, iostat, iomsg) ; if (iostat /= 0_I4P) return
      call fw%on_block(mesh, b, win, bvel(b)%w, bvel(b)%layers, iostat, iomsg) ; if (iostat /= 0_I4P) return
   enddo

   call mesh%bounds(lo, hi)
   diag = sqrt(sum((hi - lo)**2))
   ds = 0.25_R8P * min_sp ; if (present(step)) ds = max(step, 1.0e-9_R8P * diag)
   nmax = 4000_I4P ; if (present(max_steps)) nmax = max(max_steps, 1_I4P)
   max_len = 4.0_R8P * diag ; if (present(max_length)) max_len = max(max_length, ds)
   vmin = 1.0e-12_R8P ; if (present(min_speed)) vmin = max(min_speed, 0.0_R8P)
   has_body = present(body)
   skin = 0.0_R8P ; if (present(body_skin)) skin = max(body_skin, 0.0_R8P)
   dir_mode = 1_I4P
   if (present(direction)) then
      select case (trim(adjustl(direction)))
      case ('backward', 'back', 'BACKWARD') ; dir_mode = -1_I4P
      case ('both', 'BOTH')                 ; dir_mode = 0_I4P
      case default                          ; dir_mode = 1_I4P
      endselect
   endif

   allocate(fp(3, nmax + 1_I4P), fs(nmax + 1_I4P))
   allocate(bp(3, nmax + 1_I4P), bs(nmax + 1_I4P))
   allocate(cp(3, 2_I4P * nmax + 2_I4P), cs(2_I4P * nmax + 2_I4P))

   do s = 1_I4P, size(seeds, 2, kind=I4P)
      if (dir_mode == 1_I4P) then
         call integrate_mesh_branch(1.0_R8P, seeds(:, s), fp, fs, nf)
         if (nf >= 2_I4P) call lines%append_line(fp(:, 1:nf), fs(1:nf))
      elseif (dir_mode == -1_I4P) then
         call integrate_mesh_branch(-1.0_R8P, seeds(:, s), bp, bs, nbk)
         if (nbk >= 2_I4P) call lines%append_line(bp(:, nbk:1:-1), bs(nbk:1:-1))
      else
         call integrate_mesh_branch(-1.0_R8P, seeds(:, s), bp, bs, nbk)
         call integrate_mesh_branch(1.0_R8P, seeds(:, s), fp, fs, nf)
         nt = 0_I4P
         if (nbk >= 1_I4P) then
            cp(:, 1:nbk) = bp(:, nbk:1:-1) ; cs(1:nbk) = bs(nbk:1:-1) ; nt = nbk
         endif
         if (nf >= 2_I4P) then
            if (nt > 0_I4P) then
               cp(:, nt + 1_I4P:nt + nf - 1_I4P) = fp(:, 2:nf) ; cs(nt + 1_I4P:nt + nf - 1_I4P) = fs(2:nf)
               nt = nt + nf - 1_I4P
            else
               cp(:, 1:nf) = fp(:, 1:nf) ; cs(1:nf) = fs(1:nf) ; nt = nf
            endif
         endif
         if (nt >= 2_I4P) call lines%append_line(cp(:, 1:nt), cs(1:nt))
      endif
   enddo
   call lines%trim_arrays()
   contains
      subroutine sample_mesh_vel(p, vel, spd, ok)
      real(R8P), intent(in)  :: p(3)
      real(R8P), intent(out) :: vel(3), spd
      logical,   intent(out) :: ok
      integer(I4P)           :: ib, a, c(3), o(3)
      real(R8P)              :: t(3), tol(3)

      ok = .false. ; vel = 0.0_R8P ; spd = 0.0_R8P
      if (any(.not. ieee_is_finite(p)) .or. any(p < lo) .or. any(p > hi)) return
      if (has_body) then
         if (all(p >= body%lo - skin) .and. all(p <= body%hi + skin)) then
            if (body%signed_distance(p) <= skin) return
         endif
      endif
      do ib = 1_I4P, nb
         tol = 1.0e-9_R8P * mesh%blocks(ib)%spacing
         if (any(p < mesh%blocks(ib)%lo - tol) .or. any(p > mesh%blocks(ib)%hi + tol)) cycle
         do a = 1_I4P, 3_I4P
            call find_cell(mesh%blocks(ib), a, p(a), min(bvel(ib)%layers(:, a), 1_I4P), c(a), o(a), t(a))
         enddo
         vel(1) = trilin(bvel(ib)%u, c(1), c(2), c(3), o(1), o(2), o(3), t(1), t(2), t(3))
         vel(2) = trilin(bvel(ib)%v, c(1), c(2), c(3), o(1), o(2), o(3), t(1), t(2), t(3))
         vel(3) = trilin(bvel(ib)%w, c(1), c(2), c(3), o(1), o(2), o(3), t(1), t(2), t(3))
         if (any(.not. ieee_is_finite(vel))) return
         spd = sqrt(dot_product(vel, vel))
         ok = .true.
         return
      enddo
      endsubroutine sample_mesh_vel

      subroutine integrate_mesh_branch(sgn, seed, op, os, nout)
      real(R8P),    intent(in)  :: sgn, seed(3)
      real(R8P),    intent(out) :: op(:,:), os(:)
      integer(I4P), intent(out) :: nout
      real(R8P)                 :: p(3), k1(3), k2(3), k3(3), k4(3), step_v(3), pn(3), spd, arc, step_len, rem
      integer(I4P)              :: it
      logical                   :: ok

      nout = 0_I4P ; p = seed
      call sample_mesh_vel(p, k1, spd, ok)
      if (.not. ok .or. spd <= vmin) return
      nout = 1_I4P ; op(:, 1) = p ; os(1) = spd ; arc = 0.0_R8P
      do it = 1_I4P, nmax
         rem = max_len - arc
         if (rem <= 1.0e-12_R8P * ds) exit
         step_len = min(ds, rem)
         call sample_mesh_vel(p, k1, spd, ok) ; if (.not. ok .or. spd <= vmin) exit ; k1 = sgn * k1 / spd
         call sample_mesh_vel(p + 0.5_R8P * step_len * k1, k2, spd, ok) ; if (.not. ok .or. spd <= vmin) exit ; k2 = sgn * k2 / spd
         call sample_mesh_vel(p + 0.5_R8P * step_len * k2, k3, spd, ok) ; if (.not. ok .or. spd <= vmin) exit ; k3 = sgn * k3 / spd
         call sample_mesh_vel(p + step_len * k3, k4, spd, ok) ; if (.not. ok .or. spd <= vmin) exit ; k4 = sgn * k4 / spd
         step_v = (step_len / 6.0_R8P) * (k1 + 2.0_R8P * k2 + 2.0_R8P * k3 + k4)
         pn = p + step_v
         call sample_mesh_vel(pn, k1, spd, ok) ; if (.not. ok) exit
         p = pn ; arc = arc + sqrt(dot_product(step_v, step_v))
         nout = nout + 1_I4P ; op(:, nout) = p ; os(nout) = spd
         if (spd <= vmin) exit
      enddo
      endsubroutine integrate_mesh_branch
   endsubroutine mesh_streamlines_3d

   subroutine streamlines_to_tubes(lines, radius, tube_mesh, n_sides, scalar_name)
   !< Convert 3D streamlines `lines` into smooth Bishop-frame tubular `isosurface_object` meshes with unit normals.
   type(streamline3d_set),  intent(in)           :: lines       !< Input 3D streamlines.
   real(R8P),               intent(in)           :: radius      !< Tube radius (> 0).
   type(isosurface_object), intent(out)          :: tube_mesh   !< Output indexed triangle mesh.
   integer(I4P),            intent(in), optional :: n_sides     !< Polygonal cross-section sides (default 12).
   character(len=*),        intent(in), optional :: scalar_name !< Scalar array name (default `'speed'`).
   real(R8P),    parameter                       :: TWO_PI = 2.0_R8P * acos(-1.0_R8P)
   integer(I4P)                                  :: ns, il, i0, np, k, s, s_next, nv_tot, nt_tot, iv, it, r0, r1
   real(R8P),    allocatable                     :: verts(:,:), norms(:,:), scals(:), ct(:), st(:)
   integer(I4P), allocatable                     :: tris(:,:)
   real(R8P)                                     :: t_prev(3), t_cur(3), n_vec(3), b_vec(3), axis(3), dir(3)
   real(R8P)                                     :: nrm, cos_a, sin_a, ang, rad
   character(len=:), allocatable                 :: sname

   call tube_mesh%free()
   if (lines%count < 1_I4P .or. radius <= 0.0_R8P) return
   ns = 12_I4P ; if (present(n_sides)) ns = max(n_sides, 3_I4P)
   rad = radius
   sname = 'speed' ; if (present(scalar_name)) then
      if (len_trim(scalar_name) > 0) sname = trim(scalar_name)
   endif

   nv_tot = 0_I4P
   nt_tot = 0_I4P
   do il = 1_I4P, lines%count
      np = lines%lengths(il)
      if (np < 2_I4P) cycle
      nv_tot = nv_tot + np * ns
      nt_tot = nt_tot + (np - 1_I4P) * 2_I4P * ns
   enddo
   if (nv_tot < 1_I4P .or. nt_tot < 1_I4P) return

   allocate(verts(3, nv_tot), norms(3, nv_tot), scals(nv_tot), tris(3, nt_tot), ct(ns), st(ns))
   do s = 1_I4P, ns
      ang = TWO_PI * real(s - 1_I4P, R8P) / real(ns, R8P)
      ct(s) = cos(ang)
      st(s) = sin(ang)
   enddo

   iv = 0_I4P
   it = 0_I4P
   do il = 1_I4P, lines%count
      np = lines%lengths(il)
      if (np < 2_I4P) cycle
      i0 = lines%starts(il)
      ! Initial tangent & orthonormal Bishop frame (t_prev, n_vec, b_vec)
      t_prev = lines%p(:, i0 + 1_I4P) - lines%p(:, i0)
      nrm = sqrt(dot_product(t_prev, t_prev))
      if (nrm > 1.0e-30_R8P) then
         t_prev = t_prev / nrm
      else
         t_prev = [1.0_R8P, 0.0_R8P, 0.0_R8P]
      endif
      if (abs(t_prev(1)) < 0.9_R8P) then
         n_vec = [1.0_R8P, 0.0_R8P, 0.0_R8P] - t_prev(1) * t_prev
      else
         n_vec = [0.0_R8P, 1.0_R8P, 0.0_R8P] - t_prev(2) * t_prev
      endif
      n_vec = n_vec / max(sqrt(dot_product(n_vec, n_vec)), 1.0e-30_R8P)
      b_vec = [t_prev(2)*n_vec(3) - t_prev(3)*n_vec(2), &
               t_prev(3)*n_vec(1) - t_prev(1)*n_vec(3), &
               t_prev(1)*n_vec(2) - t_prev(2)*n_vec(1)]

      do k = 1_I4P, np
         if (k == 1_I4P) then
            t_cur = t_prev
         elseif (k == np) then
            t_cur = lines%p(:, i0 + np - 1_I4P) - lines%p(:, i0 + np - 2_I4P)
         else
            t_cur = lines%p(:, i0 + k) - lines%p(:, i0 + k - 2_I4P)
         endif
         nrm = sqrt(dot_product(t_cur, t_cur))
         if (nrm > 1.0e-30_R8P) then
            t_cur = t_cur / nrm
         else
            t_cur = t_prev
         endif
         ! Parallel-transport n_vec from t_prev to t_cur via minimal Rodrigues rotation
         axis = [t_prev(2)*t_cur(3) - t_prev(3)*t_cur(2), &
                 t_prev(3)*t_cur(1) - t_prev(1)*t_cur(3), &
                 t_prev(1)*t_cur(2) - t_prev(2)*t_cur(1)]
         sin_a = sqrt(dot_product(axis, axis))
         cos_a = min(1.0_R8P, max(-1.0_R8P, dot_product(t_prev, t_cur)))
         if (sin_a > 1.0e-12_R8P) then
            axis = axis / sin_a
            n_vec = n_vec * cos_a + &
                    [axis(2)*n_vec(3) - axis(3)*n_vec(2), &
                     axis(3)*n_vec(1) - axis(1)*n_vec(3), &
                     axis(1)*n_vec(2) - axis(2)*n_vec(1)] * sin_a + &
                    axis * dot_product(axis, n_vec) * (1.0_R8P - cos_a)
         endif
         ! Re-orthogonalize against t_cur
         n_vec = n_vec - dot_product(n_vec, t_cur) * t_cur
         n_vec = n_vec / max(sqrt(dot_product(n_vec, n_vec)), 1.0e-30_R8P)
         b_vec = [t_cur(2)*n_vec(3) - t_cur(3)*n_vec(2), &
                  t_cur(3)*n_vec(1) - t_cur(1)*n_vec(3), &
                  t_cur(1)*n_vec(2) - t_cur(2)*n_vec(1)]
         t_prev = t_cur

         r1 = iv
         do s = 1_I4P, ns
            iv = iv + 1_I4P
            dir = ct(s) * n_vec + st(s) * b_vec
            norms(:, iv) = dir
            verts(:, iv) = lines%p(:, i0 + k - 1_I4P) + rad * dir
            scals(iv) = lines%s(i0 + k - 1_I4P)
         enddo

         if (k > 1_I4P) then
            r0 = r1 - ns
            do s = 1_I4P, ns
               s_next = mod(s, ns) + 1_I4P
               it = it + 1_I4P
               tris(:, it) = [r0 + s, r1 + s, r1 + s_next]
               it = it + 1_I4P
               tris(:, it) = [r0 + s, r1 + s_next, r0 + s_next]
            enddo
         endif
      enddo
   enddo

   call tube_mesh%set_mesh(verts(:, 1:iv), tris(:, 1:it), normals=norms(:, 1:iv), scalars=scals(1:iv), scalar_name=sname)
   endsubroutine streamlines_to_tubes

   subroutine trace_unstructured_streamlines(mesh, u_expr, v_expr, seeds, lines, iostat, iomsg, direction, step, &
                                             max_steps, max_length, min_speed, append)
   !< Integrate 2D streamlines directly on a 2D `unstructured_mesh_object` using BVH-accelerated arc-length RK4.
   type(unstructured_mesh_object), intent(in)           :: mesh           !< 2D unstructured mesh.
   character(len=*),               intent(in)           :: u_expr, v_expr !< Velocity expressions.
   real(R8P),                      intent(in)           :: seeds(:,:)     !< Seed positions `(2, n_seeds)`.
   type(streamline_set),           intent(inout)        :: lines          !< Output 2D streamlines.
   integer(I4P),                   intent(out)          :: iostat         !< 0 on success.
   character(len=:), allocatable,  intent(out)          :: iomsg          !< Error message.
   character(len=*),               intent(in), optional :: direction      !< `'forward'`, `'backward'`, or `'both'`.
   real(R8P),                      intent(in), optional :: step           !< RK4 arc-length step.
   integer(I4P),                   intent(in), optional :: max_steps      !< Max steps per branch (default 4000).
   real(R8P),                      intent(in), optional :: max_length     !< Max arc length per branch.
   real(R8P),                      intent(in), optional :: min_speed      !< Stagnation threshold (default 1e-12).
   logical,                        intent(in), optional :: append         !< Append to `lines` (default `.false.`).
   real(R8P), allocatable                               :: uvals(:), vvals(:), fx(:), fy(:), bx(:), by(:), cx(:), cy(:)
   real(R8P)                                            :: lo(3), hi(3), diag, ds, max_len, vmin
   integer(I4P)                                         :: nmax, s, dir_mode, nf, nb, nt
   logical                                              :: do_append

   iostat = 0_I4P
   iomsg = ''
   do_append = .false.
   if (present(append)) do_append = append
   if (.not. do_append) call lines%clear()

   if (mesh%n_cells < 1_I4P) then
      iostat = 1_I4P ; iomsg = 'trace_unstructured_streamlines: mesh is empty' ; return
   endif
   if (.not. mesh%is_2d) then
      iostat = 1_I4P ; iomsg = 'trace_unstructured_streamlines: requires a 2D unstructured mesh' ; return
   endif

   call eval_unstructured_field(mesh, u_expr, uvals, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call eval_unstructured_field(mesh, v_expr, vvals, iostat, iomsg) ; if (iostat /= 0_I4P) return

   call mesh%bounds(lo, hi)
   diag = hypot(hi(1) - lo(1), hi(2) - lo(2))
   ds = diag / max(4.0_R8P * sqrt(real(mesh%n_cells, R8P)), 64.0_R8P)
   if (present(step)) then
      if (step > 0.0_R8P) ds = step
   endif
   nmax = 4000_I4P ; if (present(max_steps)) nmax = max(max_steps, 1_I4P)
   max_len = 4.0_R8P * diag ; if (present(max_length)) max_len = max(max_length, ds)
   vmin = 1.0e-12_R8P ; if (present(min_speed)) vmin = max(min_speed, 0.0_R8P)

   dir_mode = 1_I4P
   if (present(direction)) then
      select case (trim(adjustl(direction)))
      case ('backward', 'back', 'BACKWARD') ; dir_mode = -1_I4P
      case ('both', 'bidirectional', 'BOTH') ; dir_mode = 0_I4P
      case default                           ; dir_mode = 1_I4P
      endselect
   endif

   allocate(fx(nmax + 1_I4P), fy(nmax + 1_I4P), bx(nmax + 1_I4P), by(nmax + 1_I4P))
   do s = 1_I4P, size(seeds, 2, kind=I4P)
      if (dir_mode == 1_I4P) then
         call integrate_unst_2d(1.0_R8P, seeds(1, s), seeds(2, s), fx, fy, nf)
         if (nf >= 2_I4P) call lines%append_line(fx(1:nf), fy(1:nf))
      elseif (dir_mode == -1_I4P) then
         call integrate_unst_2d(-1.0_R8P, seeds(1, s), seeds(2, s), bx, by, nb)
         if (nb >= 2_I4P) call lines%append_line(bx(nb:1:-1), by(nb:1:-1))
      else
         call integrate_unst_2d(-1.0_R8P, seeds(1, s), seeds(2, s), bx, by, nb)
         call integrate_unst_2d(1.0_R8P, seeds(1, s), seeds(2, s), fx, fy, nf)
         if (nb > 0_I4P .and. nf > 0_I4P) then
            nt = nb + nf - 1_I4P
            if (nt >= 2_I4P) then
               allocate(cx(nt), cy(nt))
               cx(1:nb) = bx(nb:1:-1) ; cy(1:nb) = by(nb:1:-1)
               if (nf > 1_I4P) then
                  cx(nb + 1_I4P:nt) = fx(2:nf) ; cy(nb + 1_I4P:nt) = fy(2:nf)
               endif
               call lines%append_line(cx, cy)
               deallocate(cx, cy)
            endif
         endif
      endif
   enddo
   call lines%trim_arrays()
   contains
      subroutine sample_unst_vel2(x, y, vx, vy, spd, ok)
      real(R8P), intent(in)  :: x, y
      real(R8P), intent(out) :: vx, vy, spd
      logical,   intent(out) :: ok
      integer(I4P)           :: cid, nw, cs, k, vid
      real(R8P)              :: w(8)

      ok = .false. ; vx = 0.0_R8P ; vy = 0.0_R8P ; spd = 0.0_R8P
      if (.not. ieee_is_finite(x) .or. .not. ieee_is_finite(y)) return
      call mesh%locate_point([x, y, 0.0_R8P], cid, w, nw)
      if (cid == 0_I4P) return
      cs = mesh%cell_start(cid)
      do k = 1_I4P, nw
         vid = mesh%conn(cs + k - 1_I4P)
         vx = vx + w(k) * uvals(vid)
         vy = vy + w(k) * vvals(vid)
      enddo
      if (.not. ieee_is_finite(vx) .or. .not. ieee_is_finite(vy)) return
      spd = hypot(vx, vy)
      ok = .true.
      endsubroutine sample_unst_vel2

      subroutine integrate_unst_2d(sgn, x0, y0, ox, oy, nout)
      real(R8P),    intent(in)  :: sgn, x0, y0
      real(R8P),    intent(out) :: ox(:), oy(:)
      integer(I4P), intent(out) :: nout
      real(R8P)                 :: x, y, xn, yn, k1x, k1y, k2x, k2y, k3x, k3y, k4x, k4y, dx, dy
      real(R8P)                 :: spd, arc, step_len, rem
      integer(I4P)              :: it
      logical                   :: ok

      nout = 0_I4P ; x = x0 ; y = y0
      call sample_unst_vel2(x, y, k1x, k1y, spd, ok)
      if (.not. ok .or. spd <= vmin) return
      nout = 1_I4P ; ox(1) = x ; oy(1) = y ; arc = 0.0_R8P
      do it = 1_I4P, nmax
         rem = max_len - arc
         if (rem <= 1.0e-12_R8P * ds) exit
         step_len = min(ds, rem)
         call sample_unst_vel2(x, y, k1x, k1y, spd, ok)
         if (.not. ok .or. spd <= vmin) exit
         k1x = sgn * k1x / spd ; k1y = sgn * k1y / spd

         call sample_unst_vel2(x + 0.5_R8P * step_len * k1x, y + 0.5_R8P * step_len * k1y, k2x, k2y, spd, ok)
         if (.not. ok .or. spd <= vmin) exit
         k2x = sgn * k2x / spd ; k2y = sgn * k2y / spd

         call sample_unst_vel2(x + 0.5_R8P * step_len * k2x, y + 0.5_R8P * step_len * k2y, k3x, k3y, spd, ok)
         if (.not. ok .or. spd <= vmin) exit
         k3x = sgn * k3x / spd ; k3y = sgn * k3y / spd

         call sample_unst_vel2(x + step_len * k3x, y + step_len * k3y, k4x, k4y, spd, ok)
         if (.not. ok .or. spd <= vmin) exit
         k4x = sgn * k4x / spd ; k4y = sgn * k4y / spd

         dx = (step_len / 6.0_R8P) * (k1x + 2.0_R8P * k2x + 2.0_R8P * k3x + k4x)
         dy = (step_len / 6.0_R8P) * (k1y + 2.0_R8P * k2y + 2.0_R8P * k3y + k4y)
         xn = x + dx ; yn = y + dy
         call sample_unst_vel2(xn, yn, k1x, k1y, spd, ok)
         if (.not. ok) exit
         x = xn ; y = yn ; arc = arc + hypot(dx, dy)
         nout = nout + 1_I4P ; ox(nout) = x ; oy(nout) = y
         if (spd <= vmin) exit
      enddo
      endsubroutine integrate_unst_2d
   endsubroutine trace_unstructured_streamlines

   subroutine trace_unstructured_streamlines_3d(mesh, u_expr, v_expr, w_expr, seeds, lines, iostat, iomsg, direction, &
                                                step, max_steps, max_length, min_speed, body, body_skin, append)
   !< Integrate 3D streamlines directly on a 3D `unstructured_mesh_object` using BVH-accelerated arc-length RK4.
   !< Output `streamline3d_set` can be passed straight into `streamlines_to_tubes`.
   type(unstructured_mesh_object), intent(in)           :: mesh                   !< 3D unstructured mesh.
   character(len=*),               intent(in)           :: u_expr, v_expr, w_expr !< Velocity field expressions.
   real(R8P),                      intent(in)           :: seeds(:,:)             !< Seed positions `(3, n_seeds)`.
   type(streamline3d_set),         intent(inout)        :: lines                  !< Output 3D streamlines.
   integer(I4P),                   intent(out)          :: iostat                 !< 0 on success.
   character(len=:), allocatable,  intent(out)          :: iomsg                  !< Error message.
   character(len=*),               intent(in), optional :: direction              !< `'forward'`, `'backward'`, `'both'`.
   real(R8P),                      intent(in), optional :: step                   !< RK4 arc-length step.
   integer(I4P),                   intent(in), optional :: max_steps              !< Max steps per branch (default 4000).
   real(R8P),                      intent(in), optional :: max_length             !< Max arc length per branch.
   real(R8P),                      intent(in), optional :: min_speed              !< Stagnation threshold (default 1e-12).
   type(surface_object),           intent(in), optional :: body                   !< Optional STL body for masking.
   real(R8P),                      intent(in), optional :: body_skin              !< Body clearance (default 0).
   logical,                        intent(in), optional :: append                 !< Append to `lines` (default `.false.`).
   real(R8P), allocatable                               :: uvals(:), vvals(:), wvals(:)
   real(R8P), allocatable                               :: fp(:,:), fs(:), bp(:,:), bs(:), cp(:,:), cs(:)
   real(R8P)                                            :: lo(3), hi(3), diag, ds, max_len, vmin, skin
   integer(I4P)                                         :: nmax, s, dir_mode, nf, nbk, nt
   logical                                              :: do_append, has_body

   iostat = 0_I4P
   iomsg = ''
   do_append = .false.
   if (present(append)) do_append = append
   if (.not. do_append) call lines%clear()

   if (mesh%n_cells < 1_I4P) then
      iostat = 1_I4P ; iomsg = 'trace_unstructured_streamlines_3d: mesh is empty' ; return
   endif
   if (mesh%is_2d) then
      iostat = 1_I4P ; iomsg = 'trace_unstructured_streamlines_3d: requires a 3D unstructured mesh' ; return
   endif

   call eval_unstructured_field(mesh, u_expr, uvals, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call eval_unstructured_field(mesh, v_expr, vvals, iostat, iomsg) ; if (iostat /= 0_I4P) return
   call eval_unstructured_field(mesh, w_expr, wvals, iostat, iomsg) ; if (iostat /= 0_I4P) return

   call mesh%bounds(lo, hi)
   diag = sqrt(sum((hi - lo)**2))
   ds = diag / max(4.0_R8P * (real(mesh%n_cells, R8P)**(1.0_R8P / 3.0_R8P)), 64.0_R8P)
   if (present(step)) then
      if (step > 0.0_R8P) ds = max(step, 1.0e-9_R8P * diag)
   endif
   nmax = 4000_I4P ; if (present(max_steps)) nmax = max(max_steps, 1_I4P)
   max_len = 4.0_R8P * diag ; if (present(max_length)) max_len = max(max_length, ds)
   vmin = 1.0e-12_R8P ; if (present(min_speed)) vmin = max(min_speed, 0.0_R8P)
   has_body = present(body)
   skin = 0.0_R8P ; if (present(body_skin)) skin = max(body_skin, 0.0_R8P)

   dir_mode = 1_I4P
   if (present(direction)) then
      select case (trim(adjustl(direction)))
      case ('backward', 'back', 'BACKWARD') ; dir_mode = -1_I4P
      case ('both', 'bidirectional', 'BOTH') ; dir_mode = 0_I4P
      case default                           ; dir_mode = 1_I4P
      endselect
   endif

   allocate(fp(3, nmax + 1_I4P), fs(nmax + 1_I4P))
   allocate(bp(3, nmax + 1_I4P), bs(nmax + 1_I4P))
   allocate(cp(3, 2_I4P * nmax + 2_I4P), cs(2_I4P * nmax + 2_I4P))

   do s = 1_I4P, size(seeds, 2, kind=I4P)
      if (dir_mode == 1_I4P) then
         call integrate_unst_3d(1.0_R8P, seeds(:, s), fp, fs, nf)
         if (nf >= 2_I4P) call lines%append_line(fp(:, 1:nf), fs(1:nf))
      elseif (dir_mode == -1_I4P) then
         call integrate_unst_3d(-1.0_R8P, seeds(:, s), bp, bs, nbk)
         if (nbk >= 2_I4P) call lines%append_line(bp(:, nbk:1:-1), bs(nbk:1:-1))
      else
         call integrate_unst_3d(-1.0_R8P, seeds(:, s), bp, bs, nbk)
         call integrate_unst_3d(1.0_R8P, seeds(:, s), fp, fs, nf)
         nt = 0_I4P
         if (nbk >= 1_I4P) then
            cp(:, 1:nbk) = bp(:, nbk:1:-1) ; cs(1:nbk) = bs(nbk:1:-1) ; nt = nbk
         endif
         if (nf >= 2_I4P) then
            if (nt > 0_I4P) then
               cp(:, nt + 1_I4P:nt + nf - 1_I4P) = fp(:, 2:nf) ; cs(nt + 1_I4P:nt + nf - 1_I4P) = fs(2:nf)
               nt = nt + nf - 1_I4P
            else
               cp(:, 1:nf) = fp(:, 1:nf) ; cs(1:nf) = fs(1:nf) ; nt = nf
            endif
         endif
         if (nt >= 2_I4P) call lines%append_line(cp(:, 1:nt), cs(1:nt))
      endif
   enddo
   call lines%trim_arrays()
   contains
      subroutine sample_unst_vel3(p, vel, spd, ok)
      real(R8P), intent(in)  :: p(3)
      real(R8P), intent(out) :: vel(3), spd
      logical,   intent(out) :: ok
      integer(I4P)           :: cid, nw, cs, k, vid
      real(R8P)              :: w(8)

      ok = .false. ; vel = 0.0_R8P ; spd = 0.0_R8P
      if (any(.not. ieee_is_finite(p))) return
      if (has_body) then
         if (all(p >= body%lo - skin) .and. all(p <= body%hi + skin)) then
            if (body%signed_distance(p) <= skin) return
         endif
      endif
      call mesh%locate_point(p, cid, w, nw)
      if (cid == 0_I4P) return
      cs = mesh%cell_start(cid)
      do k = 1_I4P, nw
         vid = mesh%conn(cs + k - 1_I4P)
         vel(1) = vel(1) + w(k) * uvals(vid)
         vel(2) = vel(2) + w(k) * vvals(vid)
         vel(3) = vel(3) + w(k) * wvals(vid)
      enddo
      if (any(.not. ieee_is_finite(vel))) return
      spd = sqrt(dot_product(vel, vel))
      ok = .true.
      endsubroutine sample_unst_vel3

      subroutine integrate_unst_3d(sgn, seed, op, os, nout)
      real(R8P),    intent(in)  :: sgn, seed(3)
      real(R8P),    intent(out) :: op(:,:), os(:)
      integer(I4P), intent(out) :: nout
      real(R8P)                 :: p(3), k1(3), k2(3), k3(3), k4(3), step_v(3), pn(3), spd, arc, step_len, rem
      integer(I4P)              :: it
      logical                   :: ok

      nout = 0_I4P ; p = seed
      call sample_unst_vel3(p, k1, spd, ok)
      if (.not. ok .or. spd <= vmin) return
      nout = 1_I4P ; op(:, 1) = p ; os(1) = spd ; arc = 0.0_R8P
      do it = 1_I4P, nmax
         rem = max_len - arc
         if (rem <= 1.0e-12_R8P * ds) exit
         step_len = min(ds, rem)
         call sample_unst_vel3(p, k1, spd, ok) ; if (.not. ok .or. spd <= vmin) exit ; k1 = sgn * k1 / spd
         call sample_unst_vel3(p + 0.5_R8P * step_len * k1, k2, spd, ok) ; if (.not. ok .or. spd <= vmin) exit ; k2 = sgn * k2 / spd
         call sample_unst_vel3(p + 0.5_R8P * step_len * k2, k3, spd, ok) ; if (.not. ok .or. spd <= vmin) exit ; k3 = sgn * k3 / spd
         call sample_unst_vel3(p + step_len * k3, k4, spd, ok) ; if (.not. ok .or. spd <= vmin) exit ; k4 = sgn * k4 / spd
         step_v = (step_len / 6.0_R8P) * (k1 + 2.0_R8P * k2 + 2.0_R8P * k3 + k4)
         pn = p + step_v
         call sample_unst_vel3(pn, k1, spd, ok) ; if (.not. ok) exit
         p = pn ; arc = arc + sqrt(dot_product(step_v, step_v))
         nout = nout + 1_I4P ; op(:, nout) = p ; os(nout) = spd
         if (spd <= vmin) exit
      enddo
      endsubroutine integrate_unst_3d
   endsubroutine trace_unstructured_streamlines_3d

endmodule foresight_streamlines
