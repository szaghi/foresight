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
use foresight_mesh, only : mesh_object
use foresight_mesh_fields, only : slice_field
use foresight_mesh_slice, only : mesh_plane
use foresight_surface, only : surface_object
use penf, only : I4P, R8P

implicit none
private
public :: mesh_streamlines
public :: seed_inflow_rake
public :: streamline_set
public :: trace_streamlines
public :: trace_streamlines_even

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

endmodule foresight_streamlines
