!< foresight_mesh_slice, the values of a mesh on a plane and along a line (uniform, rectilinear, and curvilinear).
module foresight_mesh_slice
!< foresight_mesh_slice, the values of a mesh on a plane and along a line.
!<
!< A plane normal to an axis (or the plane of a 2D run, its null axis the normal) cuts some blocks, of different spacings
!< with refinement. Their values are composed on one uniform grid of points, at the finest spacing of the blocks cut (or
!< a coarser one, to keep within a number of points):
!<
!< - a point takes the value of the block it is in. In a cell of that block the value is interpolated linearly between the
!<   cell's centre and its neighbours', ghosts included, along the two axes of the plane and along its normal: second
!<   order, and continuous across blocks of one level. A point at a cell's centre takes its value exactly;
!< - for a curvilinear block (`BLOCK_CURVILINEAR` with node coordinates `xyz`), each cell whose AABB intersects the slice
!<   is mapped onto target pixels via damped Newton trilinear (or 2D bilinear) inversion, then cell-center interpolated;
!< - where the neighbour is missing (no ghosts at a block's face) the cell's own value is taken, constant up to the face;
!< - a 2D run's plane is its middle layer of cells, as they are;
!< - a point in no block is NaN.
!<
!< The work is done block by block: `plan` finds the blocks cut and sizes the grid, `window` tells the cells of a block
!< needed, `paint` adds its values (accepting optional window offset `v_lo` so callers only allocate the needed slab).
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_quiet_nan, ieee_value
use foresight_contour, only : contour_lines, contour_object
use foresight_mesh, only : BLOCK_CURVILINEAR, BLOCK_RECTILINEAR, mesh_block, mesh_object
use penf, only : I4P, R8P

implicit none
private
public :: find_cell
public :: MAX_POINTS
public :: mesh_line
public :: mesh_oblique_plane
public :: mesh_plane
public :: plane_contours

integer(I4P),     parameter :: MAX_POINTS = 2048_I4P        !< Points of a slice along an axis, by default.
real(R8P),        parameter :: ROUND_OFF = 1.0e-9_R8P       !< Round-off of a position, in cells.
character(len=1), parameter :: AXIS_NAME(3) = ['x', 'y', 'z'] !< Axis names, for the messages.

type :: mesh_plane
   !< The values on a plane.
   integer(I4P)           :: normal = 0_I4P          !< Axis normal to the plane.
   integer(I4P)           :: axes(2) = [1_I4P, 2_I4P] !< Axes of the plane, `values`' first and second index.
   real(R8P)              :: position = 0.0_R8P      !< Position along the normal.
   logical                :: flat = .false.          !< The plane of a 2D run: the middle layer of cells.
   real(R8P)              :: lo(2) = 0.0_R8P         !< Low corner of the grid.
   real(R8P)              :: spacing(2) = 0.0_R8P    !< Distance of its points, the first half of it inside `lo`.
   integer(I4P)           :: n(2) = 0_I4P            !< Points.
   logical,   allocatable :: cut(:)                  !< Blocks the plane cuts.
   logical,   allocatable :: below(:)                !< Those it only touches, at their high face: painted first.
   real(R8P), allocatable :: values(:,:)             !< Values, NaN in no block.
   contains
      procedure, pass(self) :: plan             !< Find the blocks cut and size the grid.
      procedure, pass(self) :: plan_los         !< Size the uniform finest grid for 3D line-of-sight integration.
      procedure, pass(self) :: paint            !< Add the values of a block.
      procedure, pass(self) :: accumulate_los   !< Integrate a block along the LOS axis and upsample onto the grid.
      procedure, pass(self) :: compute_los_slab !< Integrate a block along the LOS axis into a 2D slab (thread-safe).
      procedure, pass(self) :: add_los_slab     !< Upsample a precomputed 2D slab onto the LOS grid.
      procedure, pass(self) :: mirror           !< Reflect the plane about the low face of an axis (even or odd).
      procedure, pass(self) :: window         !< Cells of a block the plane needs.
      procedure, pass(self) :: window_los     !< Cells of a block needed for LOS integration + upsampling.
      procedure, pass(self) :: x              !< Coordinates of the points along one of the plane's axes.
endtype mesh_plane

type :: mesh_line
   !< The values along a line.
   integer(I4P)              :: n = 0_I4P !< Points.
   real(R8P),    allocatable :: p(:,:)    !< Coordinates (axis, point).
   real(R8P),    allocatable :: s(:)      !< Distance from the first point.
   integer(I4P), allocatable :: owner(:)  !< Block each point is in, 0 for none.
   logical                   :: null_axis(3) = .false. !< Axes the run does not vary along.
   logical,      allocatable :: cut(:)    !< Blocks the line goes through.
   real(R8P),    allocatable :: values(:) !< Values, NaN in no block.
   contains
      procedure, pass(self) :: plan   => plan_line   !< Place the points and find their blocks.
      procedure, pass(self) :: paint  => paint_line  !< Set the values of the points in a block.
      procedure, pass(self) :: window => window_line !< Cells of a block the line needs.
endtype mesh_line

type :: mesh_oblique_plane
   !< The values on an arbitrary oblique 3D plane defined by `origin`, unit `normal`, and orthonormal `(u_axis, v_axis)`.
   real(R8P)              :: origin(3) = 0.0_R8P                  !< Plane center in 3D space.
   real(R8P)              :: normal(3) = [0.0_R8P, 0.0_R8P, 1.0_R8P] !< Unit normal vector.
   real(R8P)              :: u_axis(3) = [1.0_R8P, 0.0_R8P, 0.0_R8P] !< Unit in-plane first axis.
   real(R8P)              :: v_axis(3) = [0.0_R8P, 1.0_R8P, 0.0_R8P] !< Unit in-plane second axis (`normal x u_axis`).
   real(R8P)              :: lo(2) = 0.0_R8P                      !< Low `(u, v)` corner relative to `origin`.
   real(R8P)              :: spacing(2) = 0.0_R8P                 !< Grid spacing `(du, dv)`.
   integer(I4P)           :: n(2) = 0_I4P                         !< Sample points `(nu, nv)`.
   logical,   allocatable :: cut(:)                               !< Blocks whose AABB intersects the plane.
   real(R8P), allocatable :: values(:,:)                          !< Values `(nu, nv)`, NaN outside mesh.
   contains
      procedure, pass(self) :: plan   => plan_oblique   !< Build orthonormal basis, cull blocks, size grid.
      procedure, pass(self) :: paint  => paint_oblique  !< Paint trilinearly interpolated values from a block.
      procedure, pass(self) :: window => window_oblique !< Cells of a block the oblique plane needs.
      procedure, pass(self) :: point  => point_oblique  !< 3D coordinates of pixel `(iu, iv)`.
endtype mesh_oblique_plane

contains
   pure subroutine plan(self, mesh, normal, position, points, iostat, iomsg)
   !< Find the blocks the plane cuts and size its grid, its values NaN.
   class(mesh_plane),             intent(inout)        :: self     !< Plane.
   type(mesh_object),             intent(in)           :: mesh     !< Mesh.
   integer(I4P),                  intent(in), optional :: normal   !< Axis normal to it, a 2D run's null axis if absent.
   real(R8P),                     intent(in), optional :: position !< Position along it, not needed for a 2D run.
   integer(I4P),                  intent(in), optional :: points   !< Most points along an axis, MAX_POINTS if absent.
   integer(I4P),                  intent(out)          :: iostat   !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg    !< What is wrong.
   real(R8P)                                           :: lo(3), hi(3) !< Corners.
   real(R8P)                                           :: high(2)  !< High corner of the grid.
   real(R8P)                                           :: tol      !< Round-off.
   integer(I4P)                                        :: most     !< Most points.
   integer(I4P)                                        :: a, b, k  !< Counters.

   iostat = 0_I4P
   iomsg = ''
   do b = 1_I4P, size(mesh%blocks, kind=I4P)
      if (mesh%blocks(b)%kind == BLOCK_CURVILINEAR .and. .not. allocated(mesh%blocks(b)%xyz)) then
         call fail('the curvilinear block '//trim(mesh%blocks(b)%name)//' has no node coordinates', iostat, iomsg)
         return
      endif
   enddo
   if (count(mesh%null_axis) > 1) then
      call fail('a run along one axis has no plane: take its values along a line', iostat, iomsg)
      return
   endif
   self%flat = any(mesh%null_axis)
   self%normal = 0_I4P
   if (present(normal)) self%normal = normal
   if (self%normal < 0_I4P .or. self%normal > 3_I4P) then
      call fail('the normal of a slice is the axis 1, 2 or 3', iostat, iomsg)
      return
   endif
   if (self%flat) then
      do a = 1_I4P, 3_I4P
         if (.not. mesh%null_axis(a)) cycle
         if (self%normal /= 0_I4P .and. self%normal /= a) then
            call fail('the run does not vary along '//AXIS_NAME(a)//': its only slice is normal to it', iostat, iomsg)
            return
         endif
         self%normal = a
      enddo
   elseif (self%normal == 0_I4P .or. .not. present(position)) then
      call fail('a slice of a 3D run needs the axis normal to it and a position', iostat, iomsg)
      return
   endif
   k = 0_I4P
   do a = 1_I4P, 3_I4P
      if (a == self%normal) cycle
      k = k + 1_I4P
      self%axes(k) = a
   enddo
   call mesh%bounds(lo, hi)
   self%position = 0.5_R8P * (lo(self%normal) + hi(self%normal))
   if (present(position)) self%position = position
   if (.not. ieee_is_finite(self%position)) then
      call fail('the position of the slice is not a number', iostat, iomsg)
      return
   endif

   if (allocated(self%cut)) deallocate(self%cut)
   if (allocated(self%below)) deallocate(self%below)
   allocate(self%cut(size(mesh%blocks)))
   allocate(self%below(size(mesh%blocks)))
   self%below = .false.
   if (self%flat) then
      self%cut = .true.
   else
      do b = 1_I4P, size(mesh%blocks, kind=I4P)
         tol = ROUND_OFF * mesh%blocks(b)%spacing(self%normal)
         self%cut(b) = self%position >= mesh%blocks(b)%lo(self%normal) - tol .and. &
                       self%position <= mesh%blocks(b)%hi(self%normal) + tol
         self%below(b) = self%cut(b) .and. self%position >= mesh%blocks(b)%hi(self%normal) - tol
      enddo
   endif
   if (.not. any(self%cut)) then
      call fail('the slice is outside the mesh along '//AXIS_NAME(self%normal), iostat, iomsg)
      return
   endif

   most = MAX_POINTS
   if (present(points)) most = points
   if (most < 1_I4P) then
      call fail('a slice needs one point at least along an axis', iostat, iomsg)
      return
   endif
   self%lo = huge(1.0_R8P)
   high = -huge(1.0_R8P)
   self%spacing = huge(1.0_R8P)
   do b = 1_I4P, size(mesh%blocks, kind=I4P)
      if (.not. self%cut(b)) cycle
      self%lo = min(self%lo, mesh%blocks(b)%lo(self%axes))
      high = max(high, mesh%blocks(b)%hi(self%axes))
      self%spacing = min(self%spacing, mesh%blocks(b)%spacing(self%axes))
   enddo
   do a = 1_I4P, 2_I4P
      if ((high(a) - self%lo(a)) / self%spacing(a) > 1.0e9_R8P) then
         call fail('the spacings of the mesh are too different for one grid', iostat, iomsg)
         return
      endif
      self%n(a) = max(1_I4P, ceiling((high(a) - self%lo(a)) / self%spacing(a) - 1.0e-6_R8P, I4P))
      k = (self%n(a) - 1_I4P) / most + 1_I4P
      self%n(a) = (self%n(a) - 1_I4P) / k + 1_I4P
      if (k > 1_I4P .or. abs(self%n(a) * self%spacing(a) - (high(a) - self%lo(a))) > 1.0e-6_R8P * self%spacing(a)) &
         self%spacing(a) = (high(a) - self%lo(a)) / real(self%n(a), R8P)
   enddo
   if (allocated(self%values)) deallocate(self%values)
   allocate(self%values(self%n(1), self%n(2)))
   self%values = ieee_value(1.0_R8P, ieee_quiet_nan)
   endsubroutine plan

   subroutine paint(self, block, v, layers, v_lo)
   !< Add the values `v` of a block cut by the plane: `v` holds the window starting at block index `v_lo` (default `[1,1,1]`),
   !< with `layers` ghost layers valid.
   class(mesh_plane), intent(inout)        :: self        !< Plane.
   type(mesh_block),  intent(in)           :: block       !< Block.
   real(R8P),         intent(in)           :: v(:,:,:)    !< Values at the cell centres (window or full block).
   integer(I4P),      intent(in)           :: layers(2,3) !< Ghost layers of `v` that can be used.
   integer(I4P),      intent(in), optional :: v_lo(3)     !< Lower block index of `v(1,1,1)` (default `[1,1,1]`).
   integer(I4P)                            :: off(3)      !< Offset `v_lo - 1`.
   integer(I4P)                            :: c, o        !< Cell a point is in, its neighbour on the side of the point.
   integer(I4P), allocatable               :: ca(:), oa(:) !< The same along the first axis, for each point.
   real(R8P),    allocatable               :: ta(:)       !< Weight of the neighbour, for each point.
   real(R8P),    allocatable               :: layer(:,:)  !< Values of the block on the plane, at its cells' centres.
   real(R8P)                               :: t           !< Weight of the neighbour.
   integer(I4P)                            :: first(2), last(2) !< Points in the block.
   integer(I4P)                            :: i, j, a, cl, ol !< Counters.
   real(R8P)                               :: p, q        !< Values of two rows.

   off = 0_I4P
   if (present(v_lo)) off = v_lo - 1_I4P
   if (block%kind == BLOCK_CURVILINEAR) then
      call paint_curvilinear(self, block, v, layers, off)
      return
   endif

   do a = 1_I4P, 2_I4P
      first(a) = max(1_I4P, ceiling((block%lo(self%axes(a)) - self%lo(a)) / self%spacing(a) + 0.5_R8P - 1.0e-6_R8P, I4P))
      last(a) = min(self%n(a), &
                    ceiling((block%hi(self%axes(a)) - self%lo(a)) / self%spacing(a) + 0.5_R8P - 1.0e-6_R8P, I4P) - 1_I4P)
   enddo
   if (any(first > last)) return
   if (self%flat) then
      c = block%middle(self%normal)
      o = c
      t = 0.0_R8P
   else
      call find_cell(block, self%normal, self%position, layers(:, self%normal), c, o, t)
   endif
   cl = c - off(self%normal)
   ol = o - off(self%normal)
   select case (self%normal)
   case (1_I4P)
      layer = v(cl, :, :)
      if (t > 0.0_R8P) layer = (1.0_R8P - t) * layer + t * v(ol, :, :)
   case (2_I4P)
      layer = v(:, cl, :)
      if (t > 0.0_R8P) layer = (1.0_R8P - t) * layer + t * v(:, ol, :)
   case default
      layer = v(:, :, cl)
      if (t > 0.0_R8P) layer = (1.0_R8P - t) * layer + t * v(:, :, ol)
   endselect
   allocate(ca(first(1):last(1)), oa(first(1):last(1)), ta(first(1):last(1)))
   do i = first(1), last(1)
      call find_cell(block, self%axes(1), self%lo(1) + (real(i, R8P) - 0.5_R8P) * self%spacing(1), &
                     layers(:, self%axes(1)), ca(i), oa(i), ta(i))
      ca(i) = ca(i) - off(self%axes(1))
      oa(i) = oa(i) - off(self%axes(1))
   enddo
   !$omp parallel do default(none) if((last(1) - first(1) + 1_I4P) * (last(2) - first(2) + 1_I4P) >= 65536_I4P) &
   !$omp shared(self, block, layers, off, first, last, ca, oa, ta, layer) &
   !$omp private(j, i, c, o, t, cl, ol, p, q) schedule(static)
   do j = first(2), last(2)
      call find_cell(block, self%axes(2), self%lo(2) + (real(j, R8P) - 0.5_R8P) * self%spacing(2), &
                     layers(:, self%axes(2)), c, o, t)
      cl = c - off(self%axes(2))
      ol = o - off(self%axes(2))
      do i = first(1), last(1)
         p = layer(ca(i), cl)
         if (ta(i) > 0.0_R8P) p = (1.0_R8P - ta(i)) * p + ta(i) * layer(oa(i), cl)
         if (t > 0.0_R8P) then
            q = layer(ca(i), ol)
            if (ta(i) > 0.0_R8P) q = (1.0_R8P - ta(i)) * q + ta(i) * layer(oa(i), ol)
            p = (1.0_R8P - t) * p + t * q
         endif
         self%values(i, j) = p
      enddo
   enddo
   !$omp end parallel do
   endsubroutine paint

   pure subroutine paint_curvilinear(self, block, v, layers, off)
   !< Paint a curvilinear block onto `self%values` using per-cell AABB pruning and damped Newton trilinear inversion.
   class(mesh_plane), intent(inout) :: self        !< Plane.
   type(mesh_block),  intent(in)    :: block       !< Curvilinear block.
   real(R8P),         intent(in)    :: v(:,:,:)    !< Values on window starting at `off + 1`.
   integer(I4P),      intent(in)    :: layers(2,3) !< Valid ghost layers.
   integer(I4P),      intent(in)    :: off(3)      !< Offset `v_lo - 1`.
   integer(I4P)                     :: i0, i1, j0, j1, k0, k1, i, j, k !< Interior cell loop.
   integer(I4P)                     :: px0, px1, py0, py1, ipx, jpy !< Target pixels.
   real(R8P)                        :: c(3, 8), clo(3), chi(3), p(3), r(3), tol !< Cell corners & Newton coords.
   logical                          :: ok          !< Inside cell.
   integer(I4P)                     :: ax1, ax2, an !< Plane axes.

   if (.not. allocated(block%xyz)) return
   ax1 = self%axes(1) ; ax2 = self%axes(2) ; an = self%normal
   i0 = 1_I4P + block%ghosts(1, 1) ; i1 = block%ghosts(1, 1) + block%cells(1)
   j0 = 1_I4P + block%ghosts(1, 2) ; j1 = block%ghosts(1, 2) + block%cells(2)
   k0 = 1_I4P + block%ghosts(1, 3) ; k1 = block%ghosts(1, 3) + block%cells(3)
   if (self%flat) then
      if (an == 1_I4P) then
         i0 = block%middle(1_I4P) ; i1 = i0
      elseif (an == 2_I4P) then
         j0 = block%middle(2_I4P) ; j1 = j0
      else
         k0 = block%middle(3_I4P) ; k1 = k0
      endif
   endif
   tol = ROUND_OFF * maxval(block%spacing)
   p(an) = self%position

   do k = k0, k1
      do j = j0, j1
         do i = i0, i1
            call hex_corners(block%xyz, i, j, k, c)
            clo = minval(c, dim=2)
            chi = maxval(c, dim=2)
            if (.not. self%flat) then
               if (self%position < clo(an) - tol .or. self%position > chi(an) + tol) cycle
            endif
            px0 = max(1_I4P, floor((clo(ax1) - self%lo(1)) / self%spacing(1), I4P) + 1_I4P)
            px1 = min(self%n(1), ceiling((chi(ax1) - self%lo(1)) / self%spacing(1), I4P))
            py0 = max(1_I4P, floor((clo(ax2) - self%lo(2)) / self%spacing(2), I4P) + 1_I4P)
            py1 = min(self%n(2), ceiling((chi(ax2) - self%lo(2)) / self%spacing(2), I4P))
            if (px0 > px1 .or. py0 > py1) cycle
            do jpy = py0, py1
               p(ax2) = self%lo(2) + (real(jpy, R8P) - 0.5_R8P) * self%spacing(2)
               do ipx = px0, px1
                  p(ax1) = self%lo(1) + (real(ipx, R8P) - 0.5_R8P) * self%spacing(1)
                  if (self%flat) then
                     call invert_quad_2d(c, ax1, ax2, [p(ax1), p(ax2)], r, ok)
                     r(an) = 0.5_R8P
                  else
                     call invert_hex_3d(c, p, r, ok)
                  endif
                  if (ok) self%values(ipx, jpy) = interp_curvilinear_cell(block, v, layers, off, i, j, k, r, self%flat, an)
               enddo
            enddo
         enddo
      enddo
   enddo
   endsubroutine paint_curvilinear

   pure function window(self, block) result(w)
   !< The first and last cell stored of a block that the plane needs along each axis.
   class(mesh_plane), intent(in) :: self   !< Plane.
   type(mesh_block),  intent(in) :: block  !< Block.
   integer(I4P)                  :: w(2,3) !< First and last cell.
   integer(I4P)                  :: c, o   !< Cell, neighbour.
   real(R8P)                     :: t      !< Weight.
   integer(I4P)                  :: n(3), i0, i1, j0, j1, k0, k1, i, j, k, an !< Curvilinear scan.
   real(R8P)                     :: cmin, cmax, tol !< Cell normal bounds.

   n = block%stored()
   w(1, :) = 1_I4P
   w(2, :) = n
   if (self%flat) then
      w(:, self%normal) = block%middle(self%normal)
      return
   endif
   if (block%kind == BLOCK_CURVILINEAR .and. allocated(block%xyz)) then
      an = self%normal
      tol = ROUND_OFF * block%spacing(an)
      i0 = 1_I4P + block%ghosts(1, 1) ; i1 = block%ghosts(1, 1) + block%cells(1)
      j0 = 1_I4P + block%ghosts(1, 2) ; j1 = block%ghosts(1, 2) + block%cells(2)
      k0 = 1_I4P + block%ghosts(1, 3) ; k1 = block%ghosts(1, 3) + block%cells(3)
      w(1, :) = n
      w(2, :) = 1_I4P
      do k = k0, k1
         do j = j0, j1
            do i = i0, i1
               cmin = minval(block%xyz(an, i:i + 1_I4P, j:j + 1_I4P, k:k + 1_I4P))
               cmax = maxval(block%xyz(an, i:i + 1_I4P, j:j + 1_I4P, k:k + 1_I4P))
               if (self%position >= cmin - tol .and. self%position <= cmax + tol) then
                  w(1, 1) = min(w(1, 1), i) ; w(2, 1) = max(w(2, 1), i)
                  w(1, 2) = min(w(1, 2), j) ; w(2, 2) = max(w(2, 2), j)
                  w(1, 3) = min(w(1, 3), k) ; w(2, 3) = max(w(2, 3), k)
               endif
            enddo
         enddo
      enddo
      if (any(w(1, :) > w(2, :))) then
         w(1, :) = 1_I4P ; w(2, :) = n
      else
         w(1, :) = max(1_I4P, w(1, :) - 1_I4P)
         w(2, :) = min(n, w(2, :) + 1_I4P)
      endif
      return
   endif
   call find_cell(block, self%normal, self%position, [0_I4P, 0_I4P], c, o, t)
   w(1, self%normal) = max(1_I4P, c - 1_I4P)
   w(2, self%normal) = min(n(self%normal), c + 1_I4P)
   endfunction window

   pure function x(self, axis) result(p)
   !< The coordinates of the points along the first or second axis of the plane.
   class(mesh_plane), intent(in) :: self !< Plane.
   integer(I4P),      intent(in) :: axis !< 1 or 2.
   real(R8P), allocatable        :: p(:) !< Coordinates.
   integer(I4P)                  :: i    !< Counter.

   allocate(p(self%n(axis)))
   do i = 1_I4P, self%n(axis)
      p(i) = self%lo(axis) + (real(i, R8P) - 0.5_R8P) * self%spacing(axis)
   enddo
   endfunction x

   pure subroutine find_cell(block, axis, p, layers, c, o, t)
   !< The cell `c` the position `p` is in along `axis` of a block, its neighbour `o` on the side of `p`, and the weight `t`.
   type(mesh_block), intent(in)  :: block     !< Block.
   integer(I4P),     intent(in)  :: axis      !< Axis.
   real(R8P),        intent(in)  :: p         !< Position, inside the block.
   integer(I4P),     intent(in)  :: layers(2) !< Ghost layers with values, low and high side.
   integer(I4P),     intent(out) :: c         !< Cell (1 the first one stored).
   integer(I4P),     intent(out) :: o         !< Neighbour.
   real(R8P),        intent(out) :: t         !< Weight of the neighbour.
   integer(I4P)                  :: g         !< Ghost layers at the low side.
   integer(I4P)                  :: n         !< Interior cells.
   integer(I4P)                  :: low, high !< Bisection.
   real(R8P)                     :: s         !< Distance from the centre, in cells.

   g = block%ghosts(1, axis)
   n = block%cells(axis)
   if (block%kind == BLOCK_RECTILINEAR) then
      low = g + 1_I4P
      high = g + n + 1_I4P
      do while (high - low > 1_I4P)
         c = (low + high) / 2_I4P
         if (block%nodes(c, axis) <= p) then
            low = c
         else
            high = c
         endif
      enddo
      c = low
      s = p - block%center(axis, c)
      o = c + merge(1_I4P, -1_I4P, s > 0.0_R8P)
      t = 0.0_R8P
      if (o >= g + 1_I4P - layers(1) .and. o <= g + n + layers(2)) &
         t = abs(s) / abs(block%center(axis, o) - block%center(axis, c))
   else
      s = (p - block%lo(axis)) / block%spacing(axis)
      c = min(max(int(s + ROUND_OFF, I4P), 0_I4P), n - 1_I4P)
      s = s - (real(c, R8P) + 0.5_R8P)
      c = c + g + 1_I4P
      o = c + merge(1_I4P, -1_I4P, s > 0.0_R8P)
      t = abs(s)
   endif
   if (t < ROUND_OFF .or. o < g + 1_I4P - layers(1) .or. o > g + n + layers(2)) then
      t = 0.0_R8P
      o = c
   endif
   endsubroutine find_cell

   pure subroutine plan_line(self, mesh, from, to, points, iostat, iomsg)
   !< Place the points of the line and find the blocks they are in, their values NaN.
   class(mesh_line),              intent(inout)        :: self    !< Line.
   type(mesh_object),             intent(in)           :: mesh    !< Mesh.
   real(R8P),                     intent(in)           :: from(3) !< First point.
   real(R8P),                     intent(in)           :: to(3)   !< Last point.
   integer(I4P),                  intent(in), optional :: points  !< Points.
   integer(I4P),                  intent(out)          :: iostat  !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg   !< What is wrong.
   real(R8P)                                           :: h(3)    !< Finest spacing.
   real(R8P)                                           :: tol(3)  !< Round-off.
   real(R8P)                                           :: cells   !< Finest cells crossed.
   logical                                             :: high    !< The point is on a high face of the block.
   integer(I4P)                                        :: a, b, k !< Counters.

   iostat = 0_I4P
   iomsg = ''
   if (.not. (all(ieee_is_finite(from)) .and. all(ieee_is_finite(to)))) then
      call fail('the ends of the line are not numbers', iostat, iomsg)
      return
   endif
   h = huge(1.0_R8P)
   do b = 1_I4P, size(mesh%blocks, kind=I4P)
      if (mesh%blocks(b)%kind == BLOCK_CURVILINEAR .and. .not. allocated(mesh%blocks(b)%xyz)) then
         call fail('the curvilinear block '//trim(mesh%blocks(b)%name)//' has no node coordinates', iostat, iomsg)
         return
      endif
      h = min(h, mesh%blocks(b)%spacing)
   enddo
   self%null_axis = mesh%null_axis
   cells = 0.0_R8P
   do a = 1_I4P, 3_I4P
      if (.not. mesh%null_axis(a)) cells = max(cells, abs(to(a) - from(a)) / h(a))
   enddo
   if (cells <= 0.0_R8P) then
      call fail('the ends of the line are one point', iostat, iomsg)
      return
   endif
   self%n = ceiling(min(cells, real(MAX_POINTS - 1_I4P, R8P)) - 1.0e-6_R8P, I4P) + 1_I4P
   self%n = max(self%n, 2_I4P)
   if (present(points)) self%n = points
   if (self%n < 2_I4P) then
      call fail('a line needs two points at least', iostat, iomsg)
      return
   endif
   if (allocated(self%p)) deallocate(self%p)
   if (allocated(self%s)) deallocate(self%s)
   if (allocated(self%owner)) deallocate(self%owner)
   if (allocated(self%cut)) deallocate(self%cut)
   if (allocated(self%values)) deallocate(self%values)
   allocate(self%p(3, self%n), self%s(self%n), self%owner(self%n), self%values(self%n), self%cut(size(mesh%blocks)))
   self%owner = 0_I4P
   self%values = ieee_value(1.0_R8P, ieee_quiet_nan)
   do k = 1_I4P, self%n
      self%p(:, k) = from + (to - from) * (real(k - 1_I4P, R8P) / real(self%n - 1_I4P, R8P))
      self%s(k) = sqrt(sum((self%p(:, k) - from)**2, mask=.not. mesh%null_axis))
   enddo
   do b = 1_I4P, size(mesh%blocks, kind=I4P)
      tol = ROUND_OFF * mesh%blocks(b)%spacing
      do k = 1_I4P, self%n
         if (.not. all(mesh%null_axis .or. (self%p(:, k) >= mesh%blocks(b)%lo - tol .and. &
                                            self%p(:, k) <= mesh%blocks(b)%hi + tol))) cycle
         high = any(.not. mesh%null_axis .and. self%p(:, k) >= mesh%blocks(b)%hi - tol)
         if (high .and. self%owner(k) > 0_I4P) cycle
         self%owner(k) = b
      enddo
   enddo
   do b = 1_I4P, size(mesh%blocks, kind=I4P)
      self%cut(b) = any(self%owner == b)
   enddo
   if (.not. any(self%cut)) call fail('the line is outside the mesh', iostat, iomsg)
   endsubroutine plan_line

   pure function window_line(self, block, b) result(w)
   !< The first and last cell stored of the block `b` that the line needs along each axis.
   class(mesh_line), intent(in) :: self   !< Line.
   type(mesh_block), intent(in) :: block  !< Block.
   integer(I4P),     intent(in) :: b      !< Its index.
   integer(I4P)                 :: w(2,3) !< First and last cell.
   integer(I4P)                 :: c, o   !< Cell, neighbour.
   real(R8P)                    :: t      !< Weight.
   integer(I4P)                 :: n(3)   !< Cells stored.
   integer(I4P)                 :: a, k   !< Counters.

   n = block%stored()
   if (block%kind == BLOCK_CURVILINEAR) then
      w(1, :) = 1_I4P
      w(2, :) = n
      do a = 1_I4P, 3_I4P
         if (self%null_axis(a)) w(:, a) = block%middle(a)
      enddo
      return
   endif
   w(1, :) = n
   w(2, :) = 1_I4P
   do a = 1_I4P, 3_I4P
      if (self%null_axis(a)) then
         w(:, a) = block%middle(a)
         cycle
      endif
      do k = 1_I4P, self%n
         if (self%owner(k) /= b) cycle
         call find_cell(block, a, self%p(a, k), [0_I4P, 0_I4P], c, o, t)
         w(1, a) = max(1_I4P, min(w(1, a), c - 1_I4P))
         w(2, a) = min(n(a), max(w(2, a), c + 1_I4P))
      enddo
   enddo
   endfunction window_line

   pure subroutine paint_line(self, block, b, v, layers, v_lo)
   !< Set the values of the points in the block `b` from its values `v` (starting at `v_lo`, default `[1,1,1]`).
   class(mesh_line), intent(inout)        :: self        !< Line.
   type(mesh_block), intent(in)           :: block       !< Block.
   integer(I4P),     intent(in)           :: b           !< Its index.
   real(R8P),        intent(in)           :: v(:,:,:)    !< Values at the cell centres (window or full).
   integer(I4P),     intent(in)           :: layers(2,3) !< Ghost layers with values.
   integer(I4P),     intent(in), optional :: v_lo(3)     !< Lower block index of `v(1,1,1)`.
   integer(I4P)                           :: off(3)      !< Offset `v_lo - 1`.
   integer(I4P)                           :: c(2,3)      !< Cell along each axis, its neighbour.
   real(R8P)                              :: t(2,3)      !< Their weights.
   real(R8P)                              :: weight      !< Weight of a corner.
   real(R8P)                              :: total       !< Value.
   integer(I4P)                           :: i, j, k, a, q !< Counters.

   off = 0_I4P
   if (present(v_lo)) off = v_lo - 1_I4P
   if (block%kind == BLOCK_CURVILINEAR) then
      call paint_line_curvilinear(self, block, b, v, layers, off)
      return
   endif
   do q = 1_I4P, self%n
      if (self%owner(q) /= b) cycle
      do a = 1_I4P, 3_I4P
         if (self%null_axis(a)) then
            c(:, a) = block%middle(a)
            t(2, a) = 0.0_R8P
         else
            call find_cell(block, a, self%p(a, q), layers(:, a), c(1, a), c(2, a), t(2, a))
         endif
         c(:, a) = c(:, a) - off(a)
         t(1, a) = 1.0_R8P - t(2, a)
      enddo
      total = 0.0_R8P
      do k = 1_I4P, 2_I4P
         do j = 1_I4P, 2_I4P
            do i = 1_I4P, 2_I4P
               weight = t(i, 1) * t(j, 2) * t(k, 3)
               if (weight > 0.0_R8P) total = total + weight * v(c(i, 1), c(j, 2), c(k, 3))
            enddo
         enddo
      enddo
      self%values(q) = total
   enddo
   endsubroutine paint_line

   pure subroutine paint_line_curvilinear(self, block, b, v, layers, off)
   !< Sample a curvilinear block along the points of `self` owned by `b`.
   class(mesh_line), intent(inout) :: self        !< Line.
   type(mesh_block), intent(in)    :: block       !< Curvilinear block.
   integer(I4P),     intent(in)    :: b           !< Block index.
   real(R8P),        intent(in)    :: v(:,:,:)    !< Values on window.
   integer(I4P),     intent(in)    :: layers(2,3) !< Valid ghost layers.
   integer(I4P),     intent(in)    :: off(3)      !< Offset `v_lo - 1`.
   integer(I4P)                    :: i0, i1, j0, j1, k0, k1, i, j, k, q, an, ax(2), a, m !< Indices.
   real(R8P)                       :: c(3, 8), clo(3), chi(3), r(3), tol !< Cell bounds & local coords.
   logical                         :: ok, is_flat !< Found flag.

   if (.not. allocated(block%xyz)) return
   is_flat = any(self%null_axis)
   an = 0_I4P ; m = 0_I4P
   do a = 1_I4P, 3_I4P
      if (self%null_axis(a)) then
         an = a
      else
         m = m + 1_I4P
         if (m <= 2_I4P) ax(m) = a
      endif
   enddo
   i0 = 1_I4P + block%ghosts(1, 1) ; i1 = block%ghosts(1, 1) + block%cells(1)
   j0 = 1_I4P + block%ghosts(1, 2) ; j1 = block%ghosts(1, 2) + block%cells(2)
   k0 = 1_I4P + block%ghosts(1, 3) ; k1 = block%ghosts(1, 3) + block%cells(3)
   if (is_flat .and. an > 0_I4P) then
      if (an == 1_I4P) then
         i0 = block%middle(1_I4P) ; i1 = i0
      elseif (an == 2_I4P) then
         j0 = block%middle(2_I4P) ; j1 = j0
      else
         k0 = block%middle(3_I4P) ; k1 = k0
      endif
   endif
   tol = ROUND_OFF * maxval(block%spacing)
   do k = k0, k1
      do j = j0, j1
         do i = i0, i1
            call hex_corners(block%xyz, i, j, k, c)
            clo = minval(c, dim=2)
            chi = maxval(c, dim=2)
            do q = 1_I4P, self%n
               if (self%owner(q) /= b) cycle
               if (.not. all(self%null_axis .or. (self%p(:, q) >= clo - tol .and. self%p(:, q) <= chi + tol))) cycle
               if (is_flat .and. an > 0_I4P) then
                  call invert_quad_2d(c, ax(1), ax(2), [self%p(ax(1), q), self%p(ax(2), q)], r, ok)
                  r(an) = 0.5_R8P
               else
                  call invert_hex_3d(c, self%p(:, q), r, ok)
               endif
               if (ok) self%values(q) = interp_curvilinear_cell(block, v, layers, off, i, j, k, r, is_flat, max(an, 3_I4P))
            enddo
         enddo
      enddo
   enddo
   endsubroutine paint_line_curvilinear

   !--- Curvilinear hex/quad Newton inversion & cell-centered interpolation ---------------------------------------------

   pure subroutine hex_corners(xyz, i, j, k, c)
   !< Extract the 8 corner coordinates `c(3, 8)` of cell `(i, j, k)` in lexicographic `(a, b, d)` order.
   real(R8P),    intent(in)  :: xyz(:,:,:,:) !< Node coordinates `(3, nx, ny, nz)`.
   integer(I4P), intent(in)  :: i, j, k      !< Cell index.
   real(R8P),    intent(out) :: c(3, 8)      !< 8 corners.

   c(:, 1) = xyz(:, i,        j,        k       )
   c(:, 2) = xyz(:, i + 1_I4P, j,        k       )
   c(:, 3) = xyz(:, i,        j + 1_I4P, k       )
   c(:, 4) = xyz(:, i + 1_I4P, j + 1_I4P, k       )
   c(:, 5) = xyz(:, i,        j,        k + 1_I4P)
   c(:, 6) = xyz(:, i + 1_I4P, j,        k + 1_I4P)
   c(:, 7) = xyz(:, i,        j + 1_I4P, k + 1_I4P)
   c(:, 8) = xyz(:, i + 1_I4P, j + 1_I4P, k + 1_I4P)
   endsubroutine hex_corners

   pure subroutine invert_hex_3d(c, p, r, inside)
   !< Invert trilinear hex map `X(r) = p` for `r = (xi, eta, zeta) in [0, 1]^3` via damped 3D Newton iteration.
   real(R8P), intent(in)  :: c(3, 8) !< 8 hex corners.
   real(R8P), intent(in)  :: p(3)    !< Target physical point.
   real(R8P), intent(out) :: r(3)    !< Parametric coordinates.
   logical,   intent(out) :: inside  !< Converged inside `[0, 1]^3`.
   integer(I4P)           :: it      !< Iteration.
   real(R8P)              :: u, v, w, u1, v1, w1, x(3), res(3), jac(3, 3), dr(3), det !< Newton state.
   real(R8P), parameter   :: TOL = 1.0e-11_R8P, EPS = 1.0e-6_R8P !< Convergence & box tolerances.

   r = 0.5_R8P
   inside = .false.
   do it = 1_I4P, 12_I4P
      u = r(1) ; v = r(2) ; w = r(3)
      u1 = 1.0_R8P - u ; v1 = 1.0_R8P - v ; w1 = 1.0_R8P - w
      x = u1*v1*w1*c(:,1) + u*v1*w1*c(:,2) + u1*v*w1*c(:,3) + u*v*w1*c(:,4) + &
          u1*v1*w *c(:,5) + u*v1*w *c(:,6) + u1*v*w *c(:,7) + u*v*w *c(:,8)
      res = x - p
      if (maxval(abs(res)) <= TOL) then
         inside = all(r >= -EPS .and. r <= 1.0_R8P + EPS)
         if (inside) r = min(max(r, 0.0_R8P), 1.0_R8P)
         return
      endif
      jac(:, 1) = v1*w1*(c(:,2)-c(:,1)) + v*w1*(c(:,4)-c(:,3)) + v1*w*(c(:,6)-c(:,5)) + v*w*(c(:,8)-c(:,7))
      jac(:, 2) = u1*w1*(c(:,3)-c(:,1)) + u*w1*(c(:,4)-c(:,2)) + u1*w*(c(:,7)-c(:,5)) + u*w*(c(:,8)-c(:,6))
      jac(:, 3) = u1*v1*(c(:,5)-c(:,1)) + u*v1*(c(:,6)-c(:,2)) + u1*v*(c(:,7)-c(:,3)) + u*v*(c(:,8)-c(:,4))
      call solve3x3(jac, -res, dr, det)
      if (abs(det) <= 1.0e-30_R8P) return
      r = r + dr
      if (any(r < -1.0_R8P .or. r > 2.0_R8P)) return
   enddo
   inside = maxval(abs(res)) <= 1.0e-8_R8P .and. all(r >= -EPS .and. r <= 1.0_R8P + EPS)
   if (inside) r = min(max(r, 0.0_R8P), 1.0_R8P)
   endsubroutine invert_hex_3d

   pure subroutine invert_quad_2d(c, ax1, ax2, p2, r, inside)
   !< Invert 2D bilinear quad map `(X_ax1, X_ax2)(u, v) = p2` on the bottom face of a 2D-extruded hex.
   real(R8P),    intent(in)  :: c(3, 8)   !< Hex corners (bottom face is corners 1..4).
   integer(I4P), intent(in)  :: ax1, ax2  !< Active axes.
   real(R8P),    intent(in)  :: p2(2)     !< Target 2D point.
   real(R8P),    intent(out) :: r(3)      !< Parametric coords (r(ax1)=u, r(ax2)=v).
   logical,      intent(out) :: inside    !< Converged inside `[0, 1]^2`.
   integer(I4P)              :: it        !< Iteration.
   real(R8P)                 :: q(2, 4), u, v, u1, v1, x(2), res(2), j11, j12, j21, j22, det, du, dv !< Newton.
   real(R8P), parameter      :: TOL = 1.0e-11_R8P, EPS = 1.0e-6_R8P

   q(1, 1) = c(ax1, 1) ; q(2, 1) = c(ax2, 1)
   q(1, 2) = c(ax1, 2) ; q(2, 2) = c(ax2, 2)
   q(1, 3) = c(ax1, 3) ; q(2, 3) = c(ax2, 3)
   q(1, 4) = c(ax1, 4) ; q(2, 4) = c(ax2, 4)
   u = 0.5_R8P ; v = 0.5_R8P
   r = 0.5_R8P
   inside = .false.
   do it = 1_I4P, 12_I4P
      u1 = 1.0_R8P - u ; v1 = 1.0_R8P - v
      x = u1*v1*q(:,1) + u*v1*q(:,2) + u1*v*q(:,3) + u*v*q(:,4)
      res = x - p2
      if (maxval(abs(res)) <= TOL) then
         inside = u >= -EPS .and. u <= 1.0_R8P + EPS .and. v >= -EPS .and. v <= 1.0_R8P + EPS
         if (inside) then
            r(ax1) = min(max(u, 0.0_R8P), 1.0_R8P)
            r(ax2) = min(max(v, 0.0_R8P), 1.0_R8P)
         endif
         return
      endif
      j11 = v1*(q(1,2)-q(1,1)) + v*(q(1,4)-q(1,3))
      j12 = u1*(q(1,3)-q(1,1)) + u*(q(1,4)-q(1,2))
      j21 = v1*(q(2,2)-q(2,1)) + v*(q(2,4)-q(2,3))
      j22 = u1*(q(2,3)-q(2,1)) + u*(q(2,4)-q(2,2))
      det = j11*j22 - j12*j21
      if (abs(det) <= 1.0e-30_R8P) return
      du = (-j22*res(1) + j12*res(2)) / det
      dv = ( j21*res(1) - j11*res(2)) / det
      u = u + du ; v = v + dv
      if (u < -1.0_R8P .or. u > 2.0_R8P .or. v < -1.0_R8P .or. v > 2.0_R8P) return
   enddo
   inside = maxval(abs(res)) <= 1.0e-8_R8P .and. u >= -EPS .and. u <= 1.0_R8P + EPS .and. &
            v >= -EPS .and. v <= 1.0_R8P + EPS
   if (inside) then
      r(ax1) = min(max(u, 0.0_R8P), 1.0_R8P)
      r(ax2) = min(max(v, 0.0_R8P), 1.0_R8P)
   endif
   endsubroutine invert_quad_2d

   pure function interp_curvilinear_cell(block, v, layers, off, ic, jc, kc, r, is_flat, flat_axis) result(val)
   !< Second-order cell-centered trilinear interpolation inside curvilinear cell `(ic, jc, kc)` at local `r in [0,1]^3`.
   type(mesh_block), intent(in) :: block       !< Block.
   real(R8P),        intent(in) :: v(:,:,:)    !< Field values on window starting at `off + 1`.
   integer(I4P),     intent(in) :: layers(2,3) !< Valid ghost layers.
   integer(I4P),     intent(in) :: off(3)      !< Offset `v_lo - 1`.
   integer(I4P),     intent(in) :: ic, jc, kc  !< Cell indices in block space.
   real(R8P),        intent(in) :: r(3)        !< Local coordinates in `[0, 1]^3`.
   logical,          intent(in) :: is_flat     !< 2D run flag.
   integer(I4P),     intent(in) :: flat_axis   !< Null axis if `is_flat`.
   real(R8P)                    :: val         !< Interpolated value.
   integer(I4P)                 :: idx(2, 3), c0(3), lo_v(3), hi_v(3), a, i, j, k, o !< Neighbours.
   real(R8P)                    :: w(2, 3), s, wt !< Weights.

   c0 = [ic, jc, kc]
   lo_v = max(1_I4P + block%ghosts(1, :) - layers(1, :), off + 1_I4P)
   hi_v = min(block%ghosts(1, :) + block%cells + layers(2, :), off + shape(v, kind=I4P))
   do a = 1_I4P, 3_I4P
      idx(1, a) = c0(a)
      if (is_flat .and. a == flat_axis) then
         idx(2, a) = c0(a)
         w(2, a) = 0.0_R8P
      else
         s = r(a) - 0.5_R8P
         o = c0(a) + merge(1_I4P, -1_I4P, s >= 0.0_R8P)
         if (o >= lo_v(a) .and. o <= hi_v(a) .and. abs(s) >= ROUND_OFF) then
            idx(2, a) = o
            w(2, a) = abs(s)
         else
            idx(2, a) = c0(a)
            w(2, a) = 0.0_R8P
         endif
      endif
      w(1, a) = 1.0_R8P - w(2, a)
      idx(:, a) = idx(:, a) - off(a)
   enddo
   val = 0.0_R8P
   do k = 1_I4P, 2_I4P
      do j = 1_I4P, 2_I4P
         do i = 1_I4P, 2_I4P
            wt = w(i, 1) * w(j, 2) * w(k, 3)
            if (wt > 0.0_R8P) val = val + wt * v(idx(i, 1), idx(j, 2), idx(k, 3))
         enddo
      enddo
   enddo
   endfunction interp_curvilinear_cell

   pure subroutine solve3x3(a, b, x, det)
   !< Solve 3x3 linear system `a * x = b` via Cramer's rule.
   real(R8P), intent(in)  :: a(3, 3), b(3) !< Matrix and RHS.
   real(R8P), intent(out) :: x(3), det     !< Solution and determinant.
   real(R8P)              :: c11, c12, c13, c21, c22, c23, c31, c32, c33 !< Cofactors.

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
      x = 0.0_R8P
      return
   endif
   x(1) = (c11*b(1) + c21*b(2) + c31*b(3)) / det
   x(2) = (c12*b(1) + c22*b(2) + c32*b(3)) / det
   x(3) = (c13*b(1) + c23*b(2) + c33*b(3)) / det
   endsubroutine solve3x3

   subroutine plane_contours(plane, settings, cx, cy, cz)
   !< The contour lines of the values on a plane at the levels of `settings`.
   type(mesh_plane),       intent(in)  :: plane       !< Plane.
   type(contour_object),   intent(in)  :: settings    !< Levels.
   real(R8P), allocatable, intent(out) :: cx(:)       !< Abscissae.
   real(R8P), allocatable, intent(out) :: cy(:)       !< Ordinates.
   real(R8P), allocatable, intent(out) :: cz(:)       !< Level of each point.
   real(R8P), allocatable              :: gx(:,:), gy(:,:) !< Points.
   real(R8P), allocatable              :: x(:), y(:)  !< Their coordinates.
   real(R8P), allocatable              :: chunk_level(:) !< Level of each line.
   logical,   allocatable              :: new_level(:) !< First line of a level.
   logical,   allocatable              :: defined(:,:) !< Points with a value.
   integer(I4P)                        :: i, j        !< Counters.

   x = plane%x(1_I4P)
   y = plane%x(2_I4P)
   allocate(gx(plane%n(1), plane%n(2)), gy(plane%n(1), plane%n(2)), defined(plane%n(1), plane%n(2)))
   do j = 1_I4P, plane%n(2)
      do i = 1_I4P, plane%n(1)
         gx(i, j) = x(i)
         gy(i, j) = y(j)
         defined(i, j) = ieee_is_finite(plane%values(i, j))
      enddo
   enddo
   call contour_lines(gx, gy, plane%values, defined, defined, settings, .false., cx, cy, cz, chunk_level, new_level)
   endsubroutine plane_contours

   pure subroutine fail(message, iostat, iomsg)
   !< Set an error.
   character(len=*),              intent(in)  :: message !< Message.
   integer(I4P),                  intent(out) :: iostat  !< 1.
   character(len=:), allocatable, intent(out) :: iomsg   !< Message.

   iostat = 1_I4P
   iomsg = message
   endsubroutine fail

   !--- 3D AMR line-of-sight integration & symmetry mirroring (Phase 4, step 4.2) --------------------------------------

   pure subroutine plan_los(self, mesh, axis, points, iostat, iomsg)
   !< Plan a uniform finest-spacing grid for 3D line-of-sight integration along `axis` (or 2D mesh projection).
   class(mesh_plane),             intent(inout)        :: self   !< Plane.
   type(mesh_object),             intent(in)           :: mesh   !< Mesh.
   integer(I4P),                  intent(in), optional :: axis   !< Integration axis (1..3); optional for 2D.
   integer(I4P),                  intent(in), optional :: points !< Optional cap on pixels per axis.
   integer(I4P),                  intent(out)          :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg  !< Error message.
   integer(I4P)                                        :: nb, b, a, a1, a2, ndims, ncap, k, mult !< Counters.
   real(R8P)                                           :: lo_all(3), hi_all(3), h(3), span(2) !< Geometry.

   iostat = 0_I4P
   iomsg = ''
   if (.not. allocated(mesh%blocks)) then
      call fail('the mesh has no blocks', iostat, iomsg)
      return
   endif
   nb = size(mesh%blocks, kind=I4P)
   if (nb == 0_I4P) then
      call fail('the mesh has no blocks', iostat, iomsg)
      return
   endif
   ndims = count(.not. mesh%null_axis, kind=I4P)
   if (ndims < 2_I4P) then
      call fail('los: a 1D mesh has no 2D image', iostat, iomsg)
      return
   endif
   if (ndims == 2_I4P) then
      self%flat = .true.
      self%normal = 0_I4P
      do a = 1_I4P, 3_I4P
         if (mesh%null_axis(a)) self%normal = a
      enddo
   else
      self%flat = .false.
      if (.not. present(axis)) then
         call fail('los: a 3D mesh needs an integration axis (x, y or z)', iostat, iomsg)
         return
      endif
      if (axis < 1_I4P .or. axis > 3_I4P) then
         call fail('los: axis must be 1, 2 or 3', iostat, iomsg)
         return
      endif
      self%normal = axis
   endif
   k = 0_I4P
   do a = 1_I4P, 3_I4P
      if (a == self%normal) cycle
      k = k + 1_I4P
      self%axes(k) = a
   enddo
   a1 = self%axes(1) ; a2 = self%axes(2)

   lo_all = huge(1.0_R8P)
   hi_all = -huge(1.0_R8P)
   h = huge(1.0_R8P)
   do b = 1_I4P, nb
      if (mesh%blocks(b)%kind == BLOCK_CURVILINEAR) then
         call fail('los: curvilinear blocks are not supported for line-of-sight integration', iostat, iomsg)
         return
      endif
      lo_all = min(lo_all, mesh%blocks(b)%lo)
      hi_all = max(hi_all, mesh%blocks(b)%hi)
      h = min(h, mesh%blocks(b)%spacing)
   enddo
   self%position = 0.5_R8P * (lo_all(self%normal) + hi_all(self%normal))
   self%lo = [lo_all(a1), lo_all(a2)]
   self%spacing = [h(a1), h(a2)]
   span = [hi_all(a1) - lo_all(a1), hi_all(a2) - lo_all(a2)]
   self%n = max(1_I4P, nint(span / self%spacing, I4P))
   if (present(points)) then
      ncap = points
      if (ncap > 0_I4P .and. maxval(self%n) > ncap) then
         mult = (maxval(self%n) + ncap - 1_I4P) / ncap
         self%spacing = self%spacing * real(mult, R8P)
         self%n = max(1_I4P, nint(span / self%spacing, I4P))
      endif
   endif
   if (allocated(self%cut)) deallocate(self%cut)
   if (allocated(self%below)) deallocate(self%below)
   if (allocated(self%values)) deallocate(self%values)
   allocate(self%cut(nb), self%below(nb), self%values(self%n(1), self%n(2)))
   self%cut = .true.
   self%below = .false.
   self%values = 0.0_R8P
   endsubroutine plan_los

   pure function window_los(self, block) result(w)
   !< Stored cells of `block` needed for LOS integration (interior along normal, interior + 1 ghost along image axes).
   class(mesh_plane), intent(in) :: self   !< Planned LOS plane.
   type(mesh_block),  intent(in) :: block  !< Block.
   integer(I4P)                  :: w(2,3) !< First and last stored cell per axis.
   integer(I4P)                  :: st(3), a, k !< Stored counts, axis.

   st = block%stored()
   do a = 1_I4P, 3_I4P
      if (a == self%normal) then
         if (self%flat) then
            k = block%middle(a)
            w(1, a) = k ; w(2, a) = k
         else
            w(1, a) = block%ghosts(1, a) + 1_I4P
            w(2, a) = block%ghosts(1, a) + block%cells(a)
         endif
      else
         w(1, a) = max(1_I4P, block%ghosts(1, a))
         w(2, a) = min(st(a), block%ghosts(1, a) + block%cells(a) + 1_I4P)
      endif
   enddo
   endfunction window_los

   pure subroutine compute_los_slab(self, block, v, layers, v_lo, slab)
   !< Integrate `v` on `block` along `self%normal` into an independent 2D slab `(0:nc1+1, 0:nc2+1)` (thread-safe).
   class(mesh_plane),      intent(in)           :: self        !< LOS plane (read-only).
   type(mesh_block),       intent(in)           :: block       !< Block.
   real(R8P),              intent(in)           :: v(:,:,:)    !< Field values (full block or compact window).
   integer(I4P),           intent(in)           :: layers(2,3) !< Valid ghost layers of `v`.
   integer(I4P),           intent(in), optional :: v_lo(3)     !< Block index of `v(1,1,1)`.
   real(R8P), allocatable, intent(out)          :: slab(:,:)   !< Integrated 2D slab `(0:nc1+1, 0:nc2+1)`.
   integer(I4P)                                 :: off(3), sh(3), a1, a2, an, nc1, nc2, k0, k1
   integer(I4P)                                 :: lo1, hi1, lo2, hi2, i1, i2, iv, jv, ic(3), m
   real(R8P)                                    :: dm

   off = 0_I4P
   if (present(v_lo)) off = v_lo - 1_I4P
   sh = shape(v, kind=I4P)
   a1 = self%axes(1) ; a2 = self%axes(2) ; an = self%normal
   nc1 = block%cells(a1) ; nc2 = block%cells(a2)
   if (self%flat) then
      k0 = block%middle(an) ; k1 = k0
   else
      k0 = block%ghosts(1, an) + 1_I4P
      k1 = block%ghosts(1, an) + block%cells(an)
   endif
   lo1 = max(off(a1) + 1_I4P, block%ghosts(1, a1) + 1_I4P - layers(1, a1))
   hi1 = min(off(a1) + sh(a1), block%ghosts(1, a1) + block%cells(a1) + layers(2, a1))
   lo2 = max(off(a2) + 1_I4P, block%ghosts(1, a2) + 1_I4P - layers(1, a2))
   hi2 = min(off(a2) + sh(a2), block%ghosts(1, a2) + block%cells(a2) + layers(2, a2))

   allocate(slab(0:nc1 + 1_I4P, 0:nc2 + 1_I4P))
   slab = 0.0_R8P
   do m = k0, k1
      if (self%flat) then
         dm = 1.0_R8P
      elseif (block%kind == BLOCK_RECTILINEAR) then
         dm = block%nodes(m + 1_I4P, an) - block%nodes(m, an)
      else
         dm = block%spacing(an)
      endif
      ic(an) = m - off(an)
      do i2 = 0_I4P, nc2 + 1_I4P
         jv = min(max(block%ghosts(1, a2) + i2, lo2), hi2)
         ic(a2) = jv - off(a2)
         do i1 = 0_I4P, nc1 + 1_I4P
            iv = min(max(block%ghosts(1, a1) + i1, lo1), hi1)
            ic(a1) = iv - off(a1)
            slab(i1, i2) = slab(i1, i2) + v(ic(1), ic(2), ic(3)) * dm
         enddo
      enddo
   enddo
   endsubroutine compute_los_slab

   pure subroutine add_los_slab(self, block, layers, slab)
   !< Upsample a precomputed 2D LOS slab `(0:nc1+1, 0:nc2+1)` and accumulate into `self%values`.
   class(mesh_plane), intent(inout) :: self        !< LOS plane.
   type(mesh_block),  intent(in)    :: block       !< Block.
   integer(I4P),      intent(in)    :: layers(2,3) !< Valid ghost layers.
   real(R8P),         intent(in)    :: slab(0:,0:) !< Precomputed 2D slab `(0:nc1+1, 0:nc2+1)`.
   integer(I4P)                     :: a1, a2, nc1, nc2, i1, i2, kv, m, c, nb
   integer(I4P)                     :: rep1, rep2, i0, j0, nx_b, p1, p2, s1, s2
   real(R8P), allocatable           :: u1(:,:)
   real(R8P)                        :: t, wt, x1, x2, r1, r2
   logical                          :: exact_amr

   a1 = self%axes(1) ; a2 = self%axes(2)
   nc1 = block%cells(a1) ; nc2 = block%cells(a2)
   exact_amr = block%kind /= BLOCK_RECTILINEAR
   if (exact_amr) then
      r1 = block%spacing(a1) / self%spacing(1)
      r2 = block%spacing(a2) / self%spacing(2)
      rep1 = max(1_I4P, nint(r1, I4P))
      rep2 = max(1_I4P, nint(r2, I4P))
      exact_amr = abs(r1 - real(rep1, R8P)) <= 1.0e-6_R8P * max(1.0_R8P, r1) .and. &
                  abs(r2 - real(rep2, R8P)) <= 1.0e-6_R8P * max(1.0_R8P, r2)
   endif

   if (exact_amr) then
      i0 = nint((block%lo(a1) - self%lo(1)) / self%spacing(1), I4P)
      j0 = nint((block%lo(a2) - self%lo(2)) / self%spacing(2), I4P)
      nx_b = nc1 * rep1
      allocate(u1(nx_b, 0:nc2 + 1_I4P))
      if (rep1 == 1_I4P) then
         u1(1:nc1, :) = slab(1:nc1, :)
      else
         do i2 = 0_I4P, nc2 + 1_I4P
            do c = 1_I4P, nc1
               do m = 0_I4P, rep1 - 1_I4P
                  t = (real(m, R8P) + 0.5_R8P) / real(rep1, R8P) - 0.5_R8P
                  nb = merge(c + 1_I4P, c - 1_I4P, t > 0.0_R8P)
                  wt = abs(t)
                  u1((c - 1_I4P) * rep1 + m + 1_I4P, i2) = (1.0_R8P - wt) * slab(c, i2) + wt * slab(nb, i2)
               enddo
            enddo
         enddo
      endif
      if (rep2 == 1_I4P) then
         do c = 1_I4P, nc2
            kv = j0 + c
            if (kv < 1_I4P .or. kv > self%n(2)) cycle
            do i1 = 1_I4P, nx_b
               p1 = i0 + i1
               if (p1 >= 1_I4P .and. p1 <= self%n(1)) self%values(p1, kv) = self%values(p1, kv) + u1(i1, c)
            enddo
         enddo
      else
         do c = 1_I4P, nc2
            do m = 0_I4P, rep2 - 1_I4P
               kv = j0 + (c - 1_I4P) * rep2 + m + 1_I4P
               if (kv < 1_I4P .or. kv > self%n(2)) cycle
               t = (real(m, R8P) + 0.5_R8P) / real(rep2, R8P) - 0.5_R8P
               nb = merge(c + 1_I4P, c - 1_I4P, t > 0.0_R8P)
               wt = abs(t)
               do i1 = 1_I4P, nx_b
                  p1 = i0 + i1
                  if (p1 >= 1_I4P .and. p1 <= self%n(1)) then
                     self%values(p1, kv) = self%values(p1, kv) + (1.0_R8P - wt) * u1(i1, c) + wt * u1(i1, nb)
                  endif
               enddo
            enddo
         enddo
      endif
   else
      do p2 = 1_I4P, self%n(2)
         x2 = self%lo(2) + (real(p2, R8P) - 0.5_R8P) * self%spacing(2)
         if (x2 < block%lo(a2) - ROUND_OFF * block%spacing(a2) .or. &
             x2 > block%hi(a2) + ROUND_OFF * block%spacing(a2)) cycle
         call find_cell(block, a2, x2, min(layers(:, a2), 1_I4P), i2, s2, r2)
         i2 = min(max(i2 - block%ghosts(1, a2), 0_I4P), nc2 + 1_I4P)
         s2 = min(max(s2 - block%ghosts(1, a2), 0_I4P), nc2 + 1_I4P)
         do p1 = 1_I4P, self%n(1)
            x1 = self%lo(1) + (real(p1, R8P) - 0.5_R8P) * self%spacing(1)
            if (x1 < block%lo(a1) - ROUND_OFF * block%spacing(a1) .or. &
                x1 > block%hi(a1) + ROUND_OFF * block%spacing(a1)) cycle
            call find_cell(block, a1, x1, min(layers(:, a1), 1_I4P), i1, s1, r1)
            i1 = min(max(i1 - block%ghosts(1, a1), 0_I4P), nc1 + 1_I4P)
            s1 = min(max(s1 - block%ghosts(1, a1), 0_I4P), nc1 + 1_I4P)
            self%values(p1, p2) = self%values(p1, p2) + &
               (1.0_R8P - r1) * ((1.0_R8P - r2) * slab(i1, i2) + r2 * slab(i1, s2)) + &
               r1             * ((1.0_R8P - r2) * slab(s1, i2) + r2 * slab(s1, s2))
         enddo
      enddo
   endif
   endsubroutine add_los_slab

   pure subroutine accumulate_los(self, block, v, layers, v_lo)
   !< Integrate `v` on `block` along `self%normal` and add its 2nd-order upsampled contribution to `self%values`.
   class(mesh_plane), intent(inout)        :: self        !< LOS plane.
   type(mesh_block),  intent(in)           :: block       !< Block.
   real(R8P),         intent(in)           :: v(:,:,:)    !< Field values (full block or compact window).
   integer(I4P),      intent(in)           :: layers(2,3) !< Valid ghost layers of `v`.
   integer(I4P),      intent(in), optional :: v_lo(3)     !< Block index of `v(1,1,1)`.
   real(R8P), allocatable                  :: slab(:,:)

   call self%compute_los_slab(block, v, layers, v_lo, slab)
   call self%add_los_slab(block, layers, slab)
   endsubroutine accumulate_los

   pure subroutine mirror(self, axis, odd, iostat, iomsg)
   !< Reflect the plane about the low face of `axis` (must be one of `self%axes`); `odd=.true.` negates mirrored half.
   class(mesh_plane),             intent(inout)        :: self   !< Plane.
   integer(I4P),                  intent(in)           :: axis   !< Mesh axis (1=x, 2=y, 3=z) to mirror across.
   logical,                       intent(in), optional :: odd    !< Odd reflection (negate mirrored half); default even.
   integer(I4P),                  intent(out), optional :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out), optional :: iomsg  !< Error message.
   real(R8P), allocatable                              :: full(:,:) !< Mirrored values.
   real(R8P)                                           :: sgn    !< +1 even, -1 odd.
   integer(I4P)                                        :: k, n1, n2, i, j !< Counters.

   if (present(iostat)) iostat = 0_I4P
   if (present(iomsg)) iomsg = ''
   if (.not. allocated(self%values)) then
      if (present(iostat)) iostat = 1_I4P
      if (present(iomsg)) iomsg = 'mirror: plane has no values'
      return
   endif
   k = 0_I4P
   if (axis == self%axes(1)) k = 1_I4P
   if (axis == self%axes(2)) k = 2_I4P
   if (k == 0_I4P) then
      if (present(iostat)) iostat = 1_I4P
      if (present(iomsg)) iomsg = 'mirror: axis '//AXIS_NAME(min(max(axis, 1_I4P), 3_I4P))//' is not an axis of the plane'
      return
   endif
   sgn = 1.0_R8P
   if (present(odd)) then
      if (odd) sgn = -1.0_R8P
   endif
   n1 = self%n(1) ; n2 = self%n(2)
   if (k == 1_I4P) then
      allocate(full(2_I4P * n1, n2))
      do j = 1_I4P, n2
         do i = 1_I4P, n1
            full(i, j) = sgn * self%values(n1 - i + 1_I4P, j)
            full(n1 + i, j) = self%values(i, j)
         enddo
      enddo
      self%lo(1) = self%lo(1) - real(n1, R8P) * self%spacing(1)
      self%n(1) = 2_I4P * n1
   else
      allocate(full(n1, 2_I4P * n2))
      do j = 1_I4P, n2
         do i = 1_I4P, n1
            full(i, j) = sgn * self%values(i, n2 - j + 1_I4P)
            full(i, n2 + j) = self%values(i, j)
         enddo
      enddo
      self%lo(2) = self%lo(2) - real(n2, R8P) * self%spacing(2)
      self%n(2) = 2_I4P * n2
   endif
   call move_alloc(full, self%values)
   endsubroutine mirror

   !--- Oblique 3D plane -----------------------------------------------------------------------------------------------

   pure subroutine plan_oblique(self, mesh, origin, normal, iostat, iomsg, nu, nv, u_hint, width, height)
   !< Build orthonormal `(u_axis, v_axis, normal)` frame, cull intersecting blocks, and allocate `values(nu, nv) = NaN`.
   class(mesh_oblique_plane),     intent(inout)        :: self      !< Oblique plane.
   type(mesh_object),             intent(in)           :: mesh      !< Mesh.
   real(R8P),                     intent(in)           :: origin(3) !< Plane center.
   real(R8P),                     intent(in)           :: normal(3) !< Plane normal (non-zero).
   integer(I4P),                  intent(out)          :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg     !< Error message.
   integer(I4P),                  intent(in), optional :: nu, nv    !< Sample resolution (default 128).
   real(R8P),                     intent(in), optional :: u_hint(3) !< Optional hint vector for `u_axis`.
   real(R8P),                     intent(in), optional :: width     !< Extent along `u_axis` (default tight mesh projection).
   real(R8P),                     intent(in), optional :: height    !< Extent along `v_axis` (default tight mesh projection).
   real(R8P)                                           :: nrm, nn(3), uh(3), uu(3), vv(3) !< Frame vectors.
   real(R8P)                                           :: mlo(3), mhi(3), corner(3), rel(3) !< Mesh corners.
   real(R8P)                                           :: umin, umax, vmin, vmax, smin, smax, s !< Projections.
   real(R8P)                                           :: w_u, h_v, tol !< Extents & tolerance.
   integer(I4P)                                        :: nb, b, cx, cy, cz, n1, n2 !< Counters.

   iostat = 0_I4P
   iomsg = ''
   if (.not. allocated(mesh%blocks)) then
      call fail('oblique plane: mesh has no blocks', iostat, iomsg)
      return
   endif
   nb = size(mesh%blocks, kind=I4P)
   if (nb < 1_I4P) then
      call fail('oblique plane: mesh has no blocks', iostat, iomsg)
      return
   endif
   if (any(.not. ieee_is_finite(origin)) .or. any(.not. ieee_is_finite(normal))) then
      call fail('oblique plane: origin and normal must be finite', iostat, iomsg)
      return
   endif
   nrm = sqrt(dot_product(normal, normal))
   if (nrm <= 1.0e-30_R8P) then
      call fail('oblique plane: normal vector is zero', iostat, iomsg)
      return
   endif
   nn = normal / nrm

   ! Build orthonormal basis (uu, vv, nn)
   if (present(u_hint)) then
      uh = u_hint - dot_product(u_hint, nn) * nn
   else
      if (abs(nn(1)) < 0.9_R8P) then
         uh = [1.0_R8P, 0.0_R8P, 0.0_R8P] - nn(1) * nn
      else
         uh = [0.0_R8P, 1.0_R8P, 0.0_R8P] - nn(2) * nn
      endif
   endif
   nrm = sqrt(dot_product(uh, uh))
   if (nrm <= 1.0e-30_R8P) then
      if (abs(nn(1)) < 0.9_R8P) then
         uh = [1.0_R8P, 0.0_R8P, 0.0_R8P] - nn(1) * nn
      else
         uh = [0.0_R8P, 1.0_R8P, 0.0_R8P] - nn(2) * nn
      endif
      nrm = sqrt(dot_product(uh, uh))
   endif
   uu = uh / nrm
   vv = [nn(2) * uu(3) - nn(3) * uu(2), nn(3) * uu(1) - nn(1) * uu(3), nn(1) * uu(2) - nn(2) * uu(1)]

   self%origin = origin
   self%normal = nn
   self%u_axis = uu
   self%v_axis = vv

   ! Cull blocks whose AABB straddles the infinite plane (signed distance min <= tol and max >= -tol)
   if (allocated(self%cut)) deallocate(self%cut)
   allocate(self%cut(nb))
   self%cut = .false.
   umin = huge(1.0_R8P) ; umax = -huge(1.0_R8P)
   vmin = huge(1.0_R8P) ; vmax = -huge(1.0_R8P)
   do b = 1_I4P, nb
      mlo = mesh%blocks(b)%lo
      mhi = mesh%blocks(b)%hi
      tol = ROUND_OFF * maxval(mesh%blocks(b)%spacing)
      smin = huge(1.0_R8P)
      smax = -huge(1.0_R8P)
      do cz = 0_I4P, 1_I4P
         do cy = 0_I4P, 1_I4P
            do cx = 0_I4P, 1_I4P
               corner = [merge(mhi(1), mlo(1), cx == 1_I4P), &
                         merge(mhi(2), mlo(2), cy == 1_I4P), &
                         merge(mhi(3), mlo(3), cz == 1_I4P)]
               s = dot_product(corner - origin, nn)
               smin = min(smin, s)
               smax = max(smax, s)
            enddo
         enddo
      enddo
      if (smin <= tol .and. smax >= -tol) then
         self%cut(b) = .true.
         do cz = 0_I4P, 1_I4P
            do cy = 0_I4P, 1_I4P
               do cx = 0_I4P, 1_I4P
                  corner = [merge(mhi(1), mlo(1), cx == 1_I4P), &
                            merge(mhi(2), mlo(2), cy == 1_I4P), &
                            merge(mhi(3), mlo(3), cz == 1_I4P)]
                  rel = corner - origin
                  umin = min(umin, dot_product(rel, uu))
                  umax = max(umax, dot_product(rel, uu))
                  vmin = min(vmin, dot_product(rel, vv))
                  vmax = max(vmax, dot_product(rel, vv))
               enddo
            enddo
         enddo
      endif
   enddo
   if (.not. any(self%cut)) then
      call fail('oblique plane: plane does not intersect any mesh block', iostat, iomsg)
      return
   endif

   if (present(width)) then
      w_u = width
      umin = -0.5_R8P * w_u
      umax =  0.5_R8P * w_u
   else
      w_u = max(umax - umin, 1.0e-12_R8P)
   endif
   if (present(height)) then
      h_v = height
      vmin = -0.5_R8P * h_v
      vmax =  0.5_R8P * h_v
   else
      h_v = max(vmax - vmin, 1.0e-12_R8P)
   endif
   if (w_u <= 0.0_R8P .or. h_v <= 0.0_R8P) then
      call fail('oblique plane: width and height must be positive', iostat, iomsg)
      return
   endif

   n1 = 128_I4P ; if (present(nu)) n1 = nu
   n2 = 128_I4P ; if (present(nv)) n2 = nv
   if (n1 < 1_I4P .or. n2 < 1_I4P) then
      call fail('oblique plane: nu and nv must be >= 1', iostat, iomsg)
      return
   endif
   self%n = [n1, n2]
   self%lo = [umin, vmin]
   self%spacing = [w_u / real(n1, R8P), h_v / real(n2, R8P)]
   if (allocated(self%values)) deallocate(self%values)
   allocate(self%values(n1, n2))
   self%values = ieee_value(1.0_R8P, ieee_quiet_nan)
   endsubroutine plan_oblique

   pure function point_oblique(self, iu, iv) result(p)
   !< 3D coordinates of oblique-plane pixel `(iu, iv)`.
   class(mesh_oblique_plane), intent(in) :: self   !< Oblique plane.
   integer(I4P),              intent(in) :: iu, iv !< 1-based pixel indices.
   real(R8P)                             :: p(3)   !< 3D point.
   real(R8P)                             :: u, v   !< Local plane coordinates.

   u = self%lo(1) + (real(iu, R8P) - 0.5_R8P) * self%spacing(1)
   v = self%lo(2) + (real(iv, R8P) - 0.5_R8P) * self%spacing(2)
   p = self%origin + u * self%u_axis + v * self%v_axis
   endfunction point_oblique

   pure function window_oblique(self, block) result(w)
   !< Stored cell window `(2, 3)` needed from `block` for oblique plane sampling (interior + 1 ghost).
   class(mesh_oblique_plane), intent(in) :: self   !< Oblique plane.
   type(mesh_block),          intent(in) :: block  !< Block.
   integer(I4P)                          :: w(2,3) !< First and last stored cell per axis.
   integer(I4P)                          :: n(3), g1(3), c(3), a !< Sizes.

   n = block%stored()
   g1 = block%ghosts(1, :)
   c = block%cells
   do a = 1_I4P, 3_I4P
      w(1, a) = max(1_I4P, g1(a))
      w(2, a) = min(n(a), g1(a) + c(a) + 1_I4P)
   enddo
   endfunction window_oblique

   subroutine paint_oblique(self, block, v, layers, v_lo)
   !< Paint trilinearly interpolated values from `block` onto all oblique-plane pixels inside `block`'s AABB.
   class(mesh_oblique_plane), intent(inout)        :: self        !< Oblique plane.
   type(mesh_block),          intent(in)           :: block       !< Block.
   real(R8P),                 intent(in)           :: v(:,:,:)    !< Field values in window.
   integer(I4P),              intent(in)           :: layers(2,3) !< Valid ghost layers.
   integer(I4P),              intent(in), optional :: v_lo(3)     !< Lower block index of `v(1,1,1)`.
   integer(I4P)                                    :: off(3), iu, iv, c(3), o(3), a !< Indices.
   integer(I4P)                                    :: ci(3), oi(3), lim(3), i, j, k !< Clamped indices.
   real(R8P)                                       :: p(3), t(3), tol(3), val       !< Point, weights, value.
   real(R8P)                                       :: v00, v10, v01, v11, v0, v1    !< Trilinear scratch.

   off = 0_I4P
   if (present(v_lo)) off = v_lo - 1_I4P
   lim = shape(v, kind=I4P)
   tol = ROUND_OFF * block%spacing

   !$omp parallel do default(none) if(self%n(1) * self%n(2) >= 65536_I4P) &
   !$omp shared(self, block, v, layers, off, lim, tol) &
   !$omp private(iv, iu, p, val, a, c, o, t, ci, oi, i, j, k, v00, v10, v01, v11, v0, v1) schedule(static)
   do iv = 1_I4P, self%n(2)
      do iu = 1_I4P, self%n(1)
         p = self%point(iu, iv)
         if (any(p < block%lo - tol) .or. any(p > block%hi + tol)) cycle
         if (block%kind == BLOCK_CURVILINEAR .and. allocated(block%xyz)) then
            call eval_curvilinear_point(block, v, off, lim, p, val)
            if (ieee_is_finite(val)) self%values(iu, iv) = val
         else
            do a = 1_I4P, 3_I4P
               call find_cell(block, a, p(a), min(layers(:, a), 1_I4P), c(a), o(a), t(a))
               ci(a) = min(max(c(a) - off(a), 1_I4P), lim(a))
               oi(a) = min(max(o(a) - off(a), 1_I4P), lim(a))
            enddo
            i = ci(1) ; j = ci(2) ; k = ci(3)
            v00 = (1.0_R8P - t(1)) * v(i, j, k)      + t(1) * v(oi(1), j, k)
            v10 = (1.0_R8P - t(1)) * v(i, oi(2), k)  + t(1) * v(oi(1), oi(2), k)
            v01 = (1.0_R8P - t(1)) * v(i, j, oi(3))  + t(1) * v(oi(1), j, oi(3))
            v11 = (1.0_R8P - t(1)) * v(i, oi(2), oi(3)) + t(1) * v(oi(1), oi(2), oi(3))
            v0 = (1.0_R8P - t(2)) * v00 + t(2) * v10
            v1 = (1.0_R8P - t(2)) * v01 + t(2) * v11
            self%values(iu, iv) = (1.0_R8P - t(3)) * v0 + t(3) * v1
         endif
      enddo
   enddo
   !$omp end parallel do
   endsubroutine paint_oblique

   pure subroutine eval_curvilinear_point(block, v, off, lim, p, val)
   !< Nearest-cell trilinear evaluation of `p(3)` inside a curvilinear block (returns NaN if outside).
   type(mesh_block), intent(in)  :: block    !< Curvilinear block.
   real(R8P),        intent(in)  :: v(:,:,:) !< Windowed field values.
   integer(I4P),     intent(in)  :: off(3), lim(3) !< Window offset & shape.
   real(R8P),        intent(in)  :: p(3)     !< Query point.
   real(R8P),        intent(out) :: val      !< Interpolated value (or NaN).
   integer(I4P)                  :: i, j, k, g1(3), nc(3), it, ii, jj, kk !< Counters.
   real(R8P)                     :: clo(3), chi(3), xi(3), f(3), jac(3,3), dxi(3), det !< Newton state.
   real(R8P)                     :: c000(3), c100(3), c010(3), c110(3), c001(3), c101(3), c011(3), c111(3) !< Corners.
   logical                       :: hit

   val = ieee_value(1.0_R8P, ieee_quiet_nan)
   g1 = block%ghosts(1, :)
   nc = block%cells
   do k = g1(3) + 1_I4P, g1(3) + nc(3)
      do j = g1(2) + 1_I4P, g1(2) + nc(2)
         do i = g1(1) + 1_I4P, g1(1) + nc(1)
            c000 = block%xyz(:, i,        j,        k       )
            c100 = block%xyz(:, i + 1_I4P, j,        k       )
            c010 = block%xyz(:, i,        j + 1_I4P, k       )
            c110 = block%xyz(:, i + 1_I4P, j + 1_I4P, k       )
            c001 = block%xyz(:, i,        j,        k + 1_I4P)
            c101 = block%xyz(:, i + 1_I4P, j,        k + 1_I4P)
            c011 = block%xyz(:, i,        j + 1_I4P, k + 1_I4P)
            c111 = block%xyz(:, i + 1_I4P, j + 1_I4P, k + 1_I4P)
            clo = min(min(min(c000, c100), min(c010, c110)), min(min(c001, c101), min(c011, c111)))
            chi = max(max(max(c000, c100), max(c010, c110)), max(max(c001, c101), max(c011, c111)))
            if (any(p < clo - 1.0e-10_R8P) .or. any(p > chi + 1.0e-10_R8P)) cycle
            xi = 0.5_R8P
            hit = .false.
            do it = 1_I4P, 8_I4P
               call hex_map(c000, c100, c010, c110, c001, c101, c011, c111, xi, f, jac)
               f = f - p
               if (dot_product(f, f) < 1.0e-22_R8P) then
                  hit = .true.
                  exit
               endif
               call solve3x3(jac, -f, dxi, det)
               if (abs(det) <= 1.0e-30_R8P) exit
               xi = xi + dxi
               if (any(xi < -0.5_R8P) .or. any(xi > 1.5_R8P)) exit
            enddo
            if (hit .and. all(xi >= -1.0e-6_R8P) .and. all(xi <= 1.0_R8P + 1.0e-6_R8P)) then
               ii = min(max(i - off(1), 1_I4P), lim(1))
               jj = min(max(j - off(2), 1_I4P), lim(2))
               kk = min(max(k - off(3), 1_I4P), lim(3))
               val = v(ii, jj, kk)
               return
            endif
         enddo
      enddo
   enddo
   endsubroutine eval_curvilinear_point

   pure subroutine hex_map(c000, c100, c010, c110, c001, c101, c011, c111, xi, x, jac)
   !< Trilinear hexahedron map `x(xi)` and its 3x3 Jacobian `dx/dxi`.
   real(R8P), intent(in)  :: c000(3), c100(3), c010(3), c110(3), c001(3), c101(3), c011(3), c111(3), xi(3)
   real(R8P), intent(out) :: x(3), jac(3,3)
   real(R8P)              :: u, v, w, um, vm, wm

   u = xi(1) ; v = xi(2) ; w = xi(3)
   um = 1.0_R8P - u ; vm = 1.0_R8P - v ; wm = 1.0_R8P - w
   x = um * vm * wm * c000 + u * vm * wm * c100 + um * v * wm * c010 + u * v * wm * c110 + &
       um * vm * w  * c001 + u * vm * w  * c101 + um * v * w  * c011 + u * v * w  * c111
   jac(:, 1) = vm * wm * (c100 - c000) + v * wm * (c110 - c010) + vm * w * (c101 - c001) + v * w * (c111 - c011)
   jac(:, 2) = um * wm * (c010 - c000) + u * wm * (c110 - c100) + um * w * (c011 - c001) + u * w * (c111 - c101)
   jac(:, 3) = um * vm * (c001 - c000) + u * vm * (c101 - c100) + um * v * (c011 - c010) + u * v * (c111 - c110)
   endsubroutine hex_map
endmodule foresight_mesh_slice
