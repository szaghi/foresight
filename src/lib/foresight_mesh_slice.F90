!< foresight_mesh_slice, the values of a mesh on a plane.
module foresight_mesh_slice
!< foresight_mesh_slice, the values of a mesh on a plane.
!<
!< A plane normal to an axis (or the plane of a 2D run, its null axis the normal) cuts some blocks, of different spacings
!< with refinement. Their values are composed on one uniform grid of points, at the finest spacing of the blocks cut (or
!< a coarser one, to keep within a number of points):
!<
!< - a point takes the value of the block it is in. In a cell of that block the value is interpolated linearly between the
!<   cell's centre and its neighbours', ghosts included, along the two axes of the plane and along its normal: second
!<   order, and continuous across blocks of one level. A point at a cell's centre takes its value exactly;
!< - where the neighbour is missing (no ghosts at a block's face) the cell's own value is taken, constant up to the face;
!< - a 2D run's plane is its middle layer of cells, as they are;
!< - a point in no block is NaN.
!<
!< The work is done block by block: `plan` finds the blocks cut and sizes the grid, `paint` adds the values of one block,
!< so that a caller reads and computes only what the plane needs. `slice_field` does all of it for a field in memory.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_quiet_nan, ieee_value
use foresight_format, only : int_str
use foresight_mesh, only : BLOCK_CURVILINEAR, BLOCK_RECTILINEAR, mesh_block, mesh_object
use penf, only : I4P, I8P, R8P

implicit none
private
public :: find_cell
public :: MAX_POINTS
public :: mesh_plane
public :: slice_field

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
      procedure, pass(self) :: plan  !< Find the blocks cut and size the grid.
      procedure, pass(self) :: paint !< Add the values of a block.
      procedure, pass(self) :: x     !< Coordinates of the points along one of the plane's axes.
endtype mesh_plane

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
      if (mesh%blocks(b)%kind == BLOCK_CURVILINEAR) then
         call fail('the block '//trim(mesh%blocks(b)%name)//' is curvilinear: not sliced yet', iostat, iomsg)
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

   ! the blocks: those the plane is inside of or at the low face of, and those it touches at their high face (seen where
   ! nothing lies above)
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

   ! the grid, at the finest spacing of the blocks cut or a multiple of it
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
      ! the finest spacing, unless the points have to fit the extent: a coarser grid, faces at no regular distance
      if (k > 1_I4P .or. abs(self%n(a) * self%spacing(a) - (high(a) - self%lo(a))) > 1.0e-6_R8P * self%spacing(a)) &
         self%spacing(a) = (high(a) - self%lo(a)) / real(self%n(a), R8P)
   enddo
   if (allocated(self%values)) deallocate(self%values)
   allocate(self%values(self%n(1), self%n(2)))
   self%values = ieee_value(1.0_R8P, ieee_quiet_nan)
   endsubroutine plan

   pure subroutine paint(self, block, v, layers)
   !< Add the values `v` of a block cut by the plane: of its cells stored, of which `layers` ghost layers hold a value.
   class(mesh_plane), intent(inout) :: self        !< Plane.
   type(mesh_block),  intent(in)    :: block       !< Block.
   real(R8P),         intent(in)    :: v(:,:,:)    !< Values at the cell centres, ghosts included.
   integer(I4P),      intent(in)    :: layers(2,3) !< Ghost layers of `v` that can be used.
   integer(I4P)                     :: c, o        !< Cell a point is in, its neighbour on the side of the point.
   integer(I4P), allocatable        :: ca(:), oa(:) !< The same along the first axis, for each point.
   real(R8P),    allocatable        :: ta(:)       !< Weight of the neighbour, for each point.
   real(R8P),    allocatable        :: layer(:,:)  !< Values of the block on the plane, at its cells' centres.
   real(R8P)                        :: t           !< Weight of the neighbour.
   integer(I4P)                     :: first(2), last(2) !< Points in the block.
   integer(I4P)                     :: i, j, a     !< Counters.
   real(R8P)                        :: p, q        !< Values of two rows.

   do a = 1_I4P, 2_I4P
      first(a) = max(1_I4P, ceiling((block%lo(self%axes(a)) - self%lo(a)) / self%spacing(a) + 0.5_R8P - 1.0e-6_R8P, I4P))
      last(a) = min(self%n(a), &
                    ceiling((block%hi(self%axes(a)) - self%lo(a)) / self%spacing(a) + 0.5_R8P - 1.0e-6_R8P, I4P) - 1_I4P)
   enddo
   if (any(first > last)) return
   if (self%flat) then
      ! the middle layer stored: the one of a run with one cell along its null axis
      c = (block%cells(self%normal) + sum(block%ghosts(:, self%normal))) / 2_I4P + 1_I4P
      o = c
      t = 0.0_R8P
   else
      call find_cell(block, self%normal, self%position, layers(:, self%normal), c, o, t)
   endif
   select case (self%normal)
   case (1_I4P)
      layer = v(c, :, :)
      if (t > 0.0_R8P) layer = (1.0_R8P - t) * layer + t * v(o, :, :)
   case (2_I4P)
      layer = v(:, c, :)
      if (t > 0.0_R8P) layer = (1.0_R8P - t) * layer + t * v(:, o, :)
   case default
      layer = v(:, :, c)
      if (t > 0.0_R8P) layer = (1.0_R8P - t) * layer + t * v(:, :, o)
   endselect
   allocate(ca(first(1):last(1)), oa(first(1):last(1)), ta(first(1):last(1)))
   do i = first(1), last(1)
      call find_cell(block, self%axes(1), self%lo(1) + (real(i, R8P) - 0.5_R8P) * self%spacing(1), &
                     layers(:, self%axes(1)), ca(i), oa(i), ta(i))
   enddo
   do j = first(2), last(2)
      call find_cell(block, self%axes(2), self%lo(2) + (real(j, R8P) - 0.5_R8P) * self%spacing(2), &
                     layers(:, self%axes(2)), c, o, t)
      do i = first(1), last(1)
         ! a neighbour of weight 0 is not read: it may hold no value (NaN)
         p = layer(ca(i), c)
         if (ta(i) > 0.0_R8P) p = (1.0_R8P - ta(i)) * p + ta(i) * layer(oa(i), c)
         if (t > 0.0_R8P) then
            q = layer(ca(i), o)
            if (ta(i) > 0.0_R8P) q = (1.0_R8P - ta(i)) * q + ta(i) * layer(oa(i), o)
            p = (1.0_R8P - t) * p + t * q
         endif
         self%values(i, j) = p
      enddo
   enddo
   endsubroutine paint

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
   !< The cell `c` the position `p` is in along `axis` of a block, its neighbour `o` on the side of `p`, and the weight `t`
   !< of the neighbour in the value interpolated linearly between their centres: 0 at the centre of `c`, and where the
   !< neighbour holds no value (`layers` ghost layers of the block do).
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

   subroutine slice_field(mesh, field, plane, normal, position, points, iostat, iomsg)
   !< The values of a field in memory on a plane.
   type(mesh_object),             intent(in)           :: mesh     !< Mesh.
   character(len=*),              intent(in)           :: field    !< Field.
   type(mesh_plane),              intent(inout)        :: plane    !< Plane, its values.
   integer(I4P),                  intent(in), optional :: normal   !< Axis normal to it.
   real(R8P),                     intent(in), optional :: position !< Position along it.
   integer(I4P),                  intent(in), optional :: points   !< Most points along an axis.
   integer(I4P),                  intent(out)          :: iostat   !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg    !< What is wrong.
   integer(I4P)                                        :: b, f     !< Counters.
   integer(I4P)                                        :: pass     !< Blocks only touched first.

   call plane%plan(mesh, normal, position, points, iostat, iomsg)
   if (iostat /= 0_I4P) return
   f = mesh%field_index(field)
   if (f == 0_I4P) then
      call fail('no field '//trim(field)//' in the mesh: '//mesh%names_list(), iostat, iomsg)
      return
   endif
   do pass = 1_I4P, 2_I4P
      do b = 1_I4P, size(mesh%blocks, kind=I4P)
         if (.not. plane%cut(b) .or. (plane%below(b) .neqv. pass == 1_I4P)) cycle
         if (.not. allocated(mesh%blocks(b)%fields(f)%v)) then
            call fail('the field '//trim(field)//' of the block '//int_str(int(b, I8P))//' is not in memory', iostat, iomsg)
            return
         endif
         call plane%paint(mesh%blocks(b), mesh%blocks(b)%fields(f)%v, mesh%blocks(b)%ghosts)
      enddo
   enddo
   endsubroutine slice_field

   pure subroutine fail(message, iostat, iomsg)
   !< Set an error.
   character(len=*),              intent(in)  :: message !< Message.
   integer(I4P),                  intent(out) :: iostat  !< 1.
   character(len=:), allocatable, intent(out) :: iomsg   !< Message.

   iostat = 1_I4P
   iomsg = message
   endsubroutine fail
endmodule foresight_mesh_slice
