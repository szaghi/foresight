!< foresight_surface, lean pure-Fortran STL and 2D `.loop` surface geometry with BVH distance and inside/outside masks.
module foresight_surface
!< foresight_surface, lean pure-Fortran STL and 2D `.loop` surface geometry with BVH distance and inside/outside masks.
!<
!< Implements decision D3=B: no external geometry library, ~500 LOC of pure Fortran providing:
!< - ASCII and IEEE little-endian binary STL loaders (`load_stl`, `load`),
!< - 2D polygon `.loop` loader (`load_loop`, `load`, compatible with FOSSIL/IRIS `.loop` files),
!< - axis-projected triangle silhouette (`projected_triangles`),
!< - exact triangle-plane meridian cut (`plane_cut`, `plane_contour`),
!< - flat AABB BVH-accelerated exact unsigned/signed distance (`unsigned_distance`, `signed_distance`),
!< - ray-casting inside/outside test (`inside`) and 2D body-skin grid mask (`mask_grid`).
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
use foresight_format, only : int_str
use penf, only : I2P, I4P, I8P, R4P, R8P

implicit none
private
public :: surface_object

integer(I4P), parameter :: BVH_LEAF_MAX = 8_I4P !< Maximum triangles per BVH leaf.

type :: bvh_node
   !< A node of the flat AABB bounding volume hierarchy.
   real(R8P)    :: lo(3) = 0.0_R8P  !< Bounding box minimum corner.
   real(R8P)    :: hi(3) = 0.0_R8P  !< Bounding box maximum corner.
   integer(I4P) :: left  = 0_I4P    !< Left child index (0 for leaf).
   integer(I4P) :: right = 0_I4P    !< Right child index (0 for leaf).
   integer(I4P) :: first = 0_I4P    !< First triangle in `tri_order` (leaf only).
   integer(I4P) :: count = 0_I4P    !< Triangle count (leaf only).
endtype bvh_node

type :: surface_object
   !< A 3D triangulated surface (STL) or 2D polygon set (`.loop`) with an internal AABB BVH.
   logical                     :: is_2d = .false.     !< True for 2D `.loop` geometry, false for 3D STL.
   integer(I4P)                :: n_triangles = 0_I4P !< Number of triangles (3D).
   real(R8P),      allocatable :: v(:,:,:)            !< Triangle vertices `(3, 3, n_triangles)`.
   real(R8P),      allocatable :: normals(:,:)        !< Unit facet normals `(3, n_triangles)`.
   real(R8P)                   :: lo(3) = 0.0_R8P     !< Bounding box minimum corner.
   real(R8P)                   :: hi(3) = 0.0_R8P     !< Bounding box maximum corner.
   integer(I4P)                :: n_loops = 0_I4P     !< Number of 2D loops.
   real(R8P),      allocatable :: loop_xy(:,:)        !< Concatenated 2D loop vertices `(2, n_pts)`.
   integer(I4P),   allocatable :: loop_start(:)       !< Start index in `loop_xy` per loop (`n_loops + 1`).
   type(bvh_node), allocatable :: bvh(:)              !< Flat AABB BVH nodes (`bvh(1)` is root).
   integer(I4P),   allocatable :: tri_order(:)        !< Permutation of `1:n_triangles` grouped by BVH leaves.
   contains
      procedure, pass(self) :: free                !< Release memory.
      procedure, pass(self) :: load                !< Auto-detect and load `.stl` or `.loop`.
      procedure, pass(self) :: load_stl            !< Load ASCII or binary STL.
      procedure, pass(self) :: load_loop           !< Load 2D `.loop` polygons.
      procedure, pass(self) :: set_triangles       !< Initialize from triangle array `(3, 3, n)` and build BVH.
      procedure, pass(self) :: set_loop            !< Initialize from a single 2D closed polygon `(2, n)`.
      procedure, pass(self) :: projected_triangles !< Project 3D triangles onto 2 axes `(2, 3, n)`.
      procedure, pass(self) :: plane_cut           !< Intersect 3D surface with axis-aligned plane `x_normal = pos`.
      procedure, pass(self) :: unsigned_distance   !< Exact Euclidean distance from point `p(3)` to surface.
      procedure, pass(self) :: inside              !< Whether point `p(3)` lies inside the closed body.
      procedure, pass(self) :: signed_distance     !< Signed distance (negative inside, positive outside).
      procedure, pass(self) :: mask_grid           !< 2D boolean mask where `signed_distance <= skin`.
endtype surface_object

contains
   pure subroutine free(self)
   !< Release all allocated geometry and BVH buffers.
   class(surface_object), intent(inout) :: self !< Surface.

   self%is_2d = .false.
   self%n_triangles = 0_I4P
   self%n_loops = 0_I4P
   self%lo = 0.0_R8P
   self%hi = 0.0_R8P
   if (allocated(self%v)) deallocate(self%v)
   if (allocated(self%normals)) deallocate(self%normals)
   if (allocated(self%loop_xy)) deallocate(self%loop_xy)
   if (allocated(self%loop_start)) deallocate(self%loop_start)
   if (allocated(self%bvh)) deallocate(self%bvh)
   if (allocated(self%tri_order)) deallocate(self%tri_order)
   endsubroutine free

   subroutine load(self, file, iostat, iomsg)
   !< Auto-detect format by extension (`.stl` vs `.loop`/curve) and load into `self`.
   class(surface_object),         intent(inout) :: self   !< Surface.
   character(len=*),              intent(in)    :: file   !< Input file path.
   integer(I4P),                  intent(out)   :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg  !< Error message.
   character(len=:), allocatable                :: ext    !< Lower-case extension.

   ext = lower_ext(file)
   if (ext == '.stl') then
      call self%load_stl(file, iostat, iomsg)
   else
      call self%load_loop(file, iostat, iomsg)
   endif
   endsubroutine load

   subroutine load_stl(self, file, iostat, iomsg)
   !< Load an ASCII or IEEE little-endian binary STL file into `self` and build its BVH.
   class(surface_object),         intent(inout) :: self     !< Surface.
   character(len=*),              intent(in)    :: file     !< STL path.
   integer(I4P),                  intent(out)   :: iostat   !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg    !< Error message.
   logical                                      :: exists   !< File exists.
   integer(I4P)                                 :: unit, ios !< Unit, IO status.
   integer(I8P)                                 :: fsize    !< File size in bytes.
   character(len=80)                            :: hdr      !< 80-byte binary header.
   integer(I4P)                                 :: ntri     !< Binary triangle count.
   integer(I8P)                                 :: expected !< Expected binary byte length.
   logical                                      :: is_bin   !< Binary STL flag.

   call self%free()
   iostat = 0_I4P
   iomsg = ''
   inquire(file=trim(file), exist=exists, size=fsize)
   if (.not. exists) then
      call fail(trim(file)//': no such file', iostat, iomsg)
      return
   endif
   is_bin = .false.
   if (fsize >= 84_I8P) then
      open(newunit=unit, file=trim(file), access='stream', form='unformatted', action='read', status='old', iostat=ios)
      if (ios /= 0_I4P) then
         call fail(trim(file)//': cannot open STL file', iostat, iomsg)
         return
      endif
      read(unit, iostat=ios) hdr, ntri
      close(unit)
      if (ios == 0_I4P .and. ntri >= 0_I4P) then
         expected = 84_I8P + 50_I8P * int(ntri, I8P)
         if (expected == fsize .and. ntri > 0_I4P) is_bin = .true.
      endif
   endif
   if (is_bin) then
      call read_binary_stl(self, trim(file), iostat, iomsg)
   else
      call read_ascii_stl(self, trim(file), iostat, iomsg)
   endif
   endsubroutine load_stl

   subroutine read_binary_stl(self, file, iostat, iomsg)
   !< Read IEEE little-endian binary STL (80-byte header + uint32 ntri + 50-byte triangle records).
   class(surface_object),         intent(inout) :: self      !< Surface.
   character(len=*),              intent(in)    :: file      !< File path.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   integer(I4P)                                 :: unit, ios, ntri, t !< Counters.
   character(len=80)                            :: hdr       !< Header.
   real(R4P)                                    :: fn(3), fv(3, 3) !< Single-precision facet normal & vertices.
   integer(I2P)                                 :: attr      !< 2-byte attribute count.
   real(R8P),        allocatable                :: verts(:,:,:) !< Double-precision vertices.

   iostat = 0_I4P
   iomsg = ''
   open(newunit=unit, file=file, access='stream', form='unformatted', action='read', status='old', iostat=ios)
   if (ios /= 0_I4P) then
      call fail(file//': cannot open binary STL', iostat, iomsg)
      return
   endif
   read(unit, iostat=ios) hdr, ntri
   if (ios /= 0_I4P .or. ntri < 1_I4P) then
      close(unit)
      call fail(file//': invalid binary STL header', iostat, iomsg)
      return
   endif
   allocate(verts(3, 3, ntri))
   do t = 1_I4P, ntri
      read(unit, iostat=ios) fn, fv, attr
      if (ios /= 0_I4P) then
         close(unit)
         call fail(file//': truncated binary STL at triangle '//int_str(int(t, I8P)), iostat, iomsg)
         return
      endif
      verts(:, :, t) = real(fv, R8P)
   enddo
   close(unit)
   call self%set_triangles(verts, iostat, iomsg)
   endsubroutine read_binary_stl

   subroutine read_ascii_stl(self, file, iostat, iomsg)
   !< Read an ASCII STL file (`vertex x y z` triples inside `facet ... endfacet`).
   class(surface_object),         intent(inout) :: self       !< Surface.
   character(len=*),              intent(in)    :: file       !< File path.
   integer(I4P),                  intent(out)   :: iostat     !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg      !< Error message.
   integer(I4P)                                 :: unit, ios, ntri, cap, iv !< Counters.
   character(len=512)                           :: line, trimmed !< Input line.
   character(len=32)                            :: kw         !< Leading keyword.
   real(R8P)                                    :: tri(3, 3)  !< Current triangle.
   real(R8P),        allocatable                :: buf(:,:,:), grown(:,:,:) !< Dynamic triangle buffer.

   iostat = 0_I4P
   iomsg = ''
   open(newunit=unit, file=file, status='old', action='read', iostat=ios)
   if (ios /= 0_I4P) then
      call fail(file//': cannot open ASCII STL', iostat, iomsg)
      return
   endif
   cap = 64_I4P
   ntri = 0_I4P
   iv = 0_I4P
   allocate(buf(3, 3, cap))
   do
      read(unit, '(A)', iostat=ios) line
      if (ios /= 0_I4P) exit
      trimmed = adjustl(line)
      if (len_trim(trimmed) < 6) cycle
      if (lower_word(trimmed(1:6)) == 'vertex') then
         iv = iv + 1_I4P
         read(trimmed, *, iostat=ios) kw, tri(1, iv), tri(2, iv), tri(3, iv)
         if (ios /= 0_I4P) then
            close(unit)
            call fail(file//': malformed ASCII STL vertex line', iostat, iomsg)
            return
         endif
         if (iv == 3_I4P) then
            if (ntri >= cap) then
               cap = 2_I4P * cap
               allocate(grown(3, 3, cap))
               grown(:, :, 1:ntri) = buf(:, :, 1:ntri)
               call move_alloc(grown, buf)
            endif
            ntri = ntri + 1_I4P
            buf(:, :, ntri) = tri
            iv = 0_I4P
         endif
      endif
   enddo
   close(unit)
   if (ntri < 1_I4P .or. iv /= 0_I4P) then
      call fail(file//': no complete triangles found in ASCII STL', iostat, iomsg)
      return
   endif
   call self%set_triangles(buf(:, :, 1:ntri), iostat, iomsg)
   endsubroutine read_ascii_stl

   subroutine load_loop(self, file, iostat, iomsg)
   !< Load a 2D `.loop` curve file (x y per line; `#` comments; blank lines separate closed loops).
   class(surface_object),         intent(inout) :: self      !< Surface.
   character(len=*),              intent(in)    :: file      !< Loop file path.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   logical                                      :: exists    !< File exists.
   integer(I4P)                                 :: unit, ios !< Unit, status.
   character(len=512)                           :: line, tr  !< Line buffer.
   real(R8P)                                    :: px, py    !< Parsed point.
   real(R8P),        allocatable                :: pts(:,:), gpts(:,:) !< Dynamic point buffer.
   integer(I4P),     allocatable                :: starts(:), gstarts(:) !< Loop starts.
   integer(I4P)                                 :: npts, cap, nl, lcap, cur_start !< Counters.

   call self%free()
   iostat = 0_I4P
   iomsg = ''
   inquire(file=trim(file), exist=exists)
   if (.not. exists) then
      call fail(trim(file)//': no such file', iostat, iomsg)
      return
   endif
   open(newunit=unit, file=trim(file), status='old', action='read', iostat=ios)
   if (ios /= 0_I4P) then
      call fail(trim(file)//': cannot open loop file', iostat, iomsg)
      return
   endif
   cap = 64_I4P ; lcap = 8_I4P
   npts = 0_I4P ; nl = 0_I4P ; cur_start = 1_I4P
   allocate(pts(2, cap), starts(lcap))
   do
      read(unit, '(A)', iostat=ios) line
      if (ios /= 0_I4P) exit
      tr = adjustl(line)
      if (len_trim(tr) == 0 .or. tr(1:1) == '#') then
         if (npts >= cur_start) then
            call close_loop_entry(starts, nl, lcap, cur_start)
            cur_start = npts + 1_I4P
         endif
         cycle
      endif
      read(tr, *, iostat=ios) px, py
      if (ios /= 0_I4P) then
         close(unit)
         call fail(trim(file)//': malformed coordinate line in loop file', iostat, iomsg)
         return
      endif
      if (npts >= cap) then
         cap = 2_I4P * cap
         allocate(gpts(2, cap))
         gpts(:, 1:npts) = pts(:, 1:npts)
         call move_alloc(gpts, pts)
      endif
      npts = npts + 1_I4P
      pts(1, npts) = px
      pts(2, npts) = py
   enddo
   close(unit)
   if (npts >= cur_start) call close_loop_entry(starts, nl, lcap, cur_start)
   if (nl < 1_I4P .or. npts < 3_I4P) then
      call fail(trim(file)//': loop file has fewer than 3 points', iostat, iomsg)
      return
   endif
   self%is_2d = .true.
   self%n_loops = nl
   allocate(self%loop_xy(2, npts), self%loop_start(nl + 1_I4P))
   self%loop_xy = pts(:, 1:npts)
   self%loop_start(1:nl) = starts(1:nl)
   self%loop_start(nl + 1_I4P) = npts + 1_I4P
   self%lo = [minval(self%loop_xy(1, :)), minval(self%loop_xy(2, :)), 0.0_R8P]
   self%hi = [maxval(self%loop_xy(1, :)), maxval(self%loop_xy(2, :)), 0.0_R8P]
   contains
      subroutine close_loop_entry(arr, count, capacity, start_idx)
      integer(I4P), allocatable, intent(inout) :: arr(:)
      integer(I4P),              intent(inout) :: count, capacity
      integer(I4P),              intent(in)    :: start_idx
      if (count >= capacity) then
         capacity = 2_I4P * capacity
         allocate(gstarts(capacity))
         gstarts(1:count) = arr(1:count)
         call move_alloc(gstarts, arr)
      endif
      count = count + 1_I4P
      arr(count) = start_idx
      endsubroutine close_loop_entry
   endsubroutine load_loop

   pure subroutine set_triangles(self, v, iostat, iomsg)
   !< Set 3D triangles `v(3, 3, n)`, compute normals and bounds, and build the flat AABB BVH.
   class(surface_object),         intent(inout) :: self   !< Surface.
   real(R8P),                     intent(in)    :: v(:,:,:) !< Triangle vertices `(3, 3, n)`.
   integer(I4P),                  intent(out)   :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg  !< Error message.
   integer(I4P)                                 :: n, t   !< Count, counter.
   real(R8P)                                    :: e1(3), e2(3), cr(3), ln !< Edges, cross product.

   call self%free()
   iostat = 0_I4P
   iomsg = ''
   if (size(v, 1) /= 3 .or. size(v, 2) /= 3 .or. size(v, 3) < 1) then
      call fail('surface: triangles array must have shape (3, 3, n) with n >= 1', iostat, iomsg)
      return
   endif
   if (.not. all(ieee_is_finite(v))) then
      call fail('surface: triangle coordinates contain non-finite values', iostat, iomsg)
      return
   endif
   n = size(v, 3, kind=I4P)
   self%is_2d = .false.
   self%n_triangles = n
   allocate(self%v(3, 3, n), self%normals(3, n))
   self%v = v
   self%lo = huge(1.0_R8P)
   self%hi = -huge(1.0_R8P)
   do t = 1_I4P, n
      self%lo = min(self%lo, minval(v(:, :, t), dim=2))
      self%hi = max(self%hi, maxval(v(:, :, t), dim=2))
      e1 = v(:, 2, t) - v(:, 1, t)
      e2 = v(:, 3, t) - v(:, 1, t)
      cr = cross3(e1, e2)
      ln = norm2(cr)
      if (ln > 0.0_R8P) then
         self%normals(:, t) = cr / ln
      else
         self%normals(:, t) = [0.0_R8P, 0.0_R8P, 1.0_R8P]
      endif
   enddo
   call build_bvh(self)
   endsubroutine set_triangles

   pure subroutine set_loop(self, xy, iostat, iomsg)
   !< Set a single 2D closed polygon loop `xy(2, n)`.
   class(surface_object),         intent(inout) :: self    !< Surface.
   real(R8P),                     intent(in)    :: xy(:,:) !< Vertices `(2, n)`.
   integer(I4P),                  intent(out)   :: iostat  !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg   !< Error message.
   integer(I4P)                                 :: n       !< Point count.

   call self%free()
   iostat = 0_I4P
   iomsg = ''
   if (size(xy, 1) /= 2 .or. size(xy, 2) < 3) then
      call fail('surface: loop array must have shape (2, n) with n >= 3', iostat, iomsg)
      return
   endif
   n = size(xy, 2, kind=I4P)
   self%is_2d = .true.
   self%n_loops = 1_I4P
   allocate(self%loop_xy(2, n), self%loop_start(2))
   self%loop_xy = xy
   self%loop_start = [1_I4P, n + 1_I4P]
   self%lo = [minval(xy(1, :)), minval(xy(2, :)), 0.0_R8P]
   self%hi = [maxval(xy(1, :)), maxval(xy(2, :)), 0.0_R8P]
   endsubroutine set_loop

   !--- Projections & plane cuts ----------------------------------------------------------------------------------------

   pure subroutine projected_triangles(self, axes, tris_2d)
   !< Project all 3D triangles onto the 2D plane defined by `axes(1:2)` (1=x, 2=y, 3=z).
   class(surface_object),  intent(in)  :: self           !< 3D surface.
   integer(I4P),           intent(in)  :: axes(2)        !< Two coordinate axes.
   real(R8P), allocatable, intent(out) :: tris_2d(:,:,:) !< Projected triangles `(2, 3, n_triangles)`.
   integer(I4P)                        :: t, k           !< Counters.

   if (self%is_2d .or. self%n_triangles < 1_I4P) then
      allocate(tris_2d(2, 3, 0))
      return
   endif
   allocate(tris_2d(2, 3, self%n_triangles))
   do t = 1_I4P, self%n_triangles
      do k = 1_I4P, 3_I4P
         tris_2d(1, k, t) = self%v(axes(1), k, t)
         tris_2d(2, k, t) = self%v(axes(2), k, t)
      enddo
   enddo
   endsubroutine projected_triangles

   pure subroutine plane_cut(self, normal, position, segs)
   !< Intersect the 3D surface with the plane `x(normal) = position`, returning exact intersection segments
   !< `segs(2, 2, nseg)` in the remaining two axes `(axes(1), axes(2))` ordered ascending.
   class(surface_object),  intent(in)  :: self        !< 3D surface.
   integer(I4P),           intent(in)  :: normal      !< Plane normal axis (1, 2, or 3).
   real(R8P),              intent(in)  :: position    !< Coordinate along `normal`.
   real(R8P), allocatable, intent(out) :: segs(:,:,:) !< Segments `(2, 2, nseg)`: `(coord, endpoint, seg)`.
   integer(I4P)                        :: axes(2), a, k, t, nhits, nseg, cap !< Indices.
   real(R8P)                           :: d(3), p1(3), p2(3), hits(2, 3), frac !< Edge intersection.
   real(R8P), allocatable              :: buf(:,:,:), grown(:,:,:) !< Segment buffer.
   integer(I4P)                        :: i1, i2      !< Edge endpoints.
   real(R8P), parameter                :: EPS = 1.0e-12_R8P !< Degeneracy tolerance.

   if (self%is_2d .or. self%n_triangles < 1_I4P .or. normal < 1_I4P .or. normal > 3_I4P) then
      allocate(segs(2, 2, 0))
      return
   endif
   k = 0_I4P
   do a = 1_I4P, 3_I4P
      if (a == normal) cycle
      k = k + 1_I4P
      axes(k) = a
   enddo
   cap = 64_I4P
   nseg = 0_I4P
   allocate(buf(2, 2, cap))
   do t = 1_I4P, self%n_triangles
      do k = 1_I4P, 3_I4P
         d(k) = self%v(normal, k, t) - position
      enddo
      if (all(d > EPS) .or. all(d < -EPS)) cycle
      nhits = 0_I4P
      do k = 1_I4P, 3_I4P
         i1 = k
         i2 = mod(k, 3_I4P) + 1_I4P
         if (abs(d(i1)) <= EPS .and. abs(d(i2)) <= EPS) then
            ! Edge lies in the plane: emit it directly
            nhits = 2_I4P
            hits(:, 1) = [self%v(axes(1), i1, t), self%v(axes(2), i1, t)]
            hits(:, 2) = [self%v(axes(1), i2, t), self%v(axes(2), i2, t)]
            exit
         elseif ((d(i1) <= 0.0_R8P .and. d(i2) > 0.0_R8P) .or. (d(i1) >= 0.0_R8P .and. d(i2) < 0.0_R8P)) then
            frac = d(i1) / (d(i1) - d(i2))
            p1 = self%v(:, i1, t)
            p2 = self%v(:, i2, t)
            nhits = nhits + 1_I4P
            if (nhits <= 3_I4P) then
               hits(1, nhits) = p1(axes(1)) + frac * (p2(axes(1)) - p1(axes(1)))
               hits(2, nhits) = p1(axes(2)) + frac * (p2(axes(2)) - p1(axes(2)))
            endif
         endif
      enddo
      if (nhits >= 2_I4P) then
         if (norm2(hits(:, 2) - hits(:, 1)) > EPS) then
            if (nseg >= cap) then
               cap = 2_I4P * cap
               allocate(grown(2, 2, cap))
               grown(:, :, 1:nseg) = buf(:, :, 1:nseg)
               call move_alloc(grown, buf)
            endif
            nseg = nseg + 1_I4P
            buf(:, 1, nseg) = hits(:, 1)
            buf(:, 2, nseg) = hits(:, 2)
         endif
      endif
   enddo
   allocate(segs(2, 2, nseg))
   if (nseg > 0_I4P) segs = buf(:, :, 1:nseg)
   endsubroutine plane_cut

   !--- BVH construction ------------------------------------------------------------------------------------------------

   pure subroutine build_bvh(self)
   !< Build a flat median-split AABB BVH over `self%v` using an explicit stack (no recursion).
   type(surface_object), intent(inout) :: self       !< Surface.
   integer(I4P)                        :: n, max_nodes, next_node !< Counts.
   integer(I4P)                        :: i, sp, nid, f, c, mid, axis !< Stack state.
   real(R8P), allocatable              :: tlo(:,:), thi(:,:), tcent(:,:) !< Per-triangle boxes & centroids.
   real(R8P)                           :: blo(3), bhi(3), extent(3), split_val !< Node box & split.
   integer(I4P)                        :: stack_id(128), stack_f(128), stack_c(128) !< Explicit build stack.
   integer(I4P)                        :: lidx, ridx, tmp !< Partition pointers.

   n = self%n_triangles
   if (allocated(self%bvh)) deallocate(self%bvh)
   if (allocated(self%tri_order)) deallocate(self%tri_order)
   if (n < 1_I4P) return

   allocate(self%tri_order(n), tlo(3, n), thi(3, n), tcent(3, n))
   do i = 1_I4P, n
      self%tri_order(i) = i
      tlo(:, i) = minval(self%v(:, :, i), dim=2)
      thi(:, i) = maxval(self%v(:, :, i), dim=2)
      tcent(:, i) = (self%v(:, 1, i) + self%v(:, 2, i) + self%v(:, 3, i)) / 3.0_R8P
   enddo

   max_nodes = max(2_I4P * n + 1_I4P, 4_I4P)
   allocate(self%bvh(max_nodes))
   next_node = 1_I4P
   sp = 1_I4P
   stack_id(1) = 1_I4P
   stack_f(1) = 1_I4P
   stack_c(1) = n

   do while (sp > 0_I4P)
      nid = stack_id(sp)
      f = stack_f(sp)
      c = stack_c(sp)
      sp = sp - 1_I4P

      blo = huge(1.0_R8P)
      bhi = -huge(1.0_R8P)
      do i = f, f + c - 1_I4P
         blo = min(blo, tlo(:, self%tri_order(i)))
         bhi = max(bhi, thi(:, self%tri_order(i)))
      enddo
      self%bvh(nid)%lo = blo
      self%bvh(nid)%hi = bhi

      if (c <= BVH_LEAF_MAX .or. sp >= 124_I4P) then
         self%bvh(nid)%left = 0_I4P
         self%bvh(nid)%right = 0_I4P
         self%bvh(nid)%first = f
         self%bvh(nid)%count = c
         cycle
      endif

      extent = bhi - blo
      axis = 1_I4P
      if (extent(2) > extent(axis)) axis = 2_I4P
      if (extent(3) > extent(axis)) axis = 3_I4P
      split_val = 0.5_R8P * (blo(axis) + bhi(axis))

      ! Partition tri_order(f : f+c-1) around split_val
      lidx = f
      ridx = f + c - 1_I4P
      do while (lidx <= ridx)
         if (tcent(axis, self%tri_order(lidx)) < split_val) then
            lidx = lidx + 1_I4P
         else
            tmp = self%tri_order(lidx)
            self%tri_order(lidx) = self%tri_order(ridx)
            self%tri_order(ridx) = tmp
            ridx = ridx - 1_I4P
         endif
      enddo
      mid = lidx - f
      if (mid <= 0_I4P .or. mid >= c) mid = c / 2_I4P

      self%bvh(nid)%left = next_node + 1_I4P
      self%bvh(nid)%right = next_node + 2_I4P
      self%bvh(nid)%first = 0_I4P
      self%bvh(nid)%count = 0_I4P
      next_node = next_node + 2_I4P

      sp = sp + 1_I4P
      stack_id(sp) = self%bvh(nid)%right
      stack_f(sp) = f + mid
      stack_c(sp) = c - mid
      sp = sp + 1_I4P
      stack_id(sp) = self%bvh(nid)%left
      stack_f(sp) = f
      stack_c(sp) = mid
   enddo

   ! Shrink BVH array to actual node count
   block
      type(bvh_node), allocatable :: trimmed(:)
      allocate(trimmed(next_node))
      trimmed = self%bvh(1:next_node)
      call move_alloc(trimmed, self%bvh)
   endblock
   endsubroutine build_bvh

   !--- Distance & inside/outside queries -------------------------------------------------------------------------------

   pure function unsigned_distance(self, p) result(dist)
   !< Exact Euclidean distance from `p(3)` to the surface (BVH-accelerated in 3D, segment distance in 2D).
   class(surface_object), intent(in) :: self  !< Surface.
   real(R8P),             intent(in) :: p(3)  !< Query point.
   real(R8P)                         :: dist  !< Non-negative distance.
   real(R8P)                         :: best2, d2, dl, dr !< Squared distances.
   integer(I4P)                      :: stack(128), sp, nid, i, tid, l, ls, le, j !< Traversal state.

   if (self%is_2d) then
      best2 = huge(1.0_R8P)
      do l = 1_I4P, self%n_loops
         ls = self%loop_start(l)
         le = self%loop_start(l + 1_I4P) - 1_I4P
         do i = ls, le
            j = merge(ls, i + 1_I4P, i == le)
            d2 = point_segment_dist2_2d(p(1:2), self%loop_xy(:, i), self%loop_xy(:, j))
            if (d2 < best2) best2 = d2
         enddo
      enddo
      dist = sqrt(max(best2, 0.0_R8P))
      return
   endif

   if (self%n_triangles < 1_I4P .or. .not. allocated(self%bvh)) then
      dist = huge(1.0_R8P)
      return
   endif

   best2 = huge(1.0_R8P)
   sp = 1_I4P
   stack(1) = 1_I4P
   do while (sp > 0_I4P)
      nid = stack(sp)
      sp = sp - 1_I4P
      if (point_aabb_dist2(p, self%bvh(nid)%lo, self%bvh(nid)%hi) >= best2) cycle
      if (self%bvh(nid)%left == 0_I4P) then
         do i = self%bvh(nid)%first, self%bvh(nid)%first + self%bvh(nid)%count - 1_I4P
            tid = self%tri_order(i)
            d2 = point_triangle_dist2(p, self%v(:, 1, tid), self%v(:, 2, tid), self%v(:, 3, tid))
            if (d2 < best2) best2 = d2
         enddo
      else
         dl = point_aabb_dist2(p, self%bvh(self%bvh(nid)%left)%lo, self%bvh(self%bvh(nid)%left)%hi)
         dr = point_aabb_dist2(p, self%bvh(self%bvh(nid)%right)%lo, self%bvh(self%bvh(nid)%right)%hi)
         ! Visit nearer child first so `best2` shrinks rapidly
         if (dl < dr) then
            if (dr < best2) then
               sp = sp + 1_I4P
               stack(sp) = self%bvh(nid)%right
            endif
            if (dl < best2) then
               sp = sp + 1_I4P
               stack(sp) = self%bvh(nid)%left
            endif
         else
            if (dl < best2) then
               sp = sp + 1_I4P
               stack(sp) = self%bvh(nid)%left
            endif
            if (dr < best2) then
               sp = sp + 1_I4P
               stack(sp) = self%bvh(nid)%right
            endif
         endif
      endif
   enddo
   dist = sqrt(max(best2, 0.0_R8P))
   endfunction unsigned_distance

   pure function inside(self, p) result(yes)
   !< Return `.true.` if `p(3)` lies inside the closed body (2D ray-casting for `.loop`, 3-ray BVH majority vote for 3D).
   class(surface_object), intent(in) :: self  !< Surface.
   real(R8P),             intent(in) :: p(3)  !< Query point.
   logical                           :: yes   !< Inside flag.
   integer(I4P)                      :: l, ls, le, i, j, hits, votes, r !< Counters.
   real(R8P)                         :: xi, yi, xj, yj, xint !< 2D edge crossing.
   real(R8P), parameter              :: DIRS(3, 3) = reshape([ &
      1.0_R8P, 0.3141592653589793_R8P, 0.2718281828459045_R8P, &
      0.2718281828459045_R8P, 1.0_R8P, 0.1414213562373095_R8P, &
      0.1732050807568877_R8P, 0.2236067977499790_R8P, 1.0_R8P], [3, 3]) !< Irrational ray directions.

   yes = .false.
   if (self%is_2d) then
      if (p(1) < self%lo(1) .or. p(1) > self%hi(1) .or. p(2) < self%lo(2) .or. p(2) > self%hi(2)) return
      hits = 0_I4P
      do l = 1_I4P, self%n_loops
         ls = self%loop_start(l)
         le = self%loop_start(l + 1_I4P) - 1_I4P
         do i = ls, le
            j = merge(ls, i + 1_I4P, i == le)
            xi = self%loop_xy(1, i) ; yi = self%loop_xy(2, i)
            xj = self%loop_xy(1, j) ; yj = self%loop_xy(2, j)
            if ((yi > p(2)) .neqv. (yj > p(2))) then
               xint = xi + (p(2) - yi) * (xj - xi) / (yj - yi)
               if (p(1) < xint) hits = hits + 1_I4P
            endif
         enddo
      enddo
      yes = mod(hits, 2_I4P) == 1_I4P
      return
   endif

   if (self%n_triangles < 1_I4P .or. .not. allocated(self%bvh)) return
   if (any(p < self%lo) .or. any(p > self%hi)) return
   votes = 0_I4P
   do r = 1_I4P, 3_I4P
      if (mod(ray_hits_bvh(self, p, DIRS(:, r)), 2_I4P) == 1_I4P) votes = votes + 1_I4P
   enddo
   yes = votes >= 2_I4P
   endfunction inside

   pure function signed_distance(self, p) result(sd)
   !< Signed Euclidean distance to the surface: negative inside, positive outside.
   class(surface_object), intent(in) :: self !< Surface.
   real(R8P),             intent(in) :: p(3) !< Query point.
   real(R8P)                         :: sd   !< Signed distance.

   sd = self%unsigned_distance(p)
   if (self%inside(p)) sd = -sd
   endfunction signed_distance

   pure subroutine mask_grid(self, x, y, normal, position, skin, mask)
   !< Fill `mask(size(x), size(y))` with `.true.` wherever `signed_distance(p) <= skin` on the slice `x_normal = position`.
   !< For 2D `.loop` surfaces, `normal` and `position` are ignored and `(x(i), y(j), 0)` is queried.
   class(surface_object), intent(in)  :: self       !< Surface.
   real(R8P),             intent(in)  :: x(:)       !< First axis coordinates.
   real(R8P),             intent(in)  :: y(:)       !< Second axis coordinates.
   integer(I4P),          intent(in)  :: normal     !< Plane normal axis (1..3).
   real(R8P),             intent(in)  :: position   !< Slice coordinate along `normal`.
   real(R8P),             intent(in)  :: skin       !< Skin thickness (>= 0; 0 = exact body interior).
   logical,               intent(out) :: mask(:,:)  !< Output boolean mask `(size(x), size(y))`.
   integer(I4P)                       :: axes(2), a, k, i, j !< Counters.
   real(R8P)                          :: p(3), pad  !< Query point, AABB padding.

   mask = .false.
   pad = max(skin, 0.0_R8P)
   if (self%is_2d) then
      axes = [1_I4P, 2_I4P]
      p(3) = 0.0_R8P
   else
      k = 0_I4P
      do a = 1_I4P, 3_I4P
         if (a == normal) cycle
         k = k + 1_I4P
         axes(k) = a
      enddo
      p(normal) = position
      if (position < self%lo(normal) - pad .or. position > self%hi(normal) + pad) return
   endif
   do j = 1_I4P, size(y, kind=I4P)
      if (y(j) < self%lo(axes(2)) - pad .or. y(j) > self%hi(axes(2)) + pad) cycle
      p(axes(2)) = y(j)
      do i = 1_I4P, size(x, kind=I4P)
         if (x(i) < self%lo(axes(1)) - pad .or. x(i) > self%hi(axes(1)) + pad) cycle
         p(axes(1)) = x(i)
         if (self%inside(p)) then
            mask(i, j) = .true.
         elseif (skin > 0.0_R8P) then
            mask(i, j) = self%unsigned_distance(p) <= skin
         endif
      enddo
   enddo
   endsubroutine mask_grid

   !--- Geometric primitives --------------------------------------------------------------------------------------------

   pure function ray_hits_bvh(self, orig, dir) result(hits)
   !< Count intersections of ray `orig + t * dir (t > 0)` against `self%bvh` using Möller-Trumbore.
   type(surface_object), intent(in) :: self    !< Surface.
   real(R8P),            intent(in) :: orig(3) !< Ray origin.
   real(R8P),            intent(in) :: dir(3)  !< Ray direction (positive components).
   integer(I4P)                     :: hits    !< Intersection count.
   real(R8P)                        :: invd(3) !< 1 / dir.
   integer(I4P)                     :: stack(128), sp, nid, i, tid !< Traversal state.

   hits = 0_I4P
   invd = 1.0_R8P / dir
   sp = 1_I4P
   stack(1) = 1_I4P
   do while (sp > 0_I4P)
      nid = stack(sp)
      sp = sp - 1_I4P
      if (.not. ray_hits_aabb(orig, invd, self%bvh(nid)%lo, self%bvh(nid)%hi)) cycle
      if (self%bvh(nid)%left == 0_I4P) then
         do i = self%bvh(nid)%first, self%bvh(nid)%first + self%bvh(nid)%count - 1_I4P
            tid = self%tri_order(i)
            if (ray_hits_triangle(orig, dir, self%v(:, 1, tid), self%v(:, 2, tid), self%v(:, 3, tid))) hits = hits + 1_I4P
         enddo
      else
         sp = sp + 1_I4P ; stack(sp) = self%bvh(nid)%right
         sp = sp + 1_I4P ; stack(sp) = self%bvh(nid)%left
      endif
   enddo
   endfunction ray_hits_bvh

   pure function ray_hits_aabb(orig, invd, lo, hi) result(hit)
   !< Slab test for ray `orig + t * dir (t >= 0)` against AABB `[lo, hi]`.
   real(R8P), intent(in) :: orig(3), invd(3), lo(3), hi(3) !< Ray and box.
   logical               :: hit                            !< Intersects.
   real(R8P)             :: t1(3), t2(3), tmin, tmax       !< Slab intervals.

   t1 = (lo - orig) * invd
   t2 = (hi - orig) * invd
   tmin = maxval(min(t1, t2))
   tmax = minval(max(t1, t2))
   hit = tmax >= max(tmin, 0.0_R8P)
   endfunction ray_hits_aabb

   pure function ray_hits_triangle(orig, dir, a, b, c) result(hit)
   !< Möller-Trumbore ray-triangle intersection (`t > 0`, watertight half-open barycentric check).
   real(R8P), intent(in) :: orig(3), dir(3), a(3), b(3), c(3) !< Ray and triangle.
   logical               :: hit                               !< Intersects.
   real(R8P)             :: e1(3), e2(3), h(3), s(3), q(3), det, f, u, v, t !< Temporaries.
   real(R8P), parameter  :: EPS = 1.0e-14_R8P                 !< Parallel tolerance.

   hit = .false.
   e1 = b - a
   e2 = c - a
   h = cross3(dir, e2)
   det = dot_product(e1, h)
   if (abs(det) < EPS) return
   f = 1.0_R8P / det
   s = orig - a
   u = f * dot_product(s, h)
   if (u < 0.0_R8P .or. u > 1.0_R8P) return
   q = cross3(s, e1)
   v = f * dot_product(dir, q)
   if (v < 0.0_R8P .or. u + v > 1.0_R8P) return
   t = f * dot_product(e2, q)
   hit = t > EPS
   endfunction ray_hits_triangle

   pure function point_aabb_dist2(p, lo, hi) result(d2)
   !< Squared Euclidean distance from point `p(3)` to axis-aligned box `[lo, hi]` (0 if inside).
   real(R8P), intent(in) :: p(3), lo(3), hi(3) !< Point and box.
   real(R8P)             :: d2                 !< Squared distance.
   real(R8P)             :: q(3)               !< Clamped delta.

   q = max(lo - p, 0.0_R8P) + max(p - hi, 0.0_R8P)
   d2 = dot_product(q, q)
   endfunction point_aabb_dist2

   pure function point_segment_dist2_2d(p, a, b) result(d2)
   !< Squared Euclidean distance from 2D point `p` to line segment `[a, b]`.
   real(R8P), intent(in) :: p(2), a(2), b(2) !< Point and segment endpoints.
   real(R8P)             :: d2               !< Squared distance.
   real(R8P)             :: ab(2), ap(2), denom, t, diff(2) !< Projection.

   ab = b - a
   ap = p - a
   denom = dot_product(ab, ab)
   if (denom <= 0.0_R8P) then
      diff = ap
   else
      t = min(max(dot_product(ap, ab) / denom, 0.0_R8P), 1.0_R8P)
      diff = ap - t * ab
   endif
   d2 = dot_product(diff, diff)
   endfunction point_segment_dist2_2d

   pure function point_triangle_dist2(p, a, b, c) result(d2)
   !< Exact squared Euclidean distance from point `p(3)` to triangle `(a, b, c)` (Ericson Voronoi regions).
   real(R8P), intent(in) :: p(3), a(3), b(3), c(3) !< Point and triangle vertices.
   real(R8P)             :: d2                     !< Squared distance.
   real(R8P)             :: ab(3), ac(3), ap(3), bp(3), cp(3) !< Vectors.
   real(R8P)             :: d1, d2v, d3, d4, d5, d6, vc, vb, va, v, w, denom !< Voronoi parameters.
   real(R8P)             :: closest(3), diff(3)    !< Closest point and delta.

   ab = b - a ; ac = c - a ; ap = p - a
   d1 = dot_product(ab, ap) ; d2v = dot_product(ac, ap)
   if (d1 <= 0.0_R8P .and. d2v <= 0.0_R8P) then
      closest = a
   else
      bp = p - b
      d3 = dot_product(ab, bp) ; d4 = dot_product(ac, bp)
      if (d3 >= 0.0_R8P .and. d4 <= d3) then
         closest = b
      else
         vc = d1 * d4 - d3 * d2v
         if (vc <= 0.0_R8P .and. d1 >= 0.0_R8P .and. d3 <= 0.0_R8P) then
            v = d1 / (d1 - d3)
            closest = a + v * ab
         else
            cp = p - c
            d5 = dot_product(ab, cp) ; d6 = dot_product(ac, cp)
            if (d6 >= 0.0_R8P .and. d5 <= d6) then
               closest = c
            else
               vb = d5 * d2v - d1 * d6
               if (vb <= 0.0_R8P .and. d2v >= 0.0_R8P .and. d6 <= 0.0_R8P) then
                  w = d2v / (d2v - d6)
                  closest = a + w * ac
               else
                  va = d3 * d6 - d5 * d4
                  if (va <= 0.0_R8P .and. (d4 - d3) >= 0.0_R8P .and. (d5 - d6) >= 0.0_R8P) then
                     w = (d4 - d3) / ((d4 - d3) + (d5 - d6))
                     closest = b + w * (c - b)
                  else
                     denom = 1.0_R8P / (va + vb + vc)
                     v = vb * denom
                     w = vc * denom
                     closest = a + ab * v + ac * w
                  endif
               endif
            endif
         endif
      endif
   endif
   diff = p - closest
   d2 = dot_product(diff, diff)
   endfunction point_triangle_dist2

   pure function cross3(a, b) result(c)
   !< 3D cross product `a x b`.
   real(R8P), intent(in) :: a(3), b(3) !< Vectors.
   real(R8P)             :: c(3)       !< Cross product.

   c(1) = a(2) * b(3) - a(3) * b(2)
   c(2) = a(3) * b(1) - a(1) * b(3)
   c(3) = a(1) * b(2) - a(2) * b(1)
   endfunction cross3

   pure function lower_ext(file) result(ext)
   !< Lower-case file extension including leading dot.
   character(len=*), intent(in)  :: file    !< File path.
   character(len=:), allocatable :: ext     !< Extension.
   integer(I4P)                  :: dot, sl !< Positions.
   character(len=:), allocatable :: tr      !< Trimmed path.

   tr = trim(file)
   dot = index(tr, '.', back=.true.)
   sl = max(index(tr, '/', back=.true.), index(tr, '\', back=.true.))
   if (dot <= sl .or. dot == 0_I4P) then
      ext = ''
   else
      ext = lower_word(tr(dot:))
   endif
   endfunction lower_ext

   pure function lower_word(s) result(out)
   !< ASCII lower-case conversion.
   character(len=*), intent(in)  :: s   !< Input string.
   character(len=:), allocatable :: out !< Lower-case string.
   integer(I4P)                  :: i, c !< Counter, code.

   out = s
   do i = 1_I4P, len(out, kind=I4P)
      c = iachar(out(i:i))
      if (c >= iachar('A') .and. c <= iachar('Z')) out(i:i) = achar(c + 32_I4P)
   enddo
   endfunction lower_word

   pure subroutine fail(message, iostat, iomsg)
   !< Set an error.
   character(len=*),              intent(in)  :: message !< Message.
   integer(I4P),                  intent(out) :: iostat  !< 1.
   character(len=:), allocatable, intent(out) :: iomsg   !< Message.

   iostat = 1_I4P
   iomsg = message
   endsubroutine fail
endmodule foresight_surface
