!< foresight_unstructured, pure-Fortran unstructured CFD/FEM mesh container with VTK cell types and flat AABB BVH.
module foresight_unstructured
!< foresight_unstructured, pure-Fortran unstructured CFD/FEM mesh container with VTK cell types and flat AABB BVH.
!<
!< Provides `unstructured_mesh_object` for 2D (`VTK_TRIANGLE=5`, `VTK_QUAD=9`) and 3D (`VTK_TETRA=10`,
!< `VTK_HEXAHEDRON=12`, `VTK_WEDGE=13`, `VTK_PYRAMID=14`) linear unstructured grids with:
!< - point and cell scalar fields, run constants, and reusable field macros;
!< - flat median-split AABB BVH for $O(\log N)$ point location, box queries, and plane-cell culling;
!< - exact barycentric (tri, tet, pyramid) and isoparametric Newton-Raphson (quad, hex, wedge) point location;
!< - deterministic watertight tetrahedral decomposition (min-vertex-ID quad-face diagonal tie-breaking) for
!<   crack-free Marching Tetrahedra across mixed hex/wedge/pyramid/tet meshes.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_quiet_nan, ieee_value
use foresight_format, only : int_str
use foresight_mesh, only : MESH_EXPR_LEN, MESH_NAME_LEN
use penf, only : I4P, I8P, R8P

implicit none
private
public :: VTK_HEXAHEDRON
public :: VTK_PYRAMID
public :: VTK_QUAD
public :: VTK_TETRA
public :: VTK_TRIANGLE
public :: VTK_WEDGE
public :: cell_type_is_2d
public :: cell_type_nverts
public :: unst_bvh_node
public :: unst_field
public :: unstructured_mesh_object

integer(I4P), parameter :: VTK_TRIANGLE   =  5_I4P !< 2D linear triangle (3 vertices).
integer(I4P), parameter :: VTK_QUAD       =  9_I4P !< 2D linear quadrilateral (4 vertices).
integer(I4P), parameter :: VTK_TETRA      = 10_I4P !< 3D linear tetrahedron (4 vertices).
integer(I4P), parameter :: VTK_HEXAHEDRON = 12_I4P !< 3D linear hexahedron (8 vertices).
integer(I4P), parameter :: VTK_WEDGE      = 13_I4P !< 3D linear triangular prism / wedge (6 vertices).
integer(I4P), parameter :: VTK_PYRAMID    = 14_I4P !< 3D linear square pyramid (5 vertices).
integer(I4P), parameter :: BVH_LEAF_MAX   =  8_I4P !< Maximum cells per BVH leaf.

type :: unst_field
   !< A scalar field stored at the mesh points (`n_points`) or cells (`n_cells`).
   real(R8P), allocatable :: v(:) !< Scalar values.
endtype unst_field

type :: unst_bvh_node
   !< A node of the flat AABB bounding volume hierarchy over unstructured cells.
   real(R8P)    :: lo(3) = 0.0_R8P !< Bounding box minimum corner.
   real(R8P)    :: hi(3) = 0.0_R8P !< Bounding box maximum corner.
   integer(I4P) :: left  = 0_I4P   !< Left child index (0 for leaf).
   integer(I4P) :: right = 0_I4P   !< Right child index (0 for leaf).
   integer(I4P) :: first = 0_I4P   !< First cell index in `cell_order` (leaf only).
   integer(I4P) :: count = 0_I4P   !< Number of cells in leaf.
endtype unst_bvh_node

type :: unstructured_mesh_object
   !< Unstructured 2D/3D CFD/FEM mesh with point/cell scalar fields and flat AABB BVH.
   integer(I4P)                              :: n_points = 0_I4P         !< Number of vertices.
   integer(I4P)                              :: n_cells  = 0_I4P         !< Number of cells.
   logical                                   :: is_2d    = .false.       !< True if all cells are 2D (tri/quad).
   real(R8P),                    allocatable :: xyz(:,:)                 !< Vertex coordinates `(3, n_points)`.
   integer(I4P),                 allocatable :: conn(:)                  !< 1-based flat cell connectivity.
   integer(I4P),                 allocatable :: cell_start(:)            !< Start offset per cell `(n_cells + 1)`.
   integer(I4P),                 allocatable :: cell_types(:)            !< VTK cell type per cell `(n_cells)`.
   real(R8P)                                 :: lo(3) = 0.0_R8P          !< Global bounding box min corner.
   real(R8P)                                 :: hi(3) = 0.0_R8P          !< Global bounding box max corner.
   real(R8P),                    allocatable :: cell_lo(:,:)             !< Per-cell AABB min `(3, n_cells)`.
   real(R8P),                    allocatable :: cell_hi(:,:)             !< Per-cell AABB max `(3, n_cells)`.
   type(unst_bvh_node),          allocatable :: bvh(:)                   !< Flat AABB BVH nodes (`bvh(1)` root).
   integer(I4P),                 allocatable :: cell_order(:)            !< Cell permutation grouped by BVH leaves.
   character(len=MESH_NAME_LEN), allocatable :: point_field_names(:)     !< Point scalar field names.
   character(len=MESH_NAME_LEN), allocatable :: point_field_units(:)     !< Point field units.
   type(unst_field),             allocatable :: point_fields(:)          !< Point scalar fields.
   character(len=MESH_NAME_LEN), allocatable :: cell_field_names(:)      !< Cell scalar field names.
   character(len=MESH_NAME_LEN), allocatable :: cell_field_units(:)      !< Cell field units.
   type(unst_field),             allocatable :: cell_fields(:)           !< Cell scalar fields.
   character(len=MESH_NAME_LEN), allocatable :: constant_names(:)        !< Run constant names (`gamma`, ...).
   real(R8P),                    allocatable :: constant_values(:)       !< Run constant values.
   character(len=MESH_NAME_LEN), allocatable :: macro_names(:)           !< Reusable field macro names.
   character(len=MESH_EXPR_LEN), allocatable :: macro_exprs(:)           !< Reusable field macro expressions.
   real(R8P)                                 :: time      = 0.0_R8P      !< Physical time (NaN if unknown).
   integer(I8P)                              :: iteration = -1_I8P       !< Solver iteration (-1 if unknown).
   contains
      procedure, pass(self) :: free                       !< Release all allocated storage.
      procedure, pass(self) :: init                       !< Initialize from 1-based connectivity and build BVH.
      procedure, pass(self) :: init_vtk                   !< Initialize from 0-based VTK connectivity/offsets.
      procedure, pass(self) :: set_point_field            !< Store or replace a point scalar field.
      procedure, pass(self) :: set_cell_field             !< Store or replace a cell scalar field.
      procedure, pass(self) :: set_constant               !< Store or replace a run constant.
      procedure, pass(self) :: set_macro                  !< Store or replace a field macro expression.
      procedure, pass(self) :: point_field_index          !< Index of a point field, 0 if absent.
      procedure, pass(self) :: cell_field_index           !< Index of a cell field, 0 if absent.
      procedure, pass(self) :: has_field                  !< Whether a named point or cell field exists.
      procedure, pass(self) :: field_names_list           !< Comma-separated list of available fields.
      procedure, pass(self) :: bounds                     !< Global bounding box `[lo, hi]`.
      procedure, pass(self) :: cell_nverts                !< Number of vertices of cell `c`.
      procedure, pass(self) :: cell_centroid              !< Geometric centroid of cell `c`.
      procedure, pass(self) :: cell_measure               !< Area (2D) or volume (3D) of cell `c`.
      procedure, pass(self) :: build_bvh                  !< Rebuild the flat AABB BVH.
      procedure, pass(self) :: locate_point               !< Locate cell containing `p(3)` and return shape weights.
      procedure, pass(self) :: eval_point_field           !< Interpolate a point-field array at `p(3)`.
      procedure, pass(self) :: eval_cell_field            !< Sample a cell-field array at `p(3)`.
      procedure, pass(self) :: eval_field                 !< Evaluate a named point or cell field at `p(3)`.
      procedure, pass(self) :: query_aabb_cells           !< BVH query returning cells overlapping `[qlo, qhi]`.
      procedure, pass(self) :: query_plane_cells          !< BVH query returning cells intersecting a plane.
      procedure, pass(self) :: decompose_cell_to_tets     !< Watertight min-ID tetrahedral split of 3D cell `c`.
      procedure, pass(self) :: decompose_cell_tets_values !< Watertight tetrahedral split with interpolated values.
endtype unstructured_mesh_object

contains
   pure function cell_type_nverts(ctype) result(nv)
   !< Return the number of vertices for a supported linear VTK cell type, or 0 if unsupported.
   integer(I4P), intent(in) :: ctype !< VTK cell type ID.
   integer(I4P)             :: nv    !< Vertex count.

   select case (ctype)
   case (VTK_TRIANGLE)
      nv = 3_I4P
   case (VTK_QUAD, VTK_TETRA)
      nv = 4_I4P
   case (VTK_PYRAMID)
      nv = 5_I4P
   case (VTK_WEDGE)
      nv = 6_I4P
   case (VTK_HEXAHEDRON)
      nv = 8_I4P
   case default
      nv = 0_I4P
   endselect
   endfunction cell_type_nverts

   pure function cell_type_is_2d(ctype) result(yes)
   !< Return `.true.` if `ctype` is a supported 2D surface cell (`VTK_TRIANGLE` or `VTK_QUAD`).
   integer(I4P), intent(in) :: ctype !< VTK cell type ID.
   logical                  :: yes   !< True for 2D cells.

   yes = (ctype == VTK_TRIANGLE .or. ctype == VTK_QUAD)
   endfunction cell_type_is_2d

   pure subroutine free(self)
   !< Release all geometry, connectivity, BVH, and field buffers.
   class(unstructured_mesh_object), intent(inout) :: self !< Unstructured mesh.

   self%n_points  = 0_I4P
   self%n_cells   = 0_I4P
   self%is_2d     = .false.
   self%lo        = 0.0_R8P
   self%hi        = 0.0_R8P
   self%time      = ieee_value(1.0_R8P, ieee_quiet_nan)
   self%iteration = -1_I8P
   if (allocated(self%xyz))               deallocate(self%xyz)
   if (allocated(self%conn))              deallocate(self%conn)
   if (allocated(self%cell_start))        deallocate(self%cell_start)
   if (allocated(self%cell_types))        deallocate(self%cell_types)
   if (allocated(self%cell_lo))           deallocate(self%cell_lo)
   if (allocated(self%cell_hi))           deallocate(self%cell_hi)
   if (allocated(self%bvh))               deallocate(self%bvh)
   if (allocated(self%cell_order))        deallocate(self%cell_order)
   if (allocated(self%point_field_names)) deallocate(self%point_field_names)
   if (allocated(self%point_field_units)) deallocate(self%point_field_units)
   if (allocated(self%point_fields))      deallocate(self%point_fields)
   if (allocated(self%cell_field_names))  deallocate(self%cell_field_names)
   if (allocated(self%cell_field_units))  deallocate(self%cell_field_units)
   if (allocated(self%cell_fields))       deallocate(self%cell_fields)
   if (allocated(self%constant_names))    deallocate(self%constant_names)
   if (allocated(self%constant_values))   deallocate(self%constant_values)
   if (allocated(self%macro_names))       deallocate(self%macro_names)
   if (allocated(self%macro_exprs))       deallocate(self%macro_exprs)
   endsubroutine free

   pure subroutine init(self, xyz, conn, cell_start, cell_types, time, iteration, iostat, iomsg)
   !< Initialize `self` from 3D coordinates `xyz(3, n_points)`, 1-based flat `conn(:)`,
   !< 1-based start offsets `cell_start(1:n_cells+1)`, and VTK `cell_types(1:n_cells)`, then build the BVH.
   class(unstructured_mesh_object), intent(inout)        :: self          !< Unstructured mesh.
   real(R8P),                       intent(in)           :: xyz(:,:)      !< Vertex coordinates `(3, n_points)`.
   integer(I4P),                    intent(in)           :: conn(:)       !< 1-based flat connectivity.
   integer(I4P),                    intent(in)           :: cell_start(:) !< Start index per cell `(n_cells + 1)`.
   integer(I4P),                    intent(in)           :: cell_types(:) !< VTK cell type per cell `(n_cells)`.
   real(R8P),                       intent(in), optional :: time          !< Physical time.
   integer(I8P),                    intent(in), optional :: iteration     !< Solver iteration.
   integer(I4P),                    intent(out)          :: iostat        !< 0 on success.
   character(len=:), allocatable,   intent(out)          :: iomsg         !< Error message.
   integer(I4P)                                          :: np, nc, c, nv, s, e, k, vid !< Counters.
   logical                                               :: has_2d, has_3d !< Dimension flags.

   call self%free()
   iostat = 0_I4P
   iomsg = ''
   if (size(xyz, 1) /= 3 .or. size(xyz, 2) < 3) then
      call fail('unstructured mesh: xyz must have shape (3, n_points) with n_points >= 3', iostat, iomsg)
      return
   endif
   if (.not. all(ieee_is_finite(xyz))) then
      call fail('unstructured mesh: vertex coordinates contain non-finite values', iostat, iomsg)
      return
   endif
   np = size(xyz, 2, kind=I4P)
   nc = size(cell_types, kind=I4P)
   if (nc < 1_I4P) then
      call fail('unstructured mesh: must have at least 1 cell', iostat, iomsg)
      return
   endif
   if (size(cell_start, kind=I4P) /= nc + 1_I4P) then
      call fail('unstructured mesh: cell_start length must equal n_cells + 1', iostat, iomsg)
      return
   endif
   if (cell_start(1) /= 1_I4P .or. cell_start(nc + 1_I4P) - 1_I4P > size(conn, kind=I4P)) then
      call fail('unstructured mesh: invalid cell_start bounds for connectivity array', iostat, iomsg)
      return
   endif

   has_2d = .false.
   has_3d = .false.
   do c = 1_I4P, nc
      nv = cell_type_nverts(cell_types(c))
      if (nv == 0_I4P) then
         call fail('unstructured mesh: unsupported VTK cell type '//int_str(int(cell_types(c), I8P))// &
                   ' at cell '//int_str(int(c, I8P)), iostat, iomsg)
         return
      endif
      s = cell_start(c)
      e = cell_start(c + 1_I4P) - 1_I4P
      if (e - s + 1_I4P /= nv) then
         call fail('unstructured mesh: cell '//int_str(int(c, I8P))//' connectivity length '// &
                   int_str(int(e - s + 1_I4P, I8P))//' does not match cell type vertex count '// &
                   int_str(int(nv, I8P)), iostat, iomsg)
         return
      endif
      do k = s, e
         vid = conn(k)
         if (vid < 1_I4P .or. vid > np) then
            call fail('unstructured mesh: vertex index '//int_str(int(vid, I8P))//' out of range 1..'// &
                      int_str(int(np, I8P)), iostat, iomsg)
            return
         endif
      enddo
      if (cell_type_is_2d(cell_types(c))) then
         has_2d = .true.
      else
         has_3d = .true.
      endif
   enddo
   if (has_2d .and. has_3d) then
      call fail('unstructured mesh: cannot mix 2D surface cells and 3D volume cells in the same mesh', iostat, iomsg)
      return
   endif

   self%n_points = np
   self%n_cells  = nc
   self%is_2d    = has_2d
   allocate(self%xyz(3, np), self%conn(cell_start(nc + 1_I4P) - 1_I4P), &
            self%cell_start(nc + 1_I4P), self%cell_types(nc), &
            self%cell_lo(3, nc), self%cell_hi(3, nc))
   self%xyz        = xyz
   self%conn       = conn(1:cell_start(nc + 1_I4P) - 1_I4P)
   self%cell_start = cell_start
   self%cell_types = cell_types

   allocate(self%point_field_names(0), self%point_field_units(0), self%point_fields(0))
   allocate(self%cell_field_names(0),  self%cell_field_units(0),  self%cell_fields(0))
   allocate(self%constant_names(0),    self%constant_values(0))
   allocate(self%macro_names(0),       self%macro_exprs(0))

   self%time = ieee_value(1.0_R8P, ieee_quiet_nan)
   if (present(time)) self%time = time
   self%iteration = -1_I8P
   if (present(iteration)) self%iteration = iteration

   self%lo = huge(1.0_R8P)
   self%hi = -huge(1.0_R8P)
   do c = 1_I4P, nc
      s = self%cell_start(c)
      e = self%cell_start(c + 1_I4P) - 1_I4P
      self%cell_lo(:, c) = self%xyz(:, self%conn(s))
      self%cell_hi(:, c) = self%xyz(:, self%conn(s))
      do k = s + 1_I4P, e
         vid = self%conn(k)
         self%cell_lo(:, c) = min(self%cell_lo(:, c), self%xyz(:, vid))
         self%cell_hi(:, c) = max(self%cell_hi(:, c), self%xyz(:, vid))
      enddo
      self%lo = min(self%lo, self%cell_lo(:, c))
      self%hi = max(self%hi, self%cell_hi(:, c))
   enddo
   call self%build_bvh()
   endsubroutine init

   pure subroutine init_vtk(self, xyz, conn0, offsets0, cell_types, time, iteration, iostat, iomsg)
   !< Initialize `self` from 0-based VTK connectivity `conn0(:)` and VTK cumulative end offsets
   !< `offsets0(1:n_cells)` (or `(0:n_cells)` if length `n_cells + 1`).
   class(unstructured_mesh_object), intent(inout)        :: self          !< Unstructured mesh.
   real(R8P),                       intent(in)           :: xyz(:,:)      !< Vertex coordinates `(3, n_points)`.
   integer(I4P),                    intent(in)           :: conn0(:)      !< 0-based VTK connectivity.
   integer(I4P),                    intent(in)           :: offsets0(:)   !< VTK cumulative end offsets.
   integer(I4P),                    intent(in)           :: cell_types(:) !< VTK cell types.
   real(R8P),                       intent(in), optional :: time          !< Physical time.
   integer(I8P),                    intent(in), optional :: iteration     !< Solver iteration.
   integer(I4P),                    intent(out)          :: iostat        !< 0 on success.
   character(len=:), allocatable,   intent(out)          :: iomsg         !< Error message.
   integer(I4P), allocatable                             :: conn1(:), cstart(:) !< 1-based connectivity & starts.
   integer(I4P)                                          :: nc, c         !< Counters.

   nc = size(cell_types, kind=I4P)
   if (nc < 1_I4P) then
      call fail('unstructured mesh: VTK dataset has 0 cells', iostat, iomsg)
      return
   endif
   allocate(cstart(nc + 1_I4P))
   if (size(offsets0, kind=I4P) == nc) then
      cstart(1) = 1_I4P
      do c = 1_I4P, nc
         cstart(c + 1_I4P) = offsets0(c) + 1_I4P
      enddo
   elseif (size(offsets0, kind=I4P) == nc + 1_I4P) then
      do c = 1_I4P, nc + 1_I4P
         cstart(c) = offsets0(c) + 1_I4P
      enddo
   else
      call fail('unstructured mesh: VTK offsets length must equal n_cells or n_cells + 1', iostat, iomsg)
      return
   endif
   allocate(conn1(size(conn0)))
   conn1 = conn0 + 1_I4P
   call self%init(xyz=xyz, conn=conn1, cell_start=cstart, cell_types=cell_types, &
                  time=time, iteration=iteration, iostat=iostat, iomsg=iomsg)
   endsubroutine init_vtk

   !--- Fields, constants, macros, and metadata -------------------------------------------------------------------------

   pure subroutine set_point_field(self, name, values, units, iostat, iomsg)
   !< Add or overwrite a point scalar field `name` of length `self%n_points`.
   class(unstructured_mesh_object), intent(inout)        :: self      !< Unstructured mesh.
   character(len=*),                intent(in)           :: name      !< Field name.
   real(R8P),                       intent(in)           :: values(:) !< Field values `(n_points)`.
   character(len=*),                intent(in), optional :: units     !< Optional units string.
   integer(I4P),                    intent(out)          :: iostat    !< 0 on success.
   character(len=:), allocatable,   intent(out)          :: iomsg     !< Error message.
   integer(I4P)                                          :: idx, n    !< Index, count.
   character(len=MESH_NAME_LEN), allocatable             :: nnames(:), nunits(:) !< Grown metadata.
   type(unst_field),             allocatable             :: nfields(:)           !< Grown field array.
   character(len=MESH_NAME_LEN)                          :: uname     !< Trimmed units.

   iostat = 0_I4P
   iomsg = ''
   if (self%n_points < 1_I4P) then
      call fail('unstructured mesh: cannot set point field before init', iostat, iomsg)
      return
   endif
   if (size(values, kind=I4P) /= self%n_points) then
      call fail('point field '//trim(name)//': length '//int_str(int(size(values, kind=I4P), I8P))// &
                ', expected '//int_str(int(self%n_points, I8P)), iostat, iomsg)
      return
   endif
   uname = ''
   if (present(units)) uname = adjustl(units)
   idx = self%point_field_index(name)
   if (idx > 0_I4P) then
      self%point_fields(idx)%v = values
      if (present(units)) self%point_field_units(idx) = uname
      return
   endif
   n = size(self%point_fields, kind=I4P)
   allocate(nnames(n + 1_I4P), nunits(n + 1_I4P), nfields(n + 1_I4P))
   if (n > 0_I4P) then
      nnames(1:n)  = self%point_field_names(1:n)
      nunits(1:n)  = self%point_field_units(1:n)
      do idx = 1_I4P, n
         if (allocated(self%point_fields(idx)%v)) then
            allocate(nfields(idx)%v(size(self%point_fields(idx)%v)))
            nfields(idx)%v = self%point_fields(idx)%v
         endif
      enddo
   endif
   nnames(n + 1_I4P) = adjustl(name)
   nunits(n + 1_I4P) = uname
   allocate(nfields(n + 1_I4P)%v(self%n_points))
   nfields(n + 1_I4P)%v = values
   call move_alloc(nnames,  self%point_field_names)
   call move_alloc(nunits,  self%point_field_units)
   call move_alloc(nfields, self%point_fields)
   endsubroutine set_point_field

   pure subroutine set_cell_field(self, name, values, units, iostat, iomsg)
   !< Add or overwrite a cell scalar field `name` of length `self%n_cells`.
   class(unstructured_mesh_object), intent(inout)        :: self      !< Unstructured mesh.
   character(len=*),                intent(in)           :: name      !< Field name.
   real(R8P),                       intent(in)           :: values(:) !< Field values `(n_cells)`.
   character(len=*),                intent(in), optional :: units     !< Optional units string.
   integer(I4P),                    intent(out)          :: iostat    !< 0 on success.
   character(len=:), allocatable,   intent(out)          :: iomsg     !< Error message.
   integer(I4P)                                          :: idx, n    !< Index, count.
   character(len=MESH_NAME_LEN), allocatable             :: nnames(:), nunits(:) !< Grown metadata.
   type(unst_field),             allocatable             :: nfields(:)           !< Grown field array.
   character(len=MESH_NAME_LEN)                          :: uname     !< Trimmed units.

   iostat = 0_I4P
   iomsg = ''
   if (self%n_cells < 1_I4P) then
      call fail('unstructured mesh: cannot set cell field before init', iostat, iomsg)
      return
   endif
   if (size(values, kind=I4P) /= self%n_cells) then
      call fail('cell field '//trim(name)//': length '//int_str(int(size(values, kind=I4P), I8P))// &
                ', expected '//int_str(int(self%n_cells, I8P)), iostat, iomsg)
      return
   endif
   uname = ''
   if (present(units)) uname = adjustl(units)
   idx = self%cell_field_index(name)
   if (idx > 0_I4P) then
      self%cell_fields(idx)%v = values
      if (present(units)) self%cell_field_units(idx) = uname
      return
   endif
   n = size(self%cell_fields, kind=I4P)
   allocate(nnames(n + 1_I4P), nunits(n + 1_I4P), nfields(n + 1_I4P))
   if (n > 0_I4P) then
      nnames(1:n)  = self%cell_field_names(1:n)
      nunits(1:n)  = self%cell_field_units(1:n)
      do idx = 1_I4P, n
         if (allocated(self%cell_fields(idx)%v)) then
            allocate(nfields(idx)%v(size(self%cell_fields(idx)%v)))
            nfields(idx)%v = self%cell_fields(idx)%v
         endif
      enddo
   endif
   nnames(n + 1_I4P) = adjustl(name)
   nunits(n + 1_I4P) = uname
   allocate(nfields(n + 1_I4P)%v(self%n_cells))
   nfields(n + 1_I4P)%v = values
   call move_alloc(nnames,  self%cell_field_names)
   call move_alloc(nunits,  self%cell_field_units)
   call move_alloc(nfields, self%cell_fields)
   endsubroutine set_cell_field

   pure subroutine set_constant(self, name, value)
   !< Add or overwrite a run constant `name = value`.
   class(unstructured_mesh_object), intent(inout) :: self  !< Unstructured mesh.
   character(len=*),                intent(in)    :: name  !< Constant name.
   real(R8P),                       intent(in)    :: value !< Constant value.
   integer(I4P)                                   :: i, n  !< Counters.
   character(len=MESH_NAME_LEN), allocatable      :: nnames(:)  !< Grown names.
   real(R8P),                    allocatable      :: nvalues(:) !< Grown values.

   if (.not. allocated(self%constant_names)) then
      allocate(self%constant_names(0), self%constant_values(0))
   endif
   n = size(self%constant_names, kind=I4P)
   do i = 1_I4P, n
      if (trim(self%constant_names(i)) == trim(adjustl(name))) then
         self%constant_values(i) = value
         return
      endif
   enddo
   allocate(nnames(n + 1_I4P), nvalues(n + 1_I4P))
   if (n > 0_I4P) then
      nnames(1:n)  = self%constant_names(1:n)
      nvalues(1:n) = self%constant_values(1:n)
   endif
   nnames(n + 1_I4P)  = adjustl(name)
   nvalues(n + 1_I4P) = value
   call move_alloc(nnames,  self%constant_names)
   call move_alloc(nvalues, self%constant_values)
   endsubroutine set_constant

   pure subroutine set_macro(self, name, expr)
   !< Add or overwrite a reusable field macro `name = expr`.
   class(unstructured_mesh_object), intent(inout) :: self !< Unstructured mesh.
   character(len=*),                intent(in)    :: name !< Macro name.
   character(len=*),                intent(in)    :: expr !< Macro expression.
   integer(I4P)                                   :: i, n !< Counters.
   character(len=MESH_NAME_LEN), allocatable      :: nnames(:) !< Grown names.
   character(len=MESH_EXPR_LEN), allocatable      :: nexprs(:) !< Grown expressions.

   if (.not. allocated(self%macro_names)) then
      allocate(self%macro_names(0), self%macro_exprs(0))
   endif
   n = size(self%macro_names, kind=I4P)
   do i = 1_I4P, n
      if (trim(self%macro_names(i)) == trim(adjustl(name))) then
         self%macro_exprs(i) = adjustl(expr)
         return
      endif
   enddo
   allocate(nnames(n + 1_I4P), nexprs(n + 1_I4P))
   if (n > 0_I4P) then
      nnames(1:n) = self%macro_names(1:n)
      nexprs(1:n) = self%macro_exprs(1:n)
   endif
   nnames(n + 1_I4P) = adjustl(name)
   nexprs(n + 1_I4P) = adjustl(expr)
   call move_alloc(nnames, self%macro_names)
   call move_alloc(nexprs, self%macro_exprs)
   endsubroutine set_macro

   pure function point_field_index(self, name) result(idx)
   !< Return the index of point field `name`, or 0 if not present.
   class(unstructured_mesh_object), intent(in) :: self   !< Unstructured mesh.
   character(len=*),                intent(in) :: name   !< Field name.
   integer(I4P)                                :: idx    !< Index or 0.
   integer(I4P)                                :: i      !< Counter.
   character(len=MESH_NAME_LEN)                :: target !< Trimmed name.

   idx = 0_I4P
   if (.not. allocated(self%point_field_names)) return
   target = adjustl(name)
   do i = 1_I4P, size(self%point_field_names, kind=I4P)
      if (trim(self%point_field_names(i)) == trim(target)) then
         idx = i
         return
      endif
   enddo
   endfunction point_field_index

   pure function cell_field_index(self, name) result(idx)
   !< Return the index of cell field `name`, or 0 if not present.
   class(unstructured_mesh_object), intent(in) :: self   !< Unstructured mesh.
   character(len=*),                intent(in) :: name   !< Field name.
   integer(I4P)                                :: idx    !< Index or 0.
   integer(I4P)                                :: i      !< Counter.
   character(len=MESH_NAME_LEN)                :: target !< Trimmed name.

   idx = 0_I4P
   if (.not. allocated(self%cell_field_names)) return
   target = adjustl(name)
   do i = 1_I4P, size(self%cell_field_names, kind=I4P)
      if (trim(self%cell_field_names(i)) == trim(target)) then
         idx = i
         return
      endif
   enddo
   endfunction cell_field_index

   pure function has_field(self, name) result(yes)
   !< Return `.true.` if `name` exists as a point field or a cell field.
   class(unstructured_mesh_object), intent(in) :: self !< Unstructured mesh.
   character(len=*),                intent(in) :: name !< Field name.
   logical                                     :: yes  !< Exists flag.

   yes = (self%point_field_index(name) > 0_I4P .or. self%cell_field_index(name) > 0_I4P)
   endfunction has_field

   pure function field_names_list(self) result(list)
   !< Format all point and cell field names as a readable message list.
   class(unstructured_mesh_object), intent(in) :: self !< Unstructured mesh.
   character(len=:), allocatable               :: list !< Formatted list.
   integer(I4P)                                :: i    !< Counter.

   list = ''
   if (allocated(self%point_field_names)) then
      do i = 1_I4P, size(self%point_field_names, kind=I4P)
         if (len(list) > 0) list = list//', '
         list = list//trim(self%point_field_names(i))
      enddo
   endif
   if (allocated(self%cell_field_names)) then
      do i = 1_I4P, size(self%cell_field_names, kind=I4P)
         if (self%point_field_index(self%cell_field_names(i)) > 0_I4P) cycle
         if (len(list) > 0) list = list//', '
         list = list//trim(self%cell_field_names(i))
      enddo
   endif
   if (len(list) == 0) list = '(no fields)'
   endfunction field_names_list

   pure subroutine bounds(self, lo, hi)
   !< Return the global bounding box `[lo, hi]` of the mesh.
   class(unstructured_mesh_object), intent(in)  :: self  !< Unstructured mesh.
   real(R8P),                       intent(out) :: lo(3) !< Minimum corner.
   real(R8P),                       intent(out) :: hi(3) !< Maximum corner.

   lo = self%lo
   hi = self%hi
   endsubroutine bounds

   pure function cell_nverts(self, c) result(nv)
   !< Return the number of vertices of cell `c`.
   class(unstructured_mesh_object), intent(in) :: self !< Unstructured mesh.
   integer(I4P),                    intent(in) :: c    !< Cell index (1..n_cells).
   integer(I4P)                                :: nv   !< Vertex count.

   nv = self%cell_start(c + 1_I4P) - self%cell_start(c)
   endfunction cell_nverts

   pure function cell_centroid(self, c) result(cent)
   !< Return the vertex-average centroid of cell `c`.
   class(unstructured_mesh_object), intent(in) :: self    !< Unstructured mesh.
   integer(I4P),                    intent(in) :: c       !< Cell index.
   real(R8P)                                   :: cent(3) !< Centroid coordinates.
   integer(I4P)                                :: s, e, k !< Counters.

   s = self%cell_start(c)
   e = self%cell_start(c + 1_I4P) - 1_I4P
   cent = 0.0_R8P
   do k = s, e
      cent = cent + self%xyz(:, self%conn(k))
   enddo
   cent = cent / real(e - s + 1_I4P, R8P)
   endfunction cell_centroid

   pure function cell_measure(self, c) result(meas)
   !< Return the positive area (2D) or volume (3D) of cell `c`.
   class(unstructured_mesh_object), intent(in) :: self          !< Unstructured mesh.
   integer(I4P),                    intent(in) :: c             !< Cell index.
   real(R8P)                                   :: meas          !< Area or volume.
   integer(I4P)                                :: s, t, nt      !< Counters.
   real(R8P)                                   :: a(3), b(3), d(3), e(3) !< Vertices.
   real(R8P)                                   :: txyz(3, 4, 12) !< Tetrahedra coordinates.
   integer(I4P)                                :: tvid(4, 12)   !< Tetrahedra vertex IDs.
   logical                                     :: tcen(4, 12)   !< Centroid flags.

   s = self%cell_start(c)
   select case (self%cell_types(c))
   case (VTK_TRIANGLE)
      a = self%xyz(:, self%conn(s))
      b = self%xyz(:, self%conn(s + 1_I4P))
      d = self%xyz(:, self%conn(s + 2_I4P))
      meas = 0.5_R8P * norm2(cross3(b - a, d - a))
   case (VTK_QUAD)
      a = self%xyz(:, self%conn(s))
      b = self%xyz(:, self%conn(s + 1_I4P))
      d = self%xyz(:, self%conn(s + 2_I4P))
      e = self%xyz(:, self%conn(s + 3_I4P))
      meas = 0.5_R8P * (norm2(cross3(b - a, d - a)) + norm2(cross3(d - a, e - a)))
   case default
      call self%decompose_cell_to_tets(c, txyz, tvid, tcen, nt)
      meas = 0.0_R8P
      do t = 1_I4P, nt
         meas = meas + abs(tet_signed_volume(txyz(:, 1, t), txyz(:, 2, t), txyz(:, 3, t), txyz(:, 4, t)))
      enddo
   endselect
   endfunction cell_measure

   !--- Flat AABB BVH construction & queries ----------------------------------------------------------------------------

   pure subroutine build_bvh(self)
   !< Build a flat median-split AABB BVH over `1:self%n_cells` using an explicit stack (no recursion).
   class(unstructured_mesh_object), intent(inout) :: self      !< Unstructured mesh.
   integer(I4P)                                   :: n, max_nodes, next_node !< Counts.
   integer(I4P)                                   :: i, sp, nid, f, c, mid, axis !< Stack state.
   real(R8P), allocatable                         :: ccent(:,:) !< Per-cell AABB centers.
   real(R8P)                                      :: blo(3), bhi(3), extent(3), split_val !< Split state.
   integer(I4P)                                   :: stack_id(128), stack_f(128), stack_c(128) !< Build stack.
   integer(I4P)                                   :: lidx, ridx, tmp !< Partition pointers.

   n = self%n_cells
   if (allocated(self%bvh)) deallocate(self%bvh)
   if (allocated(self%cell_order)) deallocate(self%cell_order)
   if (n < 1_I4P) return

   allocate(self%cell_order(n), ccent(3, n))
   do i = 1_I4P, n
      self%cell_order(i) = i
      ccent(:, i) = 0.5_R8P * (self%cell_lo(:, i) + self%cell_hi(:, i))
   enddo

   max_nodes = max(2_I4P * n + 1_I4P, 4_I4P)
   allocate(self%bvh(max_nodes))
   next_node = 1_I4P
   sp = 1_I4P
   stack_id(1) = 1_I4P
   stack_f(1)  = 1_I4P
   stack_c(1)  = n

   do while (sp > 0_I4P)
      nid = stack_id(sp)
      f   = stack_f(sp)
      c   = stack_c(sp)
      sp  = sp - 1_I4P

      blo = huge(1.0_R8P)
      bhi = -huge(1.0_R8P)
      do i = f, f + c - 1_I4P
         blo = min(blo, self%cell_lo(:, self%cell_order(i)))
         bhi = max(bhi, self%cell_hi(:, self%cell_order(i)))
      enddo
      self%bvh(nid)%lo = blo
      self%bvh(nid)%hi = bhi

      if (c <= BVH_LEAF_MAX .or. sp >= 124_I4P) then
         self%bvh(nid)%left  = 0_I4P
         self%bvh(nid)%right = 0_I4P
         self%bvh(nid)%first = f
         self%bvh(nid)%count = c
         cycle
      endif

      extent = bhi - blo
      axis = 1_I4P
      if (extent(2) > extent(axis)) axis = 2_I4P
      if (.not. self%is_2d .and. extent(3) > extent(axis)) axis = 3_I4P
      split_val = 0.5_R8P * (blo(axis) + bhi(axis))

      lidx = f
      ridx = f + c - 1_I4P
      do while (lidx <= ridx)
         if (ccent(axis, self%cell_order(lidx)) < split_val) then
            lidx = lidx + 1_I4P
         else
            tmp = self%cell_order(lidx)
            self%cell_order(lidx) = self%cell_order(ridx)
            self%cell_order(ridx) = tmp
            ridx = ridx - 1_I4P
         endif
      enddo
      mid = lidx - f
      if (mid <= 0_I4P .or. mid >= c) mid = c / 2_I4P

      self%bvh(nid)%left  = next_node + 1_I4P
      self%bvh(nid)%right = next_node + 2_I4P
      self%bvh(nid)%first = 0_I4P
      self%bvh(nid)%count = 0_I4P
      next_node = next_node + 2_I4P

      sp = sp + 1_I4P
      stack_id(sp) = self%bvh(nid)%right
      stack_f(sp)  = f + mid
      stack_c(sp)  = c - mid
      sp = sp + 1_I4P
      stack_id(sp) = self%bvh(nid)%left
      stack_f(sp)  = f
      stack_c(sp)  = mid
   enddo

   block
      type(unst_bvh_node), allocatable :: trimmed(:)
      allocate(trimmed(next_node))
      trimmed = self%bvh(1:next_node)
      call move_alloc(trimmed, self%bvh)
   endblock
   endsubroutine build_bvh

   pure subroutine query_aabb_cells(self, qlo, qhi, cells, n_found)
   !< Return all cell indices whose AABB overlaps `[qlo, qhi]`.
   class(unstructured_mesh_object), intent(in)  :: self       !< Unstructured mesh.
   real(R8P),                       intent(in)  :: qlo(3)     !< Query min corner.
   real(R8P),                       intent(in)  :: qhi(3)     !< Query max corner.
   integer(I4P), allocatable,       intent(out) :: cells(:)   !< Matching cell indices.
   integer(I4P),                    intent(out) :: n_found    !< Number of matching cells.
   integer(I4P)                                 :: stack(128), sp, nid, i, cid, cap !< Traversal.
   integer(I4P), allocatable                    :: buf(:), grown(:) !< Dynamic list.

   n_found = 0_I4P
   if (self%n_cells < 1_I4P .or. .not. allocated(self%bvh)) then
      allocate(cells(0))
      return
   endif
   cap = 64_I4P
   allocate(buf(cap))
   sp = 1_I4P
   stack(1) = 1_I4P
   do while (sp > 0_I4P)
      nid = stack(sp)
      sp = sp - 1_I4P
      if (.not. aabb_overlap(qlo, qhi, self%bvh(nid)%lo, self%bvh(nid)%hi, self%is_2d)) cycle
      if (self%bvh(nid)%left == 0_I4P) then
         do i = self%bvh(nid)%first, self%bvh(nid)%first + self%bvh(nid)%count - 1_I4P
            cid = self%cell_order(i)
            if (aabb_overlap(qlo, qhi, self%cell_lo(:, cid), self%cell_hi(:, cid), self%is_2d)) then
               if (n_found >= cap) then
                  cap = 2_I4P * cap
                  allocate(grown(cap))
                  grown(1:n_found) = buf(1:n_found)
                  call move_alloc(grown, buf)
               endif
               n_found = n_found + 1_I4P
               buf(n_found) = cid
            endif
         enddo
      else
         sp = sp + 1_I4P ; stack(sp) = self%bvh(nid)%right
         sp = sp + 1_I4P ; stack(sp) = self%bvh(nid)%left
      endif
   enddo
   allocate(cells(n_found))
   if (n_found > 0_I4P) cells = buf(1:n_found)
   endsubroutine query_aabb_cells

   pure subroutine query_plane_cells(self, normal, origin, cells, n_found)
   !< Return all cell indices whose AABB intersects the plane `dot(x - origin, normal) = 0`.
   class(unstructured_mesh_object), intent(in)  :: self      !< Unstructured mesh.
   real(R8P),                       intent(in)  :: normal(3) !< Plane normal vector.
   real(R8P),                       intent(in)  :: origin(3) !< Point on the plane.
   integer(I4P), allocatable,       intent(out) :: cells(:)  !< Matching cell indices.
   integer(I4P),                    intent(out) :: n_found   !< Number of matching cells.
   integer(I4P)                                 :: stack(128), sp, nid, i, cid, cap !< Traversal.
   integer(I4P), allocatable                    :: buf(:), grown(:) !< Dynamic list.
   real(R8P)                                    :: pad       !< Numerical plane tolerance.

   n_found = 0_I4P
   if (self%n_cells < 1_I4P .or. .not. allocated(self%bvh)) then
      allocate(cells(0))
      return
   endif
   pad = 1.0e-12_R8P * max(norm2(self%hi - self%lo), 1.0_R8P) * max(norm2(normal), 1.0_R8P)
   cap = 64_I4P
   allocate(buf(cap))
   sp = 1_I4P
   stack(1) = 1_I4P
   do while (sp > 0_I4P)
      nid = stack(sp)
      sp = sp - 1_I4P
      if (.not. aabb_hits_plane(self%bvh(nid)%lo, self%bvh(nid)%hi, normal, origin, pad)) cycle
      if (self%bvh(nid)%left == 0_I4P) then
         do i = self%bvh(nid)%first, self%bvh(nid)%first + self%bvh(nid)%count - 1_I4P
            cid = self%cell_order(i)
            if (aabb_hits_plane(self%cell_lo(:, cid), self%cell_hi(:, cid), normal, origin, pad)) then
               if (n_found >= cap) then
                  cap = 2_I4P * cap
                  allocate(grown(cap))
                  grown(1:n_found) = buf(1:n_found)
                  call move_alloc(grown, buf)
               endif
               n_found = n_found + 1_I4P
               buf(n_found) = cid
            endif
         enddo
      else
         sp = sp + 1_I4P ; stack(sp) = self%bvh(nid)%right
         sp = sp + 1_I4P ; stack(sp) = self%bvh(nid)%left
      endif
   enddo
   allocate(cells(n_found))
   if (n_found > 0_I4P) cells = buf(1:n_found)
   endsubroutine query_plane_cells

   !--- Point location & field evaluation -------------------------------------------------------------------------------

   pure subroutine locate_point(self, p, cell, weights, n_weights, use_bvh)
   !< Locate the cell containing `p(3)` and compute its vertex shape-function weights `weights(1:n_weights)`.
   !< Sets `cell = 0` and `n_weights = 0` when `p` lies outside all cells.
   class(unstructured_mesh_object), intent(in)           :: self       !< Unstructured mesh.
   real(R8P),                       intent(in)           :: p(3)       !< Query point.
   integer(I4P),                    intent(out)          :: cell       !< Containing cell (0 if outside).
   real(R8P),                       intent(out)          :: weights(8) !< Interpolation weights (`1:n_weights`).
   integer(I4P),                    intent(out)          :: n_weights  !< Active weight count (`0` if outside).
   logical,                         intent(in), optional :: use_bvh    !< Use BVH (default `.true.`).
   logical                                               :: bvh_on, inside !< Traversal mode, hit flag.
   real(R8P)                                             :: pad, margin, best_margin, w(8) !< Tolerances & weights.
   integer(I4P)                                          :: stack(128), sp, nid, i, cid, nw !< Traversal state.

   cell = 0_I4P
   weights = 0.0_R8P
   n_weights = 0_I4P
   if (self%n_cells < 1_I4P) return
   pad = 1.0e-9_R8P * max(norm2(self%hi - self%lo), 1.0_R8P)
   if (.not. point_in_aabb(p, self%lo, self%hi, pad, self%is_2d)) return

   bvh_on = .true.
   if (present(use_bvh)) bvh_on = use_bvh
   best_margin = -huge(1.0_R8P)

   if (bvh_on .and. allocated(self%bvh)) then
      sp = 1_I4P
      stack(1) = 1_I4P
      do while (sp > 0_I4P)
         nid = stack(sp)
         sp = sp - 1_I4P
         if (.not. point_in_aabb(p, self%bvh(nid)%lo, self%bvh(nid)%hi, pad, self%is_2d)) cycle
         if (self%bvh(nid)%left == 0_I4P) then
            do i = self%bvh(nid)%first, self%bvh(nid)%first + self%bvh(nid)%count - 1_I4P
               cid = self%cell_order(i)
               if (.not. point_in_aabb(p, self%cell_lo(:, cid), self%cell_hi(:, cid), pad, self%is_2d)) cycle
               call point_in_cell(self, cid, p, inside, w, nw, margin)
               if (inside .and. margin > best_margin) then
                  best_margin = margin
                  cell = cid
                  weights = w
                  n_weights = nw
                  if (best_margin >= 0.0_R8P) return
               endif
            enddo
         else
            sp = sp + 1_I4P ; stack(sp) = self%bvh(nid)%right
            sp = sp + 1_I4P ; stack(sp) = self%bvh(nid)%left
         endif
      enddo
   else
      do cid = 1_I4P, self%n_cells
         if (.not. point_in_aabb(p, self%cell_lo(:, cid), self%cell_hi(:, cid), pad, self%is_2d)) cycle
         call point_in_cell(self, cid, p, inside, w, nw, margin)
         if (inside .and. margin > best_margin) then
            best_margin = margin
            cell = cid
            weights = w
            n_weights = nw
            if (best_margin >= 0.0_R8P) return
         endif
      enddo
   endif
   endsubroutine locate_point

   pure subroutine eval_point_field(self, p, values, val, found, use_bvh)
   !< Interpolate a point-field array `values(1:self%n_points)` at `p(3)`.
   class(unstructured_mesh_object), intent(in)           :: self      !< Unstructured mesh.
   real(R8P),                       intent(in)           :: p(3)      !< Query point.
   real(R8P),                       intent(in)           :: values(:) !< Point scalar values.
   real(R8P),                       intent(out)          :: val       !< Interpolated value (NaN if outside).
   logical,                         intent(out)          :: found     !< True if `p` lies in the mesh.
   logical,                         intent(in), optional :: use_bvh   !< Use BVH (default `.true.`).
   integer(I4P)                                          :: cell, nw, s, k !< Cell & weights.
   real(R8P)                                             :: w(8)      !< Shape weights.

   call self%locate_point(p, cell, w, nw, use_bvh=use_bvh)
   if (cell == 0_I4P) then
      found = .false.
      val = ieee_value(1.0_R8P, ieee_quiet_nan)
      return
   endif
   found = .true.
   s = self%cell_start(cell)
   val = 0.0_R8P
   do k = 1_I4P, nw
      val = val + w(k) * values(self%conn(s + k - 1_I4P))
   enddo
   endsubroutine eval_point_field

   pure subroutine eval_cell_field(self, p, values, val, found, use_bvh)
   !< Sample a cell-field array `values(1:self%n_cells)` at `p(3)`.
   class(unstructured_mesh_object), intent(in)           :: self      !< Unstructured mesh.
   real(R8P),                       intent(in)           :: p(3)      !< Query point.
   real(R8P),                       intent(in)           :: values(:) !< Cell scalar values.
   real(R8P),                       intent(out)          :: val       !< Cell value (NaN if outside).
   logical,                         intent(out)          :: found     !< True if `p` lies in the mesh.
   logical,                         intent(in), optional :: use_bvh   !< Use BVH (default `.true.`).
   integer(I4P)                                          :: cell, nw  !< Cell index.
   real(R8P)                                             :: w(8)      !< Shape weights (unused).

   call self%locate_point(p, cell, w, nw, use_bvh=use_bvh)
   if (cell == 0_I4P) then
      found = .false.
      val = ieee_value(1.0_R8P, ieee_quiet_nan)
      return
   endif
   found = .true.
   val = values(cell)
   endsubroutine eval_cell_field

   pure subroutine eval_field(self, name, p, val, found, use_bvh)
   !< Evaluate named point field (preferred) or cell field at `p(3)`.
   class(unstructured_mesh_object), intent(in)           :: self    !< Unstructured mesh.
   character(len=*),                intent(in)           :: name    !< Field name.
   real(R8P),                       intent(in)           :: p(3)    !< Query point.
   real(R8P),                       intent(out)          :: val     !< Value (NaN if missing/outside).
   logical,                         intent(out)          :: found   !< True if evaluated.
   logical,                         intent(in), optional :: use_bvh !< Use BVH (default `.true.`).
   integer(I4P)                                          :: idx     !< Field index.

   idx = self%point_field_index(name)
   if (idx > 0_I4P) then
      call self%eval_point_field(p, self%point_fields(idx)%v, val, found, use_bvh=use_bvh)
      return
   endif
   idx = self%cell_field_index(name)
   if (idx > 0_I4P) then
      call self%eval_cell_field(p, self%cell_fields(idx)%v, val, found, use_bvh=use_bvh)
      return
   endif
   found = .false.
   val = ieee_value(1.0_R8P, ieee_quiet_nan)
   endsubroutine eval_field

   !--- Deterministic watertight tetrahedral decomposition --------------------------------------------------------------

   pure subroutine decompose_cell_to_tets(self, c, tet_xyz, tet_vid, tet_is_center, n_tets)
   !< Decompose 3D cell `c` into `n_tets` (<= 12) positive-volume tetrahedra with deterministic
   !< minimum-global-vertex-ID quad-face diagonal tie-breaking so adjacent hex/wedge/pyramid cells match
   !< across every shared quad face with zero cracks.
   !< For `VTK_HEXAHEDRON`, vertex 4 of each of the 12 tets is the cell centroid (`tet_is_center(4, t) = .true.`).
   class(unstructured_mesh_object), intent(in)  :: self                 !< Unstructured mesh.
   integer(I4P),                    intent(in)  :: c                    !< Cell index.
   real(R8P),                       intent(out) :: tet_xyz(3, 4, 12)    !< Tetrahedron vertex coordinates.
   integer(I4P),                    intent(out) :: tet_vid(4, 12)       !< Global 1-based vertex IDs (0 for centroid).
   logical,                         intent(out) :: tet_is_center(4, 12) !< True at centroid slot.
   integer(I4P),                    intent(out) :: n_tets               !< Number of tetrahedra (0 for 2D cells).
   integer(I4P)                                 :: s, v(8), p(6), minpos, k, f, fa, fb, fc, fd !< Indices.
   integer(I4P), parameter                      :: HEX_FACES(4, 6) = reshape([ &
      1_I4P, 4_I4P, 3_I4P, 2_I4P, &
      5_I4P, 6_I4P, 7_I4P, 8_I4P, &
      1_I4P, 2_I4P, 6_I4P, 5_I4P, &
      4_I4P, 8_I4P, 7_I4P, 3_I4P, &
      1_I4P, 5_I4P, 8_I4P, 4_I4P, &
      2_I4P, 3_I4P, 7_I4P, 6_I4P], [4, 6]) !< Outward-CCW hex quad faces.
   real(R8P)                                    :: cent(3)              !< Hex centroid.

   tet_xyz       = 0.0_R8P
   tet_vid       = 0_I4P
   tet_is_center = .false.
   n_tets        = 0_I4P
   s = self%cell_start(c)

   select case (self%cell_types(c))
   case (VTK_TETRA)
      v(1:4) = self%conn(s:s + 3_I4P)
      n_tets = 1_I4P
      call emit_tet(self%xyz, v(1), v(2), v(3), v(4), tet_xyz(:, :, 1), tet_vid(:, 1))

   case (VTK_PYRAMID)
      v(1:5) = self%conn(s:s + 4_I4P)
      n_tets = 2_I4P
      if (min(v(1), v(3)) < min(v(2), v(4))) then
         call emit_tet(self%xyz, v(1), v(2), v(3), v(5), tet_xyz(:, :, 1), tet_vid(:, 1))
         call emit_tet(self%xyz, v(1), v(3), v(4), v(5), tet_xyz(:, :, 2), tet_vid(:, 2))
      else
         call emit_tet(self%xyz, v(1), v(2), v(4), v(5), tet_xyz(:, :, 1), tet_vid(:, 1))
         call emit_tet(self%xyz, v(2), v(3), v(4), v(5), tet_xyz(:, :, 2), tet_vid(:, 2))
      endif

   case (VTK_WEDGE)
      v(1:6) = self%conn(s:s + 5_I4P)
      minpos = 1_I4P
      do k = 2_I4P, 6_I4P
         if (v(k) < v(minpos)) minpos = k
      enddo
      select case (minpos)
      case (1_I4P)
         p = [v(1), v(2), v(3), v(4), v(5), v(6)]
      case (2_I4P)
         p = [v(2), v(3), v(1), v(5), v(6), v(4)]
      case (3_I4P)
         p = [v(3), v(1), v(2), v(6), v(4), v(5)]
      case (4_I4P)
         p = [v(4), v(5), v(6), v(1), v(2), v(3)]
      case (5_I4P)
         p = [v(5), v(6), v(4), v(2), v(3), v(1)]
      case default
         p = [v(6), v(4), v(5), v(3), v(1), v(2)]
      endselect
      n_tets = 3_I4P
      if (min(p(2), p(6)) < min(p(3), p(5))) then
         call emit_tet(self%xyz, p(1), p(2), p(3), p(6), tet_xyz(:, :, 1), tet_vid(:, 1))
         call emit_tet(self%xyz, p(1), p(2), p(6), p(5), tet_xyz(:, :, 2), tet_vid(:, 2))
         call emit_tet(self%xyz, p(1), p(5), p(6), p(4), tet_xyz(:, :, 3), tet_vid(:, 3))
      else
         call emit_tet(self%xyz, p(1), p(2), p(3), p(5), tet_xyz(:, :, 1), tet_vid(:, 1))
         call emit_tet(self%xyz, p(1), p(5), p(3), p(6), tet_xyz(:, :, 2), tet_vid(:, 2))
         call emit_tet(self%xyz, p(1), p(5), p(6), p(4), tet_xyz(:, :, 3), tet_vid(:, 3))
      endif

   case (VTK_HEXAHEDRON)
      v(1:8) = self%conn(s:s + 7_I4P)
      cent = 0.125_R8P * (self%xyz(:, v(1)) + self%xyz(:, v(2)) + self%xyz(:, v(3)) + self%xyz(:, v(4)) + &
                          self%xyz(:, v(5)) + self%xyz(:, v(6)) + self%xyz(:, v(7)) + self%xyz(:, v(8)))
      n_tets = 0_I4P
      do f = 1_I4P, 6_I4P
         fa = v(HEX_FACES(1, f))
         fb = v(HEX_FACES(2, f))
         fc = v(HEX_FACES(3, f))
         fd = v(HEX_FACES(4, f))
         if (min(fa, fc) < min(fb, fd)) then
            n_tets = n_tets + 1_I4P
            call emit_tet_center(self%xyz, fa, fc, fb, cent, tet_xyz(:, :, n_tets), tet_vid(:, n_tets), &
                                 tet_is_center(:, n_tets))
            n_tets = n_tets + 1_I4P
            call emit_tet_center(self%xyz, fa, fd, fc, cent, tet_xyz(:, :, n_tets), tet_vid(:, n_tets), &
                                 tet_is_center(:, n_tets))
         else
            n_tets = n_tets + 1_I4P
            call emit_tet_center(self%xyz, fa, fd, fb, cent, tet_xyz(:, :, n_tets), tet_vid(:, n_tets), &
                                 tet_is_center(:, n_tets))
            n_tets = n_tets + 1_I4P
            call emit_tet_center(self%xyz, fb, fd, fc, cent, tet_xyz(:, :, n_tets), tet_vid(:, n_tets), &
                                 tet_is_center(:, n_tets))
         endif
      enddo
   endselect
   endsubroutine decompose_cell_to_tets

   pure subroutine decompose_cell_tets_values(self, c, point_vals, tet_xyz, tet_val, n_tets)
   !< Decompose 3D cell `c` into `n_tets` watertight tetrahedra and evaluate nodal `point_vals(:)`
   !< at each tet vertex (using the 8-corner average at the hex centroid).
   class(unstructured_mesh_object), intent(in)  :: self              !< Unstructured mesh.
   integer(I4P),                    intent(in)  :: c                 !< Cell index.
   real(R8P),                       intent(in)  :: point_vals(:)     !< Point scalar field `(n_points)`.
   real(R8P),                       intent(out) :: tet_xyz(3, 4, 12) !< Tet vertex coordinates.
   real(R8P),                       intent(out) :: tet_val(4, 12)    !< Tet vertex scalar values.
   integer(I4P),                    intent(out) :: n_tets            !< Number of tets.
   integer(I4P)                                 :: tet_vid(4, 12)    !< Vertex IDs.
   logical                                      :: tet_cen(4, 12)    !< Centroid flags.
   integer(I4P)                                 :: s, t, k           !< Counters.
   real(R8P)                                    :: cval              !< Centroid field value.

   call self%decompose_cell_to_tets(c, tet_xyz, tet_vid, tet_cen, n_tets)
   tet_val = 0.0_R8P
   if (n_tets < 1_I4P) return
   cval = 0.0_R8P
   if (self%cell_types(c) == VTK_HEXAHEDRON) then
      s = self%cell_start(c)
      do k = 0_I4P, 7_I4P
         cval = cval + point_vals(self%conn(s + k))
      enddo
      cval = 0.125_R8P * cval
   endif
   do t = 1_I4P, n_tets
      do k = 1_I4P, 4_I4P
         if (tet_cen(k, t)) then
            tet_val(k, t) = cval
         else
            tet_val(k, t) = point_vals(tet_vid(k, t))
         endif
      enddo
   enddo
   endsubroutine decompose_cell_tets_values

   !--- Per-cell point location & shape functions -----------------------------------------------------------------------

   pure subroutine point_in_cell(self, c, p, inside, w, nw, margin)
   !< Test whether `p(3)` lies inside cell `c`, returning shape weights `w(1:nw)` and signed margin
   !< (`>= 0` strictly inside, `[-TOL, 0)` on boundary within tolerance).
   type(unstructured_mesh_object), intent(in)  :: self    !< Unstructured mesh.
   integer(I4P),                   intent(in)  :: c       !< Cell index.
   real(R8P),                      intent(in)  :: p(3)    !< Query point.
   logical,                        intent(out) :: inside  !< Containment flag.
   real(R8P),                      intent(out) :: w(8)    !< Shape weights.
   integer(I4P),                   intent(out) :: nw      !< Number of vertices.
   real(R8P),                      intent(out) :: margin  !< Minimum reference-coordinate margin.
   integer(I4P)                                :: s, v(8) !< Connectivity slice.
   real(R8P)                                   :: pts(3, 8), q2(2, 4), diag !< Cell vertex coordinates & scale.

   inside = .false.
   w      = 0.0_R8P
   margin = -huge(1.0_R8P)
   s      = self%cell_start(c)
   nw     = self%cell_start(c + 1_I4P) - s
   diag   = max(norm2(self%cell_hi(:, c) - self%cell_lo(:, c)), 1.0_R8P)

   select case (self%cell_types(c))
   case (VTK_TRIANGLE)
      v(1:3) = self%conn(s:s + 2_I4P)
      call locate_triangle_2d(p(1:2), self%xyz(1:2, v(1)), self%xyz(1:2, v(2)), self%xyz(1:2, v(3)), &
                              inside, w(1:3), margin)
   case (VTK_QUAD)
      v(1:4) = self%conn(s:s + 3_I4P)
      q2(:, 1) = self%xyz(1:2, v(1))
      q2(:, 2) = self%xyz(1:2, v(2))
      q2(:, 3) = self%xyz(1:2, v(3))
      q2(:, 4) = self%xyz(1:2, v(4))
      call locate_quad_2d(p(1:2), q2, diag, inside, w(1:4), margin)
   case (VTK_TETRA)
      v(1:4) = self%conn(s:s + 3_I4P)
      call locate_tetra_3d(p, self%xyz(:, v(1)), self%xyz(:, v(2)), self%xyz(:, v(3)), self%xyz(:, v(4)), &
                           inside, w(1:4), margin)
   case (VTK_PYRAMID)
      v(1:5) = self%conn(s:s + 4_I4P)
      call locate_pyramid_3d(p, self%xyz, v(1:5), inside, w(1:5), margin)
   case (VTK_WEDGE)
      v(1:6) = self%conn(s:s + 5_I4P)
      pts(:, 1) = self%xyz(:, v(1)) ; pts(:, 2) = self%xyz(:, v(2)) ; pts(:, 3) = self%xyz(:, v(3))
      pts(:, 4) = self%xyz(:, v(4)) ; pts(:, 5) = self%xyz(:, v(5)) ; pts(:, 6) = self%xyz(:, v(6))
      call locate_wedge_3d(p, pts(:, 1:6), diag, inside, w(1:6), margin)
   case (VTK_HEXAHEDRON)
      v(1:8) = self%conn(s:s + 7_I4P)
      pts(:, 1) = self%xyz(:, v(1)) ; pts(:, 2) = self%xyz(:, v(2))
      pts(:, 3) = self%xyz(:, v(3)) ; pts(:, 4) = self%xyz(:, v(4))
      pts(:, 5) = self%xyz(:, v(5)) ; pts(:, 6) = self%xyz(:, v(6))
      pts(:, 7) = self%xyz(:, v(7)) ; pts(:, 8) = self%xyz(:, v(8))
      call locate_hex_3d(p, pts(:, 1:8), diag, inside, w(1:8), margin)
   endselect
   endsubroutine point_in_cell

   pure subroutine locate_triangle_2d(p, a, b, c, inside, w, margin)
   !< Exact 2D barycentric containment and weights for a triangle `(a, b, c)`.
   real(R8P), intent(in)  :: p(2), a(2), b(2), c(2) !< Query point & triangle vertices.
   logical,   intent(out) :: inside                 !< Containment flag.
   real(R8P), intent(out) :: w(3)                   !< Barycentric weights.
   real(R8P), intent(out) :: margin                 !< Minimum weight.
   real(R8P)              :: e1(2), e2(2), d(2), det, invd !< Edges & determinant.
   real(R8P), parameter   :: TOL = 1.0e-9_R8P       !< Boundary tolerance.

   inside = .false.
   w = 0.0_R8P
   margin = -huge(1.0_R8P)
   e1 = b - a
   e2 = c - a
   det = e1(1) * e2(2) - e1(2) * e2(1)
   if (abs(det) <= 1.0e-30_R8P) return
   invd = 1.0_R8P / det
   d = p - a
   w(2) = (d(1) * e2(2) - d(2) * e2(1)) * invd
   w(3) = (e1(1) * d(2) - e1(2) * d(1)) * invd
   w(1) = 1.0_R8P - w(2) - w(3)
   margin = min(w(1), w(2), w(3))
   inside = margin >= -TOL
   endsubroutine locate_triangle_2d

   pure subroutine locate_quad_2d(p, q, diag, inside, w, margin)
   !< Bilinear isoparametric Newton-Raphson point location on `[-1, 1]^2` for quad `q(2, 4)`.
   real(R8P), intent(in)  :: p(2), q(2, 4), diag !< Query point, vertices, scale.
   logical,   intent(out) :: inside              !< Containment flag.
   real(R8P), intent(out) :: w(4)                !< Bilinear shape weights.
   real(R8P), intent(out) :: margin              !< Margin inside `[-1, 1]^2`.
   real(R8P)              :: xi, eta, res(2), j11, j12, j21, j22, det, dxi, deta, step !< Newton state.
   real(R8P)              :: n1, n2, n3, n4, dndx(4), dnde(4) !< Shape functions & derivatives.
   integer(I4P)           :: iter                !< Iteration counter.
   real(R8P), parameter   :: TOL = 1.0e-8_R8P    !< Reference-space tolerance.

   inside = .false.
   w = 0.0_R8P
   margin = -huge(1.0_R8P)
   xi  = 0.0_R8P
   eta = 0.0_R8P
   do iter = 1_I4P, 16_I4P
      n1 = 0.25_R8P * (1.0_R8P - xi) * (1.0_R8P - eta)
      n2 = 0.25_R8P * (1.0_R8P + xi) * (1.0_R8P - eta)
      n3 = 0.25_R8P * (1.0_R8P + xi) * (1.0_R8P + eta)
      n4 = 0.25_R8P * (1.0_R8P - xi) * (1.0_R8P + eta)
      res = p - (n1 * q(:, 1) + n2 * q(:, 2) + n3 * q(:, 3) + n4 * q(:, 4))
      if (norm2(res) <= 1.0e-13_R8P * diag) exit
      dndx = [-0.25_R8P * (1.0_R8P - eta),  0.25_R8P * (1.0_R8P - eta), &
               0.25_R8P * (1.0_R8P + eta), -0.25_R8P * (1.0_R8P + eta)]
      dnde = [-0.25_R8P * (1.0_R8P - xi),  -0.25_R8P * (1.0_R8P + xi),  &
               0.25_R8P * (1.0_R8P + xi),   0.25_R8P * (1.0_R8P - xi)]
      j11 = dot_product(dndx, q(1, :)) ; j12 = dot_product(dnde, q(1, :))
      j21 = dot_product(dndx, q(2, :)) ; j22 = dot_product(dnde, q(2, :))
      det = j11 * j22 - j12 * j21
      if (abs(det) <= 1.0e-30_R8P) return
      dxi  = ( j22 * res(1) - j12 * res(2)) / det
      deta = (-j21 * res(1) + j11 * res(2)) / det
      step = max(abs(dxi), abs(deta))
      if (step > 1.0_R8P) then
         dxi  = dxi / step
         deta = deta / step
      endif
      xi  = xi  + dxi
      eta = eta + deta
      if (abs(xi) > 10.0_R8P .or. abs(eta) > 10.0_R8P) return
      if (step <= 1.0e-13_R8P) exit
   enddo
   n1 = 0.25_R8P * (1.0_R8P - xi) * (1.0_R8P - eta)
   n2 = 0.25_R8P * (1.0_R8P + xi) * (1.0_R8P - eta)
   n3 = 0.25_R8P * (1.0_R8P + xi) * (1.0_R8P + eta)
   n4 = 0.25_R8P * (1.0_R8P - xi) * (1.0_R8P + eta)
   res = p - (n1 * q(:, 1) + n2 * q(:, 2) + n3 * q(:, 3) + n4 * q(:, 4))
   if (norm2(res) > 1.0e-8_R8P * diag) return
   margin = 1.0_R8P - max(abs(xi), abs(eta))
   if (margin >= -TOL) then
      inside = .true.
      w = [n1, n2, n3, n4]
   endif
   endsubroutine locate_quad_2d

   pure subroutine locate_tetra_3d(p, a, b, c, d, inside, w, margin)
   !< Exact 3D barycentric containment and weights for tetrahedron `(a, b, c, d)`.
   real(R8P), intent(in)  :: p(3), a(3), b(3), c(3), d(3) !< Query point & vertices.
   logical,   intent(out) :: inside                       !< Containment flag.
   real(R8P), intent(out) :: w(4)                         !< Barycentric weights.
   real(R8P), intent(out) :: margin                       !< Minimum barycentric weight.
   real(R8P)              :: e1(3), e2(3), e3(3), r(3), c1(3), c2(3), c3(3), det, invd !< Edges & cofactors.
   real(R8P), parameter   :: TOL = 1.0e-9_R8P             !< Boundary tolerance.

   inside = .false.
   w = 0.0_R8P
   margin = -huge(1.0_R8P)
   e1 = b - a
   e2 = c - a
   e3 = d - a
   c1 = cross3(e2, e3)
   det = dot_product(e1, c1)
   if (abs(det) <= 1.0e-30_R8P) return
   invd = 1.0_R8P / det
   r = p - a
   c2 = cross3(e3, e1)
   c3 = cross3(e1, e2)
   w(2) = dot_product(r, c1) * invd
   w(3) = dot_product(r, c2) * invd
   w(4) = dot_product(r, c3) * invd
   w(1) = 1.0_R8P - w(2) - w(3) - w(4)
   margin = min(w(1), w(2), w(3), w(4))
   inside = margin >= -TOL
   endsubroutine locate_tetra_3d

   pure subroutine locate_pyramid_3d(p, xyz, v, inside, w, margin)
   !< Exact 2-tetrahedron barycentric point location for pyramid `v(1:5)` (singularity-free at apex,
   !< consistent with min-vertex-ID base diagonal split).
   real(R8P),    intent(in)  :: p(3)     !< Query point.
   real(R8P),    intent(in)  :: xyz(:,:) !< Vertex coordinate array.
   integer(I4P), intent(in)  :: v(5)     !< Global 1-based vertex IDs of pyramid.
   logical,      intent(out) :: inside   !< Containment flag.
   real(R8P),    intent(out) :: w(5)     !< Interpolation weights.
   real(R8P),    intent(out) :: margin   !< Best barycentric margin.
   logical                   :: in1, in2 !< Per-tet flags.
   real(R8P)                 :: w1(4), w2(4), m1, m2 !< Per-tet weights & margins.

   inside = .false.
   w = 0.0_R8P
   margin = -huge(1.0_R8P)
   if (min(v(1), v(3)) < min(v(2), v(4))) then
      call locate_tetra_3d(p, xyz(:, v(1)), xyz(:, v(2)), xyz(:, v(3)), xyz(:, v(5)), in1, w1, m1)
      call locate_tetra_3d(p, xyz(:, v(1)), xyz(:, v(3)), xyz(:, v(4)), xyz(:, v(5)), in2, w2, m2)
      if (in1 .and. (.not. in2 .or. m1 >= m2)) then
         inside = .true. ; margin = m1
         w = [w1(1), w1(2), w1(3), 0.0_R8P, w1(4)]
      elseif (in2) then
         inside = .true. ; margin = m2
         w = [w2(1), 0.0_R8P, w2(2), w2(3), w2(4)]
      endif
   else
      call locate_tetra_3d(p, xyz(:, v(1)), xyz(:, v(2)), xyz(:, v(4)), xyz(:, v(5)), in1, w1, m1)
      call locate_tetra_3d(p, xyz(:, v(2)), xyz(:, v(3)), xyz(:, v(4)), xyz(:, v(5)), in2, w2, m2)
      if (in1 .and. (.not. in2 .or. m1 >= m2)) then
         inside = .true. ; margin = m1
         w = [w1(1), w1(2), 0.0_R8P, w1(3), w1(4)]
      elseif (in2) then
         inside = .true. ; margin = m2
         w = [0.0_R8P, w2(1), w2(2), w2(3), w2(4)]
      endif
   endif
   endsubroutine locate_pyramid_3d

   pure subroutine locate_wedge_3d(p, pts, diag, inside, w, margin)
   !< Isoparametric Newton-Raphson point location for triangular prism / wedge `pts(3, 6)`.
   real(R8P), intent(in)  :: p(3), pts(3, 6), diag !< Query point, vertices, scale.
   logical,   intent(out) :: inside                !< Containment flag.
   real(R8P), intent(out) :: w(6)                  !< Shape weights.
   real(R8P), intent(out) :: margin                !< Reference-space margin.
   real(R8P)              :: r, s, z, t, n(6), dr(6), ds(6), dz(6) !< Shape functions & derivs.
   real(R8P)              :: res(3), jac(3, 3), dxi(3), step !< Newton state.
   integer(I4P)           :: iter, k               !< Counters.
   logical                :: ok                    !< Linear solve flag.
   real(R8P), parameter   :: TOL = 1.0e-8_R8P      !< Reference-space tolerance.

   inside = .false.
   w = 0.0_R8P
   margin = -huge(1.0_R8P)
   r = 1.0_R8P / 3.0_R8P
   s = 1.0_R8P / 3.0_R8P
   z = 0.0_R8P
   do iter = 1_I4P, 16_I4P
      t = 1.0_R8P - r - s
      n = [0.5_R8P * t * (1.0_R8P - z), 0.5_R8P * r * (1.0_R8P - z), 0.5_R8P * s * (1.0_R8P - z), &
           0.5_R8P * t * (1.0_R8P + z), 0.5_R8P * r * (1.0_R8P + z), 0.5_R8P * s * (1.0_R8P + z)]
      res = p
      do k = 1_I4P, 6_I4P
         res = res - n(k) * pts(:, k)
      enddo
      if (norm2(res) <= 1.0e-13_R8P * diag) exit
      dr = [-0.5_R8P * (1.0_R8P - z),  0.5_R8P * (1.0_R8P - z), 0.0_R8P, &
            -0.5_R8P * (1.0_R8P + z),  0.5_R8P * (1.0_R8P + z), 0.0_R8P]
      ds = [-0.5_R8P * (1.0_R8P - z),  0.0_R8P, 0.5_R8P * (1.0_R8P - z), &
            -0.5_R8P * (1.0_R8P + z),  0.0_R8P, 0.5_R8P * (1.0_R8P + z)]
      dz = [-0.5_R8P * t, -0.5_R8P * r, -0.5_R8P * s, 0.5_R8P * t, 0.5_R8P * r, 0.5_R8P * s]
      jac = 0.0_R8P
      do k = 1_I4P, 6_I4P
         jac(:, 1) = jac(:, 1) + dr(k) * pts(:, k)
         jac(:, 2) = jac(:, 2) + ds(k) * pts(:, k)
         jac(:, 3) = jac(:, 3) + dz(k) * pts(:, k)
      enddo
      call solve3x3(jac, res, dxi, ok)
      if (.not. ok) return
      step = maxval(abs(dxi))
      if (step > 1.0_R8P) dxi = dxi / step
      r = r + dxi(1)
      s = s + dxi(2)
      z = z + dxi(3)
      if (abs(r) > 10.0_R8P .or. abs(s) > 10.0_R8P .or. abs(z) > 10.0_R8P) return
      if (step <= 1.0e-13_R8P) exit
   enddo
   t = 1.0_R8P - r - s
   n = [0.5_R8P * t * (1.0_R8P - z), 0.5_R8P * r * (1.0_R8P - z), 0.5_R8P * s * (1.0_R8P - z), &
        0.5_R8P * t * (1.0_R8P + z), 0.5_R8P * r * (1.0_R8P + z), 0.5_R8P * s * (1.0_R8P + z)]
   res = p
   do k = 1_I4P, 6_I4P
      res = res - n(k) * pts(:, k)
   enddo
   if (norm2(res) > 1.0e-8_R8P * diag) return
   margin = min(r, s, t, 1.0_R8P - abs(z))
   if (margin >= -TOL) then
      inside = .true.
      w = n
   endif
   endsubroutine locate_wedge_3d

   pure subroutine locate_hex_3d(p, pts, diag, inside, w, margin)
   !< Trilinear isoparametric Newton-Raphson point location on `[-1, 1]^3` for hexahedron `pts(3, 8)`.
   real(R8P), intent(in)  :: p(3), pts(3, 8), diag !< Query point, vertices, scale.
   logical,   intent(out) :: inside                !< Containment flag.
   real(R8P), intent(out) :: w(8)                  !< Trilinear shape weights.
   real(R8P), intent(out) :: margin                !< Margin inside `[-1, 1]^3`.
   real(R8P), parameter   :: SX(8) = [-1.0_R8P,  1.0_R8P,  1.0_R8P, -1.0_R8P, -1.0_R8P,  1.0_R8P,  1.0_R8P, -1.0_R8P]
   real(R8P), parameter   :: SY(8) = [-1.0_R8P, -1.0_R8P,  1.0_R8P,  1.0_R8P, -1.0_R8P, -1.0_R8P,  1.0_R8P,  1.0_R8P]
   real(R8P), parameter   :: SZ(8) = [-1.0_R8P, -1.0_R8P, -1.0_R8P, -1.0_R8P,  1.0_R8P,  1.0_R8P,  1.0_R8P,  1.0_R8P]
   real(R8P)              :: xi, eta, zet, fx, fy, fz, n(8), jac(3, 3), res(3), dxi(3), step !< Newton state.
   integer(I4P)           :: iter, k               !< Counters.
   logical                :: ok                    !< Linear solve flag.
   real(R8P), parameter   :: TOL = 1.0e-8_R8P      !< Reference-space tolerance.

   inside = .false.
   w = 0.0_R8P
   margin = -huge(1.0_R8P)
   xi = 0.0_R8P ; eta = 0.0_R8P ; zet = 0.0_R8P
   do iter = 1_I4P, 16_I4P
      res = p
      jac = 0.0_R8P
      do k = 1_I4P, 8_I4P
         fx = 1.0_R8P + SX(k) * xi
         fy = 1.0_R8P + SY(k) * eta
         fz = 1.0_R8P + SZ(k) * zet
         n(k) = 0.125_R8P * fx * fy * fz
         res = res - n(k) * pts(:, k)
         jac(:, 1) = jac(:, 1) + (0.125_R8P * SX(k) * fy * fz) * pts(:, k)
         jac(:, 2) = jac(:, 2) + (0.125_R8P * fx * SY(k) * fz) * pts(:, k)
         jac(:, 3) = jac(:, 3) + (0.125_R8P * fx * fy * SZ(k)) * pts(:, k)
      enddo
      if (norm2(res) <= 1.0e-13_R8P * diag) exit
      call solve3x3(jac, res, dxi, ok)
      if (.not. ok) return
      step = maxval(abs(dxi))
      if (step > 1.0_R8P) dxi = dxi / step
      xi  = xi  + dxi(1)
      eta = eta + dxi(2)
      zet = zet + dxi(3)
      if (max(abs(xi), abs(eta), abs(zet)) > 10.0_R8P) return
      if (step <= 1.0e-13_R8P) exit
   enddo
   res = p
   do k = 1_I4P, 8_I4P
      n(k) = 0.125_R8P * (1.0_R8P + SX(k) * xi) * (1.0_R8P + SY(k) * eta) * (1.0_R8P + SZ(k) * zet)
      res = res - n(k) * pts(:, k)
   enddo
   if (norm2(res) > 1.0e-8_R8P * diag) return
   margin = 1.0_R8P - max(abs(xi), abs(eta), abs(zet))
   if (margin >= -TOL) then
      inside = .true.
      w = n
   endif
   endsubroutine locate_hex_3d

   !--- Internal geometry & linear-algebra utilities --------------------------------------------------------------------

   pure subroutine emit_tet(xyz, v1, v2, v3, v4, txyz, tvid)
   !< Store a tetrahedron with positive signed volume (swapping slots 2 and 3 if inverted).
   real(R8P),    intent(in)  :: xyz(:,:)   !< Mesh coordinates.
   integer(I4P), intent(in)  :: v1, v2, v3, v4 !< Global vertex IDs.
   real(R8P),    intent(out) :: txyz(3, 4) !< Oriented tet coordinates.
   integer(I4P), intent(out) :: tvid(4)    !< Oriented global vertex IDs.

   if (tet_signed_volume(xyz(:, v1), xyz(:, v2), xyz(:, v3), xyz(:, v4)) >= 0.0_R8P) then
      tvid = [v1, v2, v3, v4]
   else
      tvid = [v1, v3, v2, v4]
   endif
   txyz(:, 1) = xyz(:, tvid(1))
   txyz(:, 2) = xyz(:, tvid(2))
   txyz(:, 3) = xyz(:, tvid(3))
   txyz(:, 4) = xyz(:, tvid(4))
   endsubroutine emit_tet

   pure subroutine emit_tet_center(xyz, v1, v2, v3, cent, txyz, tvid, tcen)
   !< Store a hex-subdivision tetrahedron `(v1, v2, v3, cent)` with positive signed volume.
   real(R8P),    intent(in)  :: xyz(:,:)   !< Mesh coordinates.
   integer(I4P), intent(in)  :: v1, v2, v3 !< Face triangle global vertex IDs.
   real(R8P),    intent(in)  :: cent(3)    !< Hex centroid coordinate.
   real(R8P),    intent(out) :: txyz(3, 4) !< Oriented tet coordinates.
   integer(I4P), intent(out) :: tvid(4)    !< Vertex IDs (slot 4 is 0).
   logical,      intent(out) :: tcen(4)    !< Centroid flag (slot 4 is `.true.`).

   tcen = [.false., .false., .false., .true.]
   if (tet_signed_volume(xyz(:, v1), xyz(:, v2), xyz(:, v3), cent) >= 0.0_R8P) then
      tvid = [v1, v2, v3, 0_I4P]
   else
      tvid = [v1, v3, v2, 0_I4P]
   endif
   txyz(:, 1) = xyz(:, tvid(1))
   txyz(:, 2) = xyz(:, tvid(2))
   txyz(:, 3) = xyz(:, tvid(3))
   txyz(:, 4) = cent
   endsubroutine emit_tet_center

   pure function tet_signed_volume(a, b, c, d) result(vol)
   !< Signed volume of tetrahedron `(a, b, c, d)`: `dot((b-a) x (c-a), d-a) / 6`.
   real(R8P), intent(in) :: a(3), b(3), c(3), d(3) !< Vertices.
   real(R8P)             :: vol                    !< Signed volume.

   vol = dot_product(cross3(b - a, c - a), d - a) / 6.0_R8P
   endfunction tet_signed_volume

   pure subroutine solve3x3(a, rhs, x, ok)
   !< Solve 3x3 linear system `a * x = rhs` via exact cofactors.
   real(R8P), intent(in)  :: a(3, 3), rhs(3) !< Matrix and right-hand side.
   real(R8P), intent(out) :: x(3)            !< Solution vector.
   logical,   intent(out) :: ok              !< True if nonsingular.
   real(R8P)              :: c1(3), c2(3), c3(3), det, invd !< Cofactors & determinant.

   c1 = cross3(a(:, 2), a(:, 3))
   det = dot_product(a(:, 1), c1)
   if (abs(det) <= 1.0e-30_R8P) then
      ok = .false.
      x  = 0.0_R8P
      return
   endif
   c2 = cross3(a(:, 3), a(:, 1))
   c3 = cross3(a(:, 1), a(:, 2))
   invd = 1.0_R8P / det
   x(1) = dot_product(rhs, c1) * invd
   x(2) = dot_product(rhs, c2) * invd
   x(3) = dot_product(rhs, c3) * invd
   ok = .true.
   endsubroutine solve3x3

   pure function point_in_aabb(p, lo, hi, pad, is_2d) result(yes)
   !< Return `.true.` if `p` lies inside `[lo - pad, hi + pad]` (ignoring z when `is_2d`).
   real(R8P), intent(in) :: p(3), lo(3), hi(3), pad !< Point, box, padding.
   logical,   intent(in) :: is_2d                   !< 2D mode flag.
   logical               :: yes                     !< Inside flag.

   if (is_2d) then
      yes = (p(1) >= lo(1) - pad .and. p(1) <= hi(1) + pad .and. &
             p(2) >= lo(2) - pad .and. p(2) <= hi(2) + pad)
   else
      yes = (p(1) >= lo(1) - pad .and. p(1) <= hi(1) + pad .and. &
             p(2) >= lo(2) - pad .and. p(2) <= hi(2) + pad .and. &
             p(3) >= lo(3) - pad .and. p(3) <= hi(3) + pad)
   endif
   endfunction point_in_aabb

   pure function aabb_overlap(alo, ahi, blo, bhi, is_2d) result(yes)
   !< Return `.true.` if boxes `[alo, ahi]` and `[blo, bhi]` overlap.
   real(R8P), intent(in) :: alo(3), ahi(3), blo(3), bhi(3) !< Two AABBs.
   logical,   intent(in) :: is_2d                          !< 2D mode flag.
   logical               :: yes                            !< Overlap flag.

   if (is_2d) then
      yes = (alo(1) <= bhi(1) .and. ahi(1) >= blo(1) .and. &
             alo(2) <= bhi(2) .and. ahi(2) >= blo(2))
   else
      yes = (alo(1) <= bhi(1) .and. ahi(1) >= blo(1) .and. &
             alo(2) <= bhi(2) .and. ahi(2) >= blo(2) .and. &
             alo(3) <= bhi(3) .and. ahi(3) >= blo(3))
   endif
   endfunction aabb_overlap

   pure function aabb_hits_plane(lo, hi, normal, origin, pad) result(yes)
   !< Return `.true.` if the AABB `[lo, hi]` straddles or touches the plane `dot(x - origin, normal) = 0`.
   real(R8P), intent(in) :: lo(3), hi(3), normal(3), origin(3), pad !< Box, plane, tolerance.
   logical               :: yes                                     !< Intersection flag.
   real(R8P)             :: c(3), e(3), d, r                        !< Center, half-extent, signed distance, radius.

   c = 0.5_R8P * (lo + hi)
   e = 0.5_R8P * (hi - lo)
   d = dot_product(c - origin, normal)
   r = dot_product(e, abs(normal))
   yes = abs(d) <= r + pad
   endfunction aabb_hits_plane

   pure function cross3(a, b) result(c)
   !< 3D cross product `a x b`.
   real(R8P), intent(in) :: a(3), b(3) !< Vectors.
   real(R8P)             :: c(3)       !< Cross product.

   c(1) = a(2) * b(3) - a(3) * b(2)
   c(2) = a(3) * b(1) - a(1) * b(3)
   c(3) = a(1) * b(2) - a(2) * b(1)
   endfunction cross3

   pure subroutine fail(message, iostat, iomsg)
   !< Set an error status and message.
   character(len=*),              intent(in)  :: message !< Error text.
   integer(I4P),                  intent(out) :: iostat  !< 1.
   character(len=:), allocatable, intent(out) :: iomsg   !< Error text.

   iostat = 1_I4P
   iomsg = message
   endsubroutine fail
endmodule foresight_unstructured
