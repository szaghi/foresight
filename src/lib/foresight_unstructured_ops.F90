!< foresight_unstructured_ops, slicing, oblique cuts, line probes, nodal gradients, and vortex criteria for unstructured meshes.
module foresight_unstructured_ops
!< foresight_unstructured_ops, slicing, oblique cuts, line probes, nodal gradients, and vortex criteria for unstructured meshes.
!<
!< Operates on `unstructured_mesh_object` (`foresight_unstructured`) and produces the exact same `mesh_plane`,
!< `mesh_oblique_plane`, and `mesh_line` types used by structured/AMR grids so every downstream rendering, optical,
!< streamline, and plate pipeline works unchanged:
!< - `cell_to_point`: volume/area-weighted cell-to-point averaging;
!< - `nodal_gradient`: $1/r^2$ weighted least-squares (WLS) nodal gradient (exact to machine precision for linear fields
!<   across arbitrary mixed tri/quad/tet/hex/wedge/pyramid cells, interior and boundary);
!< - `eval_unstructured_field`: full expression evaluator supporting point/cell fields, constants, macros, spatial
!<   coordinates, and all 17 differential & single-pass velocity-gradient operators (`ddx`, `ddy`, `ddz`, `grad`,
!<   `laplacian`, `div`, `div_axi`, `curl_x`, `curl_y`, `curl_z`, `vorticity`, `enstrophy`, `helicity`, `strain_rate`,
!<   `q_criterion`, `lambda2`, `omega_criterion`);
!< - `slice_unstructured`, `slice_oblique_unstructured`, `line_unstructured`: BVH-accelerated, OpenMP-parallel
!<   (`default(none)`, zero deferred-length strings) slices and line probes with 0-bit-diff determinism across threads.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_quiet_nan, ieee_value
use foresight_expression, only : expression_object, symbols_object
use foresight_format, only : int_str
use foresight_mesh, only : MESH_NAME_LEN
use foresight_mesh_slice, only : MAX_POINTS, mesh_line, mesh_oblique_plane, mesh_plane
use foresight_unstructured, only : unstructured_mesh_object
use penf, only : I4P, I8P, R8P

implicit none
private
public :: cell_to_point
public :: eval_unstructured_field
public :: line_unstructured
public :: nodal_gradient
public :: slice_oblique_unstructured
public :: slice_unstructured

integer(I4P), parameter :: OP_DDX         = 1_I4P  !< Partial derivative along x.
integer(I4P), parameter :: OP_DDY         = 2_I4P  !< Partial derivative along y.
integer(I4P), parameter :: OP_DDZ         = 3_I4P  !< Partial derivative along z.
integer(I4P), parameter :: OP_LAPLACIAN   = 4_I4P  !< Scalar Laplacian.
integer(I4P), parameter :: OP_GRAD        = 5_I4P  !< Gradient magnitude.
integer(I4P), parameter :: OP_DIV         = 6_I4P  !< Velocity divergence.
integer(I4P), parameter :: OP_DIV_AXI     = 7_I4P  !< Axisymmetric divergence.
integer(I4P), parameter :: OP_CURL_X      = 8_I4P  !< Vorticity x-component.
integer(I4P), parameter :: OP_CURL_Y      = 9_I4P  !< Vorticity y-component.
integer(I4P), parameter :: OP_CURL_Z      = 10_I4P !< Vorticity z-component.
integer(I4P), parameter :: OP_VORTICITY   = 11_I4P !< Vorticity magnitude.
integer(I4P), parameter :: OP_ENSTROPHY   = 12_I4P !< Enstrophy 0.5*|omega|^2.
integer(I4P), parameter :: OP_HELICITY    = 13_I4P !< Helicity u . omega.
integer(I4P), parameter :: OP_Q_CRITERION = 14_I4P !< Hunt-Wray-Moin Q-criterion.
integer(I4P), parameter :: OP_LAMBDA2     = 15_I4P !< Jeong-Hussain lambda2 criterion.
integer(I4P), parameter :: OP_OMEGA_CRIT  = 16_I4P !< Liu Omega criterion.
integer(I4P), parameter :: OP_STRAIN_RATE = 17_I4P !< Strain-rate magnitude.
real(R8P),    parameter :: OMEGA_EPS_DEF  = 1.0e-12_R8P !< Default floor for Liu Omega.
real(R8P),    parameter :: TWO_PI_3       = 2.09439510239319549_R8P !< 2*pi/3 for Cardano cubic.
character(len=16), parameter :: OPERATORS(17) = [character(len=16) :: &
   'ddx', 'ddy', 'ddz', 'laplacian', 'grad', &
   'div', 'div_axi', 'curl_x', 'curl_y', 'curl_z', &
   'vorticity', 'enstrophy', 'helicity', 'q_criterion', 'lambda2', 'omega_criterion', 'strain_rate']
character(len=*), parameter :: COMPUTED   = '_unst_op_'
character(len=*), parameter :: LETTERS    = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_'
character(len=*), parameter :: NAME_CHARS = LETTERS//'0123456789'

type :: unst_op_step
   !< One differential/vortex operator inside an unstructured field expression.
   integer(I4P)            :: op    = 0_I4P !< OP_DDX .. OP_STRAIN_RATE.
   integer(I4P)            :: nargs = 1_I4P !< Argument count (1..4).
   type(expression_object) :: args(4)       !< Compiled argument expressions.
endtype unst_op_step

contains
   !--- Cell-to-point averaging & weighted least-squares nodal gradient -------------------------------------------------

   subroutine cell_to_point(mesh, cell_vals, point_vals)
   !< Average cell-centered scalar `cell_vals(1:mesh%n_cells)` to vertices `point_vals(1:mesh%n_points)`
   !< weighted by each incident cell's positive area (2D) or volume (3D).
   type(unstructured_mesh_object), intent(in)  :: mesh          !< Unstructured mesh.
   real(R8P),                      intent(in)  :: cell_vals(:)  !< Cell scalar values.
   real(R8P), allocatable,         intent(out) :: point_vals(:) !< Output point values `(n_points)`.
   real(R8P), allocatable                      :: wsum(:)       !< Accumulated weights per vertex.
   integer(I4P)                                :: np, nc, c, s, e, k, vid !< Counters.
   real(R8P)                                   :: w             !< Cell measure weight.

   np = mesh%n_points
   nc = mesh%n_cells
   allocate(point_vals(np), wsum(np))
   point_vals = 0.0_R8P
   wsum       = 0.0_R8P
   do c = 1_I4P, nc
      w = max(mesh%cell_measure(c), 1.0e-30_R8P)
      s = mesh%cell_start(c)
      e = mesh%cell_start(c + 1_I4P) - 1_I4P
      do k = s, e
         vid = mesh%conn(k)
         point_vals(vid) = point_vals(vid) + w * cell_vals(c)
         wsum(vid)       = wsum(vid)       + w
      enddo
   enddo
   do vid = 1_I4P, np
      if (wsum(vid) > 0.0_R8P) point_vals(vid) = point_vals(vid) / wsum(vid)
   enddo
   endsubroutine cell_to_point

   subroutine nodal_gradient(mesh, point_vals, gx, gy, gz)
   !< Compute the weighted least-squares (WLS, normalized inverse-distance^4 weight) nodal gradient `(gx, gy, gz)` of
   !< `point_vals(:)` over deduplicated cell edges. Exact to machine precision for any linear function at all interior
   !< and boundary nodes, symmetric across mixed hex/wedge/pyramid/tet interfaces, and OpenMP-parallel (0 bit diffs).
   !< For 2D meshes (`mesh%is_2d`), solves the 2x2 normal system in `(x, y)` and sets `gz = 0`.
   type(unstructured_mesh_object), intent(in)  :: mesh          !< Unstructured mesh.
   real(R8P),                      intent(in)  :: point_vals(:) !< Point scalar field `(n_points)`.
   real(R8P), allocatable,         intent(out) :: gx(:), gy(:), gz(:) !< Nodal gradient components.
   integer(I4P), allocatable                   :: deg(:), head(:), cur(:), nbr(:) !< Bucketed adjacency.
   real(R8P),    allocatable                   :: g0x(:), g0y(:), g0z(:) !< First-pass WLS gradient for O(h^2) correction.
   integer(I4P)                                :: np, nc, c, s, ne, eidx, vi, vj, p, q, tot !< Counters.
   integer(I4P)                                :: edges(2, 12)  !< Per-cell local edge list.
   real(R8P)                                   :: amat(6), rhs(3), dx, dy, dz, r2, rmin2, w, df !< Local WLS normal eqs.
   real(R8P)                                   :: m(3, 3), sol(3), det !< Local linear solve.
   logical                                     :: ok, is2d, dup !< Flags.

   np   = mesh%n_points
   nc   = mesh%n_cells
   is2d = mesh%is_2d
   allocate(gx(np), gy(np), gz(np), g0x(np), g0y(np), g0z(np), deg(np))
   deg = 0_I4P

   ! Pass 1: count cell-edge incidences per vertex
   do c = 1_I4P, nc
      s = mesh%cell_start(c)
      call cell_edges(mesh%cell_types(c), mesh%conn, s, edges, ne)
      do eidx = 1_I4P, ne
         vi = edges(1, eidx) ; vj = edges(2, eidx)
         if (vi == vj .or. vi < 1_I4P .or. vi > np .or. vj < 1_I4P .or. vj > np) cycle
         deg(vi) = deg(vi) + 1_I4P
         deg(vj) = deg(vj) + 1_I4P
      enddo
   enddo

   allocate(head(np + 1_I4P), cur(np))
   head(1) = 1_I4P
   do vi = 1_I4P, np
      head(vi + 1_I4P) = head(vi) + deg(vi)
      cur(vi) = head(vi)
   enddo
   tot = head(np + 1_I4P) - 1_I4P
   allocate(nbr(max(tot, 1_I4P)))

   ! Pass 2: fill raw adjacency buckets
   do c = 1_I4P, nc
      s = mesh%cell_start(c)
      call cell_edges(mesh%cell_types(c), mesh%conn, s, edges, ne)
      do eidx = 1_I4P, ne
         vi = edges(1, eidx) ; vj = edges(2, eidx)
         if (vi == vj .or. vi < 1_I4P .or. vi > np .or. vj < 1_I4P .or. vj > np) cycle
         nbr(cur(vi)) = vj ; cur(vi) = cur(vi) + 1_I4P
         nbr(cur(vj)) = vi ; cur(vj) = cur(vj) + 1_I4P
      enddo
   enddo

   ! Pass 3: first-order deduplicated WLS gradient g0 (exact on linear fields)
   !$omp parallel do default(none) shared(np, is2d, head, nbr, mesh, point_vals, g0x, g0y, g0z) &
   !$omp private(vi, p, q, vj, dup, amat, rhs, dx, dy, dz, r2, rmin2, w, df, m, sol, det, ok) schedule(static)
   do vi = 1_I4P, np
      rmin2 = huge(1.0_R8P)
      do p = head(vi), head(vi + 1_I4P) - 1_I4P
         vj = nbr(p)
         dx = mesh%xyz(1, vj) - mesh%xyz(1, vi)
         dy = mesh%xyz(2, vj) - mesh%xyz(2, vi)
         dz = merge(0.0_R8P, mesh%xyz(3, vj) - mesh%xyz(3, vi), is2d)
         r2 = dx * dx + dy * dy + dz * dz
         if (r2 > 1.0e-30_R8P .and. r2 < rmin2) rmin2 = r2
      enddo
      if (rmin2 >= huge(1.0_R8P) * 0.5_R8P) then
         g0x(vi) = 0.0_R8P ; g0y(vi) = 0.0_R8P ; g0z(vi) = 0.0_R8P
         cycle
      endif
      amat = 0.0_R8P
      rhs  = 0.0_R8P
      do p = head(vi), head(vi + 1_I4P) - 1_I4P
         vj = nbr(p)
         dup = .false.
         do q = head(vi), p - 1_I4P
            if (nbr(q) == vj) then
               dup = .true.
               exit
            endif
         enddo
         if (dup) cycle
         dx = mesh%xyz(1, vj) - mesh%xyz(1, vi)
         dy = mesh%xyz(2, vj) - mesh%xyz(2, vi)
         dz = merge(0.0_R8P, mesh%xyz(3, vj) - mesh%xyz(3, vi), is2d)
         r2 = dx * dx + dy * dy + dz * dz
         if (r2 <= 1.0e-30_R8P) cycle
         w  = (rmin2 / r2)**2
         df = point_vals(vj) - point_vals(vi)
         amat(1) = amat(1) + w * dx * dx
         amat(2) = amat(2) + w * dx * dy
         amat(3) = amat(3) + w * dx * dz
         amat(4) = amat(4) + w * dy * dy
         amat(5) = amat(5) + w * dy * dz
         amat(6) = amat(6) + w * dz * dz
         rhs(1)  = rhs(1)  + w * dx * df
         rhs(2)  = rhs(2)  + w * dy * df
         rhs(3)  = rhs(3)  + w * dz * df
      enddo
      if (is2d) then
         det = amat(1) * amat(4) - amat(2) * amat(2)
         if (abs(det) > 1.0e-30_R8P) then
            g0x(vi) = ( amat(4) * rhs(1) - amat(2) * rhs(2)) / det
            g0y(vi) = (-amat(2) * rhs(1) + amat(1) * rhs(2)) / det
         else
            g0x(vi) = 0.0_R8P
            g0y(vi) = 0.0_R8P
         endif
         g0z(vi) = 0.0_R8P
      else
         m(1, 1) = amat(1) ; m(1, 2) = amat(2) ; m(1, 3) = amat(3)
         m(2, 1) = amat(2) ; m(2, 2) = amat(4) ; m(2, 3) = amat(5)
         m(3, 1) = amat(3) ; m(3, 2) = amat(5) ; m(3, 3) = amat(6)
         call solve_sym3x3(m, rhs, sol, ok)
         if (ok) then
            g0x(vi) = sol(1) ; g0y(vi) = sol(2) ; g0z(vi) = sol(3)
         else
            g0x(vi) = 0.0_R8P ; g0y(vi) = 0.0_R8P ; g0z(vi) = 0.0_R8P
         endif
      endif
   enddo
   !$omp end parallel do

   ! Pass 4: second-order Hessian defect-corrected WLS: df_corr = (f_j - f_i) - 0.5 * dx . (g0_j - g0_i)
   ! Cancels O(h) asymmetric-stencil truncation error across mixed-cell interfaces and boundaries while staying exact on linear.
   !$omp parallel do default(none) shared(np, is2d, head, nbr, mesh, point_vals, g0x, g0y, g0z, gx, gy, gz) &
   !$omp private(vi, p, q, vj, dup, amat, rhs, dx, dy, dz, r2, rmin2, w, df, m, sol, det, ok) schedule(static)
   do vi = 1_I4P, np
      rmin2 = huge(1.0_R8P)
      do p = head(vi), head(vi + 1_I4P) - 1_I4P
         vj = nbr(p)
         dx = mesh%xyz(1, vj) - mesh%xyz(1, vi)
         dy = mesh%xyz(2, vj) - mesh%xyz(2, vi)
         dz = merge(0.0_R8P, mesh%xyz(3, vj) - mesh%xyz(3, vi), is2d)
         r2 = dx * dx + dy * dy + dz * dz
         if (r2 > 1.0e-30_R8P .and. r2 < rmin2) rmin2 = r2
      enddo
      if (rmin2 >= huge(1.0_R8P) * 0.5_R8P) then
         gx(vi) = 0.0_R8P ; gy(vi) = 0.0_R8P ; gz(vi) = 0.0_R8P
         cycle
      endif
      amat = 0.0_R8P
      rhs  = 0.0_R8P
      do p = head(vi), head(vi + 1_I4P) - 1_I4P
         vj = nbr(p)
         dup = .false.
         do q = head(vi), p - 1_I4P
            if (nbr(q) == vj) then
               dup = .true.
               exit
            endif
         enddo
         if (dup) cycle
         dx = mesh%xyz(1, vj) - mesh%xyz(1, vi)
         dy = mesh%xyz(2, vj) - mesh%xyz(2, vi)
         dz = merge(0.0_R8P, mesh%xyz(3, vj) - mesh%xyz(3, vi), is2d)
         r2 = dx * dx + dy * dy + dz * dz
         if (r2 <= 1.0e-30_R8P) cycle
         w  = (rmin2 / r2)**2
         df = (point_vals(vj) - point_vals(vi)) - 0.5_R8P * (dx * (g0x(vj) - g0x(vi)) + &
                                                             dy * (g0y(vj) - g0y(vi)) + &
                                                             dz * (g0z(vj) - g0z(vi)))
         amat(1) = amat(1) + w * dx * dx
         amat(2) = amat(2) + w * dx * dy
         amat(3) = amat(3) + w * dx * dz
         amat(4) = amat(4) + w * dy * dy
         amat(5) = amat(5) + w * dy * dz
         amat(6) = amat(6) + w * dz * dz
         rhs(1)  = rhs(1)  + w * dx * df
         rhs(2)  = rhs(2)  + w * dy * df
         rhs(3)  = rhs(3)  + w * dz * df
      enddo
      if (is2d) then
         det = amat(1) * amat(4) - amat(2) * amat(2)
         if (abs(det) > 1.0e-30_R8P) then
            gx(vi) = ( amat(4) * rhs(1) - amat(2) * rhs(2)) / det
            gy(vi) = (-amat(2) * rhs(1) + amat(1) * rhs(2)) / det
         else
            gx(vi) = 0.0_R8P
            gy(vi) = 0.0_R8P
         endif
         gz(vi) = 0.0_R8P
      else
         m(1, 1) = amat(1) ; m(1, 2) = amat(2) ; m(1, 3) = amat(3)
         m(2, 1) = amat(2) ; m(2, 2) = amat(4) ; m(2, 3) = amat(5)
         m(3, 1) = amat(3) ; m(3, 2) = amat(5) ; m(3, 3) = amat(6)
         call solve_sym3x3(m, rhs, sol, ok)
         if (ok) then
            gx(vi) = sol(1) ; gy(vi) = sol(2) ; gz(vi) = sol(3)
         else
            gx(vi) = 0.0_R8P ; gy(vi) = 0.0_R8P ; gz(vi) = 0.0_R8P
         endif
      endif
   enddo
   !$omp end parallel do
   endsubroutine nodal_gradient

   pure subroutine cell_edges(ctype, conn, s, edges, ne)
   !< Return the canonical topological edges `edges(2, 1:ne)` of any supported VTK cell type starting at `conn(s)`.
   !< Uses static local-endpoint tables (avoids nvfortran 26.9 -O2 array-constructor miscompilation into 2D slices).
   use foresight_unstructured, only : VTK_HEXAHEDRON, VTK_PYRAMID, VTK_QUAD, VTK_TETRA, VTK_TRIANGLE, VTK_WEDGE
   integer(I4P), intent(in)  :: ctype       !< VTK cell type.
   integer(I4P), intent(in)  :: conn(:)     !< Flat 1-based mesh connectivity array.
   integer(I4P), intent(in)  :: s           !< First index of cell in `conn`.
   integer(I4P), intent(out) :: edges(2,12) !< Edge vertex pairs.
   integer(I4P), intent(out) :: ne          !< Number of edges.
   integer(I4P)              :: k           !< Edge counter.
   integer(I4P), parameter   :: E_TRI(2,  3) = reshape([1,2, 2,3, 3,1], [2, 3])
   integer(I4P), parameter   :: E_QUD(2,  4) = reshape([1,2, 2,3, 3,4, 4,1], [2, 4])
   integer(I4P), parameter   :: E_TET(2,  6) = reshape([1,2, 2,3, 3,1, 1,4, 2,4, 3,4], [2, 6])
   integer(I4P), parameter   :: E_PYR(2,  8) = reshape([1,2, 2,3, 3,4, 4,1, 1,5, 2,5, 3,5, 4,5], [2, 8])
   integer(I4P), parameter   :: E_WDG(2,  9) = reshape([1,2, 2,3, 3,1, 4,5, 5,6, 6,4, 1,4, 2,5, 3,6], [2, 9])
   integer(I4P), parameter   :: E_HEX(2, 12) = reshape([1,2, 2,3, 3,4, 4,1, 5,6, 6,7, 7,8, 8,5, 1,5, 2,6, 3,7, 4,8], [2, 12])

   edges = 0_I4P
   select case (ctype)
   case (VTK_TRIANGLE)
      ne = 3_I4P
      do k = 1_I4P, ne
         edges(1, k) = conn(s + E_TRI(1, k) - 1_I4P)
         edges(2, k) = conn(s + E_TRI(2, k) - 1_I4P)
      enddo
   case (VTK_QUAD)
      ne = 4_I4P
      do k = 1_I4P, ne
         edges(1, k) = conn(s + E_QUD(1, k) - 1_I4P)
         edges(2, k) = conn(s + E_QUD(2, k) - 1_I4P)
      enddo
   case (VTK_TETRA)
      ne = 6_I4P
      do k = 1_I4P, ne
         edges(1, k) = conn(s + E_TET(1, k) - 1_I4P)
         edges(2, k) = conn(s + E_TET(2, k) - 1_I4P)
      enddo
   case (VTK_PYRAMID)
      ne = 8_I4P
      do k = 1_I4P, ne
         edges(1, k) = conn(s + E_PYR(1, k) - 1_I4P)
         edges(2, k) = conn(s + E_PYR(2, k) - 1_I4P)
      enddo
   case (VTK_WEDGE)
      ne = 9_I4P
      do k = 1_I4P, ne
         edges(1, k) = conn(s + E_WDG(1, k) - 1_I4P)
         edges(2, k) = conn(s + E_WDG(2, k) - 1_I4P)
      enddo
   case (VTK_HEXAHEDRON)
      ne = 12_I4P
      do k = 1_I4P, ne
         edges(1, k) = conn(s + E_HEX(1, k) - 1_I4P)
         edges(2, k) = conn(s + E_HEX(2, k) - 1_I4P)
      enddo
   case default
      ne = 0_I4P
   endselect
   endsubroutine cell_edges

   !--- Derived expression & single-pass velocity-gradient evaluator ----------------------------------------------------

   subroutine eval_unstructured_field(mesh, text, point_vals, iostat, iomsg, symbols, degrees)
   !< Evaluate a field name or derived expression (with any of the 17 differential/vortex operators)
   !< onto nodal array `point_vals(1:mesh%n_points)`.
   type(unstructured_mesh_object), intent(in)           :: mesh          !< Unstructured mesh.
   character(len=*),               intent(in)           :: text          !< Field name or expression.
   real(R8P), allocatable,         intent(out)          :: point_vals(:) !< Nodal field values `(n_points)`.
   integer(I4P),                   intent(out)          :: iostat        !< 0 on success.
   character(len=:), allocatable,  intent(out)          :: iomsg         !< Error message.
   type(symbols_object),           intent(in), optional :: symbols       !< Optional user variables/functions.
   logical,                        intent(in), optional :: degrees       !< Angles in degrees.
   type(symbols_object)                                 :: known         !< Symbols + mesh constants.
   character(len=:), allocatable                        :: expanded, names, rest, fname !< Strings.
   character(len=7), parameter :: COORD_EXPLICIT(4) = ['coord_x', 'coord_y', 'coord_z', 'coord_r']
   character(len=1), parameter :: COORD_SHORT(4)    = ['x', 'y', 'z', 'r']
   integer(I4P)                                         :: np, npf, ncf, nfields, ncoords, nops, total_cols
   integer(I4P)                                         :: idx, k, m, op, first, openp, closep, nargs
   integer(I4P)                                         :: arg_lo(4), arg_hi(4), coord_kind(8)
   integer(I4P),     allocatable                        :: fsrc(:), fidx(:) !< Field source (1=point, 2=cell).
   type(unst_op_step), allocatable                      :: ops(:)        !< Compiled operator steps.
   type(expression_object)                              :: top_expr      !< Top-level expression.
   real(R8P),        allocatable                        :: cols(:,:)     !< Column table `(total_cols, np)`.
   real(R8P),        allocatable                        :: tmp(:), arg_v(:,:) !< Scratch arrays.
   real(R8P),        allocatable                        :: gx(:), gy(:), gz(:), lxx(:), lyy(:), lzz(:), dummy(:)
   real(R8P),        allocatable                        :: ux(:), uy(:), uz(:), vx(:), vy(:), vz(:), wx(:), wy(:), wz(:)
   real(R8P)                                            :: eps_val, r_cyl, v_val
   integer(I4P)                                         :: i             !< Node counter.

   iostat = 0_I4P
   iomsg = ''
   np = mesh%n_points
   if (np < 1_I4P) then
      call fail('unstructured mesh is empty', iostat, iomsg)
      allocate(point_vals(0))
      return
   endif

   ! Fast path: plain point field or plain cell field
   idx = mesh%point_field_index(text)
   if (idx > 0_I4P) then
      allocate(point_vals(np))
      point_vals = mesh%point_fields(idx)%v
      return
   endif
   idx = mesh%cell_field_index(text)
   if (idx > 0_I4P) then
      call cell_to_point(mesh, mesh%cell_fields(idx)%v, point_vals)
      return
   endif
   if (len_trim(text) == 0) then
      call fail('no field asked for: '//mesh%field_names_list(), iostat, iomsg)
      allocate(point_vals(0))
      return
   endif

   if (present(symbols)) known = symbols
   if (allocated(mesh%constant_names)) then
      do k = 1_I4P, size(mesh%constant_names, kind=I4P)
         call known%set_value(trim(mesh%constant_names(k)), mesh%constant_values(k), .false.)
      enddo
   endif
   call expand_macros(text, mesh, known, present(symbols), expanded, iostat, iomsg)
   if (iostat /= 0_I4P) then
      allocate(point_vals(0))
      return
   endif

   ! Re-check plain field after macro expansion
   idx = mesh%point_field_index(expanded)
   if (idx > 0_I4P) then
      allocate(point_vals(np))
      point_vals = mesh%point_fields(idx)%v
      return
   endif
   idx = mesh%cell_field_index(expanded)
   if (idx > 0_I4P) then
      call cell_to_point(mesh, mesh%cell_fields(idx)%v, point_vals)
      return
   endif

   ! Build list of available fields (point fields + non-shadowed cell fields)
   npf = merge(size(mesh%point_field_names, kind=I4P), 0_I4P, allocated(mesh%point_field_names))
   ncf = merge(size(mesh%cell_field_names, kind=I4P),  0_I4P, allocated(mesh%cell_field_names))
   allocate(fsrc(npf + ncf), fidx(npf + ncf))
   nfields = 0_I4P
   names = ''
   do k = 1_I4P, npf
      nfields = nfields + 1_I4P
      fsrc(nfields) = 1_I4P
      fidx(nfields) = k
      fname = trim(mesh%point_field_names(k))
      if (.not. is_name(fname)) fname = 'unst_field_'//int_str(int(nfields, I8P))
      names = names//fname//' '
   enddo
   do k = 1_I4P, ncf
      if (mesh%point_field_index(mesh%cell_field_names(k)) > 0_I4P) cycle
      nfields = nfields + 1_I4P
      fsrc(nfields) = 2_I4P
      fidx(nfields) = k
      fname = trim(mesh%cell_field_names(k))
      if (.not. is_name(fname)) fname = 'unst_field_'//int_str(int(nfields, I8P))
      names = names//fname//' '
   enddo

   ! Register coordinate columns
   ncoords = 0_I4P
   coord_kind = 0_I4P
   do k = 1_I4P, 4_I4P
      if (.not. mesh%has_field(COORD_EXPLICIT(k))) then
         ncoords = ncoords + 1_I4P
         coord_kind(ncoords) = k
         names = names//COORD_EXPLICIT(k)//' '
      endif
   enddo
   do k = 1_I4P, 4_I4P
      if (.not. mesh%has_field(COORD_SHORT(k)) .and. .not. known%defined(COORD_SHORT(k))) then
         ncoords = ncoords + 1_I4P
         coord_kind(ncoords) = k
         names = names//COORD_SHORT(k)//' '
      endif
   enddo

   ! Peel operators innermost-first
   rest = expanded
   nops = 0_I4P
   do
      call last_operator(rest, op, first, openp, closep)
      if (op == 0_I4P) exit
      if (closep == 0_I4P) then
         call fail('unbalanced parentheses in '//trim(text), iostat, iomsg)
         allocate(point_vals(0))
         return
      endif
      nops = nops + 1_I4P
      rest = rest(1:first - 1)//COMPUTED//int_str(int(nops, I8P))//rest(closep + 1:)
   enddo
   allocate(ops(nops))
   rest = expanded
   do k = 1_I4P, nops
      call last_operator(rest, op, first, openp, closep)
      ops(k)%op = op
      call split_args(rest(openp + 1:closep - 1), nargs, arg_lo, arg_hi, iostat, iomsg)
      if (iostat /= 0_I4P) then
         iomsg = trim(OPERATORS(op))//': '//iomsg
         allocate(point_vals(0))
         return
      endif
      call check_arity(op, nargs, iostat, iomsg)
      if (iostat /= 0_I4P) then
         allocate(point_vals(0))
         return
      endif
      ops(k)%nargs = nargs
      do m = 1_I4P, nargs
         call ops(k)%args(m)%compile(rest(openp + arg_lo(m):openp + arg_hi(m)), iostat, iomsg, &
                                     symbols=known, sampled=trim(names), degrees=degrees)
         if (iostat /= 0_I4P) then
            iomsg = iomsg//' ('//mesh%field_names_list()//')'
            allocate(point_vals(0))
            return
         endif
      enddo
      names = names//COMPUTED//int_str(int(k, I8P))//' '
      rest = rest(1:first - 1)//COMPUTED//int_str(int(k, I8P))//rest(closep + 1:)
   enddo
   call top_expr%compile(rest, iostat, iomsg, symbols=known, sampled=trim(names), degrees=degrees)
   if (iostat /= 0_I4P) then
      iomsg = iomsg//' ('//mesh%field_names_list()//')'
      allocate(point_vals(0))
      return
   endif

   ! Populate column matrix `(total_cols, np)`
   total_cols = nfields + ncoords + nops
   allocate(cols(max(total_cols, 1_I4P), np))
   cols = 0.0_R8P
   do k = 1_I4P, nfields
      if (fsrc(k) == 1_I4P) then
         cols(k, :) = mesh%point_fields(fidx(k))%v
      else
         call cell_to_point(mesh, mesh%cell_fields(fidx(k))%v, tmp)
         cols(k, :) = tmp
      endif
   enddo
   do k = 1_I4P, ncoords
      select case (coord_kind(k))
      case (1_I4P)
         cols(nfields + k, :) = mesh%xyz(1, :)
      case (2_I4P)
         cols(nfields + k, :) = mesh%xyz(2, :)
      case (3_I4P)
         cols(nfields + k, :) = mesh%xyz(3, :)
      case (4_I4P)
         if (mesh%is_2d) then
            cols(nfields + k, :) = abs(mesh%xyz(2, :))
         else
            cols(nfields + k, :) = sqrt(mesh%xyz(2, :)**2 + mesh%xyz(3, :)**2)
         endif
      endselect
   enddo

   ! Evaluate each operator step in order
   allocate(arg_v(np, 4))
   do k = 1_I4P, nops
      op = ops(k)%op
      do m = 1_I4P, ops(k)%nargs
         call eval_expr_on_nodes(ops(k)%args(m), cols, np, arg_v(:, m))
      enddo
      idx = nfields + ncoords + k
      select case (op)
      case (OP_DDX, OP_DDY, OP_DDZ, OP_GRAD, OP_LAPLACIAN)
         call nodal_gradient(mesh, arg_v(:, 1), gx, gy, gz)
         select case (op)
         case (OP_DDX)
            cols(idx, :) = gx
         case (OP_DDY)
            cols(idx, :) = gy
         case (OP_DDZ)
            cols(idx, :) = gz
         case (OP_GRAD)
            cols(idx, :) = sqrt(gx * gx + gy * gy + gz * gz)
         case (OP_LAPLACIAN)
            call nodal_gradient(mesh, gx, lxx, dummy, dummy)
            call nodal_gradient(mesh, gy, dummy, lyy, dummy)
            if (mesh%is_2d) then
               cols(idx, :) = lxx + lyy
            else
               call nodal_gradient(mesh, gz, dummy, dummy, lzz)
               cols(idx, :) = lxx + lyy + lzz
            endif
         endselect
      case default
         ! Single-pass velocity-gradient tensor operators
         call nodal_gradient(mesh, arg_v(:, 1), ux, uy, uz)
         call nodal_gradient(mesh, arg_v(:, 2), vx, vy, vz)
         if (ops(k)%nargs >= 3_I4P .and. op /= OP_DIV_AXI) then
            call nodal_gradient(mesh, arg_v(:, 3), wx, wy, wz)
         else
            if (allocated(wx)) deallocate(wx, wy, wz)
            allocate(wx(np), wy(np), wz(np))
            wx = 0.0_R8P ; wy = 0.0_R8P ; wz = 0.0_R8P
            arg_v(:, 3) = 0.0_R8P
         endif
         eps_val = OMEGA_EPS_DEF
         if (op == OP_OMEGA_CRIT .and. ops(k)%nargs == 4_I4P) eps_val = arg_v(1, 4)

         !$omp parallel do default(none) shared(np, op, idx, eps_val, mesh, arg_v, ux, uy, uz, vx, vy, vz, wx, wy, wz, cols) &
         !$omp private(i, r_cyl, v_val) schedule(static)
         do i = 1_I4P, np
            if (mesh%is_2d) then
               r_cyl = abs(mesh%xyz(2, i))
            else
               r_cyl = sqrt(mesh%xyz(2, i)**2 + mesh%xyz(3, i)**2)
            endif
            v_val = eval_vortex_op(op, ux(i), uy(i), uz(i), vx(i), vy(i), vz(i), wx(i), wy(i), wz(i), &
                                   arg_v(i, 1), arg_v(i, 2), arg_v(i, 3), r_cyl, eps_val)
            cols(idx, i) = v_val
         enddo
         !$omp end parallel do
      endselect
   enddo

   allocate(point_vals(np))
   call eval_expr_on_nodes(top_expr, cols, np, point_vals)
   endsubroutine eval_unstructured_field

   !--- Axis-aligned slice, oblique slice, and line probe ---------------------------------------------------------------

   subroutine slice_unstructured(mesh, field, plane, normal, position, points, iostat, iomsg, symbols, degrees)
   !< Extract an axis-aligned 2D slice (or full 2D plane for 2D meshes) of `field` from `mesh` into `plane`.
   !< Uses BVH plane culling and OpenMP-parallel pixel evaluation (`0` bit diffs across thread counts).
   type(unstructured_mesh_object), intent(in)           :: mesh     !< Unstructured mesh.
   character(len=*),               intent(in)           :: field    !< Field name or expression.
   type(mesh_plane),               intent(inout)        :: plane    !< Output 2D plane (same type as structured).
   integer(I4P),                   intent(in), optional :: normal   !< Normal axis (1..3; default 3 for 2D).
   real(R8P),                      intent(in), optional :: position !< Coordinate along normal (ignored for 2D).
   integer(I4P),                   intent(in), optional :: points   !< Max resolution along longer axis (default 256).
   integer(I4P),                   intent(out)          :: iostat   !< 0 on success.
   character(len=:), allocatable,  intent(out)          :: iomsg    !< Error message.
   type(symbols_object),           intent(in), optional :: symbols  !< Optional user symbols.
   logical,                        intent(in), optional :: degrees  !< Angles in degrees.
   integer(I4P)                                         :: nrm, axes(2), a, k, res, n_cut, i, j, cell_idx
   integer(I4P), allocatable                            :: cut_cells(:) !< Cells intersected by slice.
   real(R8P)                                            :: pos, pnrm(3), porig(3), slo(2), shi(2), ext(2), h, nan_v
   real(R8P)                                            :: p(3), val
   real(R8P), allocatable                               :: pvals(:), cvals(:) !< Nodal or cell values.
   logical                                              :: is_plain_cell, found

   iostat = 0_I4P
   iomsg = ''
   if (mesh%n_cells < 1_I4P) then
      call fail('slice_unstructured: mesh is empty', iostat, iomsg)
      return
   endif

   if (mesh%is_2d) then
      nrm = 3_I4P
      pos = 0.5_R8P * (mesh%lo(3) + mesh%hi(3))
      plane%flat = .true.
   else
      if (.not. present(normal) .or. .not. present(position)) then
         call fail('slice_unstructured: 3D unstructured mesh requires normal (1..3) and position', iostat, iomsg)
         return
      endif
      nrm = normal
      pos = position
      plane%flat = .false.
   endif
   if (nrm < 1_I4P .or. nrm > 3_I4P) then
      call fail('slice_unstructured: normal must be 1, 2, or 3', iostat, iomsg)
      return
   endif
   if (.not. ieee_is_finite(pos)) then
      call fail('slice_unstructured: slice position is not finite', iostat, iomsg)
      return
   endif

   k = 0_I4P
   do a = 1_I4P, 3_I4P
      if (a == nrm) cycle
      k = k + 1_I4P
      axes(k) = a
   enddo

   if (mesh%is_2d) then
      slo = [mesh%lo(axes(1)), mesh%lo(axes(2))]
      shi = [mesh%hi(axes(1)), mesh%hi(axes(2))]
   else
      pnrm = 0.0_R8P ; pnrm(nrm) = 1.0_R8P
      porig = 0.5_R8P * (mesh%lo + mesh%hi) ; porig(nrm) = pos
      call mesh%query_plane_cells(pnrm, porig, cut_cells, n_cut)
      if (n_cut < 1_I4P) then
         call fail('slice_unstructured: slice plane does not intersect the mesh', iostat, iomsg)
         return
      endif
      slo = huge(1.0_R8P)
      shi = -huge(1.0_R8P)
      do k = 1_I4P, n_cut
         slo(1) = min(slo(1), mesh%cell_lo(axes(1), cut_cells(k)))
         slo(2) = min(slo(2), mesh%cell_lo(axes(2), cut_cells(k)))
         shi(1) = max(shi(1), mesh%cell_hi(axes(1), cut_cells(k)))
         shi(2) = max(shi(2), mesh%cell_hi(axes(2), cut_cells(k)))
      enddo
   endif

   ext = max(shi - slo, 1.0e-12_R8P)
   res = 256_I4P
   if (present(points)) res = max(2_I4P, min(points, MAX_POINTS))
   h = max(ext(1), ext(2)) / real(res, R8P)

   plane%normal   = nrm
   plane%axes     = axes
   plane%position = pos
   plane%lo       = slo
   plane%n(1)     = max(2_I4P, min(res, nint(ext(1) / h, I4P)))
   plane%n(2)     = max(2_I4P, min(res, nint(ext(2) / h, I4P)))
   plane%spacing  = ext / real(plane%n, R8P)
   if (allocated(plane%cut))    deallocate(plane%cut)
   if (allocated(plane%below))  deallocate(plane%below)
   if (allocated(plane%values)) deallocate(plane%values)
   allocate(plane%cut(0), plane%below(0), plane%values(plane%n(1), plane%n(2)))

   ! Check whether plain cell field (exact cell sampling) or point/derived field (linear interpolation)
   cell_idx = mesh%cell_field_index(field)
   is_plain_cell = (cell_idx > 0_I4P .and. mesh%point_field_index(field) == 0_I4P)
   if (is_plain_cell) then
      allocate(cvals(mesh%n_cells))
      cvals = mesh%cell_fields(cell_idx)%v
      allocate(pvals(0))
   else
      call eval_unstructured_field(mesh, field, pvals, iostat, iomsg, symbols=symbols, degrees=degrees)
      if (iostat /= 0_I4P) return
      allocate(cvals(0))
   endif

   nan_v = ieee_value(1.0_R8P, ieee_quiet_nan)
   !$omp parallel do default(none) shared(mesh, plane, pvals, cvals, is_plain_cell, nrm, pos, axes, nan_v) &
   !$omp private(i, j, p, val, found) schedule(static) collapse(2)
   do j = 1_I4P, plane%n(2)
      do i = 1_I4P, plane%n(1)
         p(nrm)     = pos
         p(axes(1)) = plane%lo(1) + (real(i, R8P) - 0.5_R8P) * plane%spacing(1)
         p(axes(2)) = plane%lo(2) + (real(j, R8P) - 0.5_R8P) * plane%spacing(2)
         if (is_plain_cell) then
            call mesh%eval_cell_field(p, cvals, val, found)
         else
            call mesh%eval_point_field(p, pvals, val, found)
         endif
         plane%values(i, j) = merge(val, nan_v, found)
      enddo
   enddo
   !$omp end parallel do
   endsubroutine slice_unstructured

   subroutine slice_oblique_unstructured(mesh, field, plane, origin, normal, u_hint, points, iostat, iomsg, symbols, degrees)
   !< Extract an arbitrary oblique 3D plane slice of `field` from `mesh` into `mesh_oblique_plane`.
   type(unstructured_mesh_object), intent(in)           :: mesh      !< Unstructured mesh.
   character(len=*),               intent(in)           :: field     !< Field name or expression.
   type(mesh_oblique_plane),       intent(inout)        :: plane     !< Output oblique plane.
   real(R8P),                      intent(in)           :: origin(3) !< Plane origin.
   real(R8P),                      intent(in)           :: normal(3) !< Plane normal (non-zero).
   real(R8P),                      intent(in), optional :: u_hint(3) !< Optional in-plane u-axis hint.
   integer(I4P),                   intent(in), optional :: points    !< Max resolution (default 256).
   integer(I4P),                   intent(out)          :: iostat    !< 0 on success.
   character(len=:), allocatable,  intent(out)          :: iomsg     !< Error message.
   type(symbols_object),           intent(in), optional :: symbols   !< Optional user symbols.
   logical,                        intent(in), optional :: degrees   !< Angles in degrees.
   real(R8P)                                            :: nlen, ulen, nrm(3), uax(3), vax(3), hvec(3) !< Basis.
   real(R8P)                                            :: umin, umax, vmin, vmax, ext(2), h, uc, vc, nan_v !< Bounds.
   real(R8P)                                            :: p(3), d(3), val, corner(3) !< Sampling.
   integer(I4P), allocatable                            :: cut_cells(:) !< Intersected cells.
   real(R8P), allocatable                               :: pvals(:), cvals(:) !< Field buffers.
   integer(I4P)                                         :: n_cut, k, ix, iy, iz, res, i, j, cell_idx !< Counters.
   logical                                              :: is_plain_cell, found !< Flags.

   iostat = 0_I4P
   iomsg = ''
   if (mesh%n_cells < 1_I4P) then
      call fail('slice_oblique_unstructured: mesh is empty', iostat, iomsg)
      return
   endif
   nlen = norm2(normal)
   if (nlen <= 1.0e-30_R8P .or. .not. all(ieee_is_finite(origin)) .or. .not. all(ieee_is_finite(normal))) then
      call fail('slice_oblique_unstructured: invalid origin or zero normal', iostat, iomsg)
      return
   endif
   nrm = normal / nlen
   if (present(u_hint)) then
      hvec = u_hint - dot_product(u_hint, nrm) * nrm
      ulen = norm2(hvec)
   else
      ulen = 0.0_R8P
   endif
   if (ulen <= 1.0e-12_R8P) then
      if (abs(nrm(3)) < 0.9_R8P) then
         hvec = cross3([0.0_R8P, 0.0_R8P, 1.0_R8P], nrm)
      else
         hvec = cross3([1.0_R8P, 0.0_R8P, 0.0_R8P], nrm)
      endif
      ulen = norm2(hvec)
   endif
   uax = hvec / ulen
   vax = cross3(nrm, uax)

   call mesh%query_plane_cells(nrm, origin, cut_cells, n_cut)
   if (n_cut < 1_I4P) then
      call fail('slice_oblique_unstructured: oblique plane does not intersect the mesh', iostat, iomsg)
      return
   endif

   umin = huge(1.0_R8P) ; umax = -huge(1.0_R8P)
   vmin = huge(1.0_R8P) ; vmax = -huge(1.0_R8P)
   do k = 1_I4P, n_cut
      do iz = 0_I4P, 1_I4P
         do iy = 0_I4P, 1_I4P
            do ix = 0_I4P, 1_I4P
               corner(1) = merge(mesh%cell_hi(1, cut_cells(k)), mesh%cell_lo(1, cut_cells(k)), ix == 1_I4P)
               corner(2) = merge(mesh%cell_hi(2, cut_cells(k)), mesh%cell_lo(2, cut_cells(k)), iy == 1_I4P)
               corner(3) = merge(mesh%cell_hi(3, cut_cells(k)), mesh%cell_lo(3, cut_cells(k)), iz == 1_I4P)
               d = corner - origin
               uc = dot_product(d, uax)
               vc = dot_product(d, vax)
               umin = min(umin, uc) ; umax = max(umax, uc)
               vmin = min(vmin, vc) ; vmax = max(vmax, vc)
            enddo
         enddo
      enddo
   enddo

   ext = max([umax - umin, vmax - vmin], 1.0e-12_R8P)
   res = 256_I4P
   if (present(points)) res = max(2_I4P, min(points, MAX_POINTS))
   h = max(ext(1), ext(2)) / real(res, R8P)

   plane%origin  = origin
   plane%normal  = nrm
   plane%u_axis  = uax
   plane%v_axis  = vax
   plane%lo      = [umin, vmin]
   plane%n(1)    = max(2_I4P, min(res, nint(ext(1) / h, I4P)))
   plane%n(2)    = max(2_I4P, min(res, nint(ext(2) / h, I4P)))
   plane%spacing = ext / real(plane%n, R8P)
   if (allocated(plane%cut))    deallocate(plane%cut)
   if (allocated(plane%values)) deallocate(plane%values)
   allocate(plane%cut(0), plane%values(plane%n(1), plane%n(2)))

   cell_idx = mesh%cell_field_index(field)
   is_plain_cell = (cell_idx > 0_I4P .and. mesh%point_field_index(field) == 0_I4P)
   if (is_plain_cell) then
      allocate(cvals(mesh%n_cells))
      cvals = mesh%cell_fields(cell_idx)%v
      allocate(pvals(0))
   else
      call eval_unstructured_field(mesh, field, pvals, iostat, iomsg, symbols=symbols, degrees=degrees)
      if (iostat /= 0_I4P) return
      allocate(cvals(0))
   endif

   nan_v = ieee_value(1.0_R8P, ieee_quiet_nan)
   !$omp parallel do default(none) shared(mesh, plane, pvals, cvals, is_plain_cell, nan_v) &
   !$omp private(i, j, uc, vc, p, val, found) schedule(static) collapse(2)
   do j = 1_I4P, plane%n(2)
      do i = 1_I4P, plane%n(1)
         uc = plane%lo(1) + (real(i, R8P) - 0.5_R8P) * plane%spacing(1)
         vc = plane%lo(2) + (real(j, R8P) - 0.5_R8P) * plane%spacing(2)
         p  = plane%origin + uc * plane%u_axis + vc * plane%v_axis
         if (is_plain_cell) then
            call mesh%eval_cell_field(p, cvals, val, found)
         else
            call mesh%eval_point_field(p, pvals, val, found)
         endif
         plane%values(i, j) = merge(val, nan_v, found)
      enddo
   enddo
   !$omp end parallel do
   endsubroutine slice_oblique_unstructured

   subroutine line_unstructured(mesh, field, line, p0, p1, points, iostat, iomsg, symbols, degrees)
   !< Sample `field` along the segment `[p0, p1]` in `mesh` and populate `mesh_line`.
   type(unstructured_mesh_object), intent(in)           :: mesh    !< Unstructured mesh.
   character(len=*),               intent(in)           :: field   !< Field name or expression.
   type(mesh_line),                intent(inout)        :: line    !< Output 1D line probe.
   real(R8P),                      intent(in)           :: p0(3)   !< Start point.
   real(R8P),                      intent(in)           :: p1(3)   !< End point.
   integer(I4P),                   intent(in), optional :: points  !< Sample count (default 256).
   integer(I4P),                   intent(out)          :: iostat  !< 0 on success.
   character(len=:), allocatable,  intent(out)          :: iomsg   !< Error message.
   type(symbols_object),           intent(in), optional :: symbols !< Optional user symbols.
   logical,                        intent(in), optional :: degrees !< Angles in degrees.
   integer(I4P)                                         :: npts, i, cell_idx !< Counters.
   real(R8P)                                            :: seg_len, t, val, nan_v !< Interpolation.
   real(R8P), allocatable                               :: pvals(:), cvals(:) !< Field arrays.
   logical                                              :: is_plain_cell, found !< Flags.

   iostat = 0_I4P
   iomsg = ''
   if (mesh%n_cells < 1_I4P) then
      call fail('line_unstructured: mesh is empty', iostat, iomsg)
      return
   endif
   if (.not. all(ieee_is_finite(p0)) .or. .not. all(ieee_is_finite(p1))) then
      call fail('line_unstructured: endpoints must be finite', iostat, iomsg)
      return
   endif
   npts = 256_I4P
   if (present(points)) npts = max(2_I4P, points)

   line%n = npts
   line%null_axis = [.false., .false., mesh%is_2d]
   if (allocated(line%p))      deallocate(line%p)
   if (allocated(line%s))      deallocate(line%s)
   if (allocated(line%owner))  deallocate(line%owner)
   if (allocated(line%cut))    deallocate(line%cut)
   if (allocated(line%values)) deallocate(line%values)
   allocate(line%p(3, npts), line%s(npts), line%owner(npts), line%cut(0), line%values(npts))

   seg_len = norm2(p1 - p0)
   do i = 1_I4P, npts
      t = real(i - 1_I4P, R8P) / real(npts - 1_I4P, R8P)
      line%p(:, i) = p0 + t * (p1 - p0)
      line%s(i)    = t * seg_len
      line%owner(i) = 0_I4P
   enddo

   cell_idx = mesh%cell_field_index(field)
   is_plain_cell = (cell_idx > 0_I4P .and. mesh%point_field_index(field) == 0_I4P)
   if (is_plain_cell) then
      allocate(cvals(mesh%n_cells))
      cvals = mesh%cell_fields(cell_idx)%v
      allocate(pvals(0))
   else
      call eval_unstructured_field(mesh, field, pvals, iostat, iomsg, symbols=symbols, degrees=degrees)
      if (iostat /= 0_I4P) return
      allocate(cvals(0))
   endif

   nan_v = ieee_value(1.0_R8P, ieee_quiet_nan)
   !$omp parallel do default(none) shared(mesh, line, pvals, cvals, is_plain_cell, npts, nan_v) &
   !$omp private(i, val, found) schedule(static)
   do i = 1_I4P, npts
      if (is_plain_cell) then
         call mesh%eval_cell_field(line%p(:, i), cvals, val, found)
      else
         call mesh%eval_point_field(line%p(:, i), pvals, val, found)
      endif
      line%values(i) = merge(val, nan_v, found)
   enddo
   !$omp end parallel do
   endsubroutine line_unstructured

   !--- Internal expression, macro, operator, and linear-algebra helpers ------------------------------------------------

   subroutine eval_expr_on_nodes(expr, cols, np, out)
   !< Evaluate compiled `expression_object` at all `np` vertices using column table `cols(:, 1:np)`.
   type(expression_object), intent(in)  :: expr      !< Compiled expression.
   real(R8P),               intent(in)  :: cols(:,:) !< Column values `(ncols, np)`.
   integer(I4P),            intent(in)  :: np        !< Vertex count.
   real(R8P),               intent(out) :: out(:)    !< Output nodal values `(np)`.
   integer(I4P)                         :: i         !< Counter.

   do i = 1_I4P, np
      out(i) = expr%evaluate(cols(:, i), i - 1_I4P)
   enddo
   endsubroutine eval_expr_on_nodes

   pure function eval_vortex_op(op, ux, uy, uz, vx, vy, vz, wx, wy, wz, u0, v0, w0, r_cyl, eps) result(res)
   !< Compute any velocity-gradient or vortex-identification scalar at one vertex.
   integer(I4P), intent(in) :: op !< Operator constant.
   real(R8P),    intent(in) :: ux, uy, uz, vx, vy, vz, wx, wy, wz !< Velocity gradient components.
   real(R8P),    intent(in) :: u0, v0, w0, r_cyl, eps             !< Velocity, cylindrical radius, Omega eps.
   real(R8P)                :: res                                !< Computed scalar.
   real(R8P)                :: ox, oy, oz, s11, s22, s33, s12, s13, s23, o12, o13, o23 !< Tensors.
   real(R8P)                :: s2, o2, m11, m22, m33, m12, m13, m23, q, p, p2, inv_p !< Eigenvalue work.
   real(R8P)                :: b11, b22, b33, c11, c22, c33, c12, c13, c23, rv, phi, l1, l3 !< Cardano cubic.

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

   subroutine expand_macros(text, mesh, known, has_symbols, expanded, iostat, iomsg)
   !< Expand reusable mesh macros (and string variables from `known`) up to 8 nested passes.
   character(len=*),               intent(in)  :: text        !< Raw expression.
   type(unstructured_mesh_object), intent(in)  :: mesh        !< Mesh holding macros.
   type(symbols_object),           intent(in)  :: known       !< Script symbols.
   logical,                        intent(in)  :: has_symbols !< Whether script symbols were given.
   character(len=:), allocatable,  intent(out) :: expanded    !< Expanded expression.
   integer(I4P),                   intent(out) :: iostat      !< 0 on success.
   character(len=:), allocatable,  intent(out) :: iomsg       !< Error message.
   character(len=:), allocatable               :: cur, nxt, tok, rep !< Work buffers.
   integer(I4P)                                :: pass, i, j, n, m !< Counters.
   logical                                     :: changed, found !< State.
   character(len=1)                            :: quote       !< Quote state.

   iostat = 0_I4P ; iomsg = ''
   cur = trim(text)
   do pass = 1_I4P, 8_I4P
      changed = .false.
      nxt = ''
      n = len(cur, kind=I4P)
      i = 1_I4P
      quote = ' '
      do while (i <= n)
         if (quote /= ' ') then
            nxt = nxt//cur(i:i)
            if (cur(i:i) == quote) quote = ' '
            i = i + 1_I4P
            cycle
         endif
         if (cur(i:i) == '"' .or. cur(i:i) == "'") then
            quote = cur(i:i)
            nxt = nxt//cur(i:i)
            i = i + 1_I4P
            cycle
         endif
         if (index(LETTERS, cur(i:i)) > 0) then
            j = i
            do while (j < n)
               if (index(NAME_CHARS, cur(j + 1_I4P:j + 1_I4P)) == 0) exit
               j = j + 1_I4P
            enddo
            tok = cur(i:j)
            found = .false.
            rep = ''
            if (j < n) then
               if (cur(j + 1_I4P:j + 1_I4P) == '(') then
                  nxt = nxt//tok
                  i = j + 1_I4P
                  cycle
               endif
            endif
            if (.not. mesh%has_field(tok)) then
               if (allocated(mesh%macro_names)) then
                  do m = 1_I4P, size(mesh%macro_names, kind=I4P)
                     if (trim(mesh%macro_names(m)) == tok) then
                        rep = trim(mesh%macro_exprs(m))
                        found = .true.
                        exit
                     endif
                  enddo
               endif
               if (.not. found .and. has_symbols) then
                  call known%string_of(tok, rep, found)
                  if (found) found = len_trim(rep) > 0
               endif
            endif
            if (found) then
               nxt = nxt//'('//rep//')'
               changed = .true.
            else
               nxt = nxt//tok
            endif
            i = j + 1_I4P
         else
            nxt = nxt//cur(i:i)
            i = i + 1_I4P
         endif
      enddo
      cur = nxt
      if (.not. changed) exit
      if (pass == 8_I4P) then
         call fail('cyclic macro expansion in '//trim(text), iostat, iomsg)
         return
      endif
   enddo
   expanded = cur
   endsubroutine expand_macros

   pure subroutine last_operator(text, op, first, openp, closep)
   !< Find the innermost (rightmost) operator call in `text`.
   character(len=*), intent(in)  :: text               !< Expression text.
   integer(I4P),     intent(out) :: op, first, openp, closep !< Found span (op=0 if none).
   integer(I4P)                  :: i, j, k, n, depth  !< Counters.
   character(len=1)              :: quote              !< Active quote.

   op = 0_I4P ; first = 0_I4P ; openp = 0_I4P ; closep = 0_I4P
   n = len_trim(text, kind=I4P)
   quote = ' '
   i = 1_I4P
   do while (i <= n)
      if (quote /= ' ') then
         if (text(i:i) == quote) quote = ' '
         i = i + 1_I4P ; cycle
      endif
      if (text(i:i) == '"' .or. text(i:i) == "'") then
         quote = text(i:i) ; i = i + 1_I4P ; cycle
      endif
      if (index(LETTERS, text(i:i)) > 0) then
         j = i
         do while (j < n)
            if (index(NAME_CHARS, text(j + 1_I4P:j + 1_I4P)) == 0) exit
            j = j + 1_I4P
         enddo
         if (j < n) then
            if (text(j + 1_I4P:j + 1_I4P) == '(') then
               do k = 1_I4P, size(OPERATORS, kind=I4P)
                  if (text(i:j) == trim(OPERATORS(k))) then
                     op = k ; first = i ; openp = j + 1_I4P
                     exit
                  endif
               enddo
            endif
         endif
         i = j + 1_I4P
      else
         i = i + 1_I4P
      endif
   enddo
   if (op == 0_I4P) return
   depth = 0_I4P
   quote = ' '
   do i = openp, n
      if (quote /= ' ') then
         if (text(i:i) == quote) quote = ' '
         cycle
      endif
      if (text(i:i) == '"' .or. text(i:i) == "'") then
         quote = text(i:i) ; cycle
      endif
      if (text(i:i) == '(') then
         depth = depth + 1_I4P
      elseif (text(i:i) == ')') then
         depth = depth - 1_I4P
         if (depth == 0_I4P) then
            closep = i
            return
         endif
      endif
   enddo
   endsubroutine last_operator

   pure subroutine split_args(text, nargs, arg_lo, arg_hi, iostat, iomsg)
   !< Split comma-separated operator arguments respecting parentheses and quotes.
   character(len=*),              intent(in)  :: text      !< Argument list.
   integer(I4P),                  intent(out) :: nargs     !< Argument count.
   integer(I4P),                  intent(out) :: arg_lo(4) !< Start offsets.
   integer(I4P),                  intent(out) :: arg_hi(4) !< End offsets.
   integer(I4P),                  intent(out) :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg     !< Error message.
   character(len=1)                           :: quote     !< Quote state.
   integer(I4P)                               :: i, s, lvl, n !< Counters.

   iostat = 0_I4P ; iomsg = '' ; nargs = 0_I4P ; arg_lo = 0_I4P ; arg_hi = 0_I4P
   n = len_trim(text, kind=I4P)
   if (n == 0_I4P) then
      call fail('empty argument list', iostat, iomsg)
      return
   endif
   s = 1_I4P ; lvl = 0_I4P ; quote = ' '
   do i = 1_I4P, n
      if (quote /= ' ') then
         if (text(i:i) == quote) quote = ' '
         cycle
      endif
      if (text(i:i) == '"' .or. text(i:i) == "'") then
         quote = text(i:i) ; cycle
      endif
      if (text(i:i) == '(') then
         lvl = lvl + 1_I4P
      elseif (text(i:i) == ')') then
         lvl = lvl - 1_I4P
      elseif (text(i:i) == ',' .and. lvl == 0_I4P) then
         if (nargs >= 4_I4P) then
            call fail('too many arguments (max 4)', iostat, iomsg)
            return
         endif
         if (len_trim(text(s:i - 1_I4P)) == 0) then
            call fail('empty argument', iostat, iomsg)
            return
         endif
         nargs = nargs + 1_I4P
         arg_lo(nargs) = s
         arg_hi(nargs) = i - 1_I4P
         s = i + 1_I4P
      endif
   enddo
   if (nargs >= 4_I4P) then
      call fail('too many arguments (max 4)', iostat, iomsg)
      return
   endif
   if (len_trim(text(s:n)) == 0) then
      call fail('empty trailing argument', iostat, iomsg)
      return
   endif
   nargs = nargs + 1_I4P
   arg_lo(nargs) = s
   arg_hi(nargs) = n
   endsubroutine split_args

   pure subroutine check_arity(op, nargs, iostat, iomsg)
   !< Check argument count for operator `op`.
   integer(I4P),                  intent(in)  :: op, nargs !< Operator, argument count.
   integer(I4P),                  intent(out) :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg     !< Error message.

   iostat = 0_I4P ; iomsg = ''
   select case (op)
   case (OP_DDX, OP_DDY, OP_DDZ, OP_LAPLACIAN, OP_GRAD)
      if (nargs /= 1_I4P) call fail(trim(OPERATORS(op))//' expects 1 argument', iostat, iomsg)
   case (OP_DIV_AXI)
      if (nargs /= 2_I4P) call fail('div_axi expects 2 arguments (u, v)', iostat, iomsg)
   case (OP_CURL_X, OP_CURL_Y, OP_HELICITY)
      if (nargs /= 3_I4P) call fail(trim(OPERATORS(op))//' expects 3 arguments (u, v, w)', iostat, iomsg)
   case (OP_DIV, OP_CURL_Z, OP_VORTICITY, OP_ENSTROPHY, OP_STRAIN_RATE, OP_Q_CRITERION, OP_LAMBDA2)
      if (nargs < 2_I4P .or. nargs > 3_I4P) call fail(trim(OPERATORS(op))//' expects 2 or 3 arguments', iostat, iomsg)
   case (OP_OMEGA_CRIT)
      if (nargs < 2_I4P .or. nargs > 4_I4P) call fail('omega_criterion expects 2 to 4 arguments', iostat, iomsg)
   endselect
   endsubroutine check_arity

   pure function is_name(s) result(yes)
   !< Return `.true.` if `s` is a valid identifier.
   character(len=*), intent(in) :: s   !< Candidate name.
   logical                      :: yes !< Valid flag.
   integer(I4P)                 :: i   !< Counter.

   yes = .false.
   if (len_trim(s) == 0) return
   if (index(LETTERS, s(1:1)) == 0) return
   do i = 2_I4P, len_trim(s, kind=I4P)
      if (index(NAME_CHARS, s(i:i)) == 0) return
   enddo
   yes = .true.
   endfunction is_name

   pure subroutine solve_sym3x3(a, rhs, x, ok)
   !< Solve 3x3 linear system `a * x = rhs` via cofactors.
   real(R8P), intent(in)  :: a(3, 3), rhs(3) !< Matrix and RHS.
   real(R8P), intent(out) :: x(3)            !< Solution.
   logical,   intent(out) :: ok              !< Nonsingular flag.
   real(R8P)              :: c1(3), c2(3), c3(3), det, invd !< Cofactors.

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
   endsubroutine solve_sym3x3

   pure function cross3(a, b) result(c)
   !< 3D cross product `a x b`.
   real(R8P), intent(in) :: a(3), b(3) !< Vectors.
   real(R8P)             :: c(3)       !< Cross product.

   c(1) = a(2) * b(3) - a(3) * b(2)
   c(2) = a(3) * b(1) - a(1) * b(3)
   c(3) = a(1) * b(2) - a(2) * b(1)
   endfunction cross3

   pure subroutine fail(message, iostat, iomsg)
   !< Set an error.
   character(len=*),              intent(in)  :: message !< Message.
   integer(I4P),                  intent(out) :: iostat  !< 1.
   character(len=:), allocatable, intent(out) :: iomsg   !< Message.

   iostat = 1_I4P
   iomsg = message
   endsubroutine fail
endmodule foresight_unstructured_ops
