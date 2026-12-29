!< foresight_mpi_insitu, distributed MPI + FUNDAL GPU in-situ CFD visualization bridge (zero `use mpi` in `src/lib/`).
module foresight_mpi_insitu
!< foresight_mpi_insitu, distributed MPI + FUNDAL GPU in-situ CFD visualization bridge.
!<
!< Excluded from all serial builds (`src/mpi/`); serial `foresight` has zero `use mpi` or `use mpi_f08`.
!< Enables running CFD solvers (e.g. ADAM/FLUME/FNL) to render 2D slices, oblique planes, line-of-sight optical plates,
!< and GPU-resident ADAM device slices directly from live distributed memory without writing checkpoints to disk:
!< - `insitu_bridge_object`: duplicates the caller communicator (`MPI_Comm_dup`, per MPI-5.0 Ch 7), manages rendering
!<   cadence (`should_trigger`), and defaults to explicit host staging with opt-in `FORESIGHT_GPU_AWARE_MPI=1`.
!< - `mpi_insitu_slice`: distributed axis-aligned 2D slice evaluated on each rank's local blocks (owning or zero-copy
!<   `set_field_view`) onto a common global grid and merged onto rank 0 via `MPI_Reduce` (`O(W*H)`).
!< - `mpi_insitu_oblique`: distributed arbitrary oblique 2D plane merged onto rank 0 via `MPI_Reduce`.
!< - `mpi_insitu_optical`: distributed 3D-to-2D line-of-sight integral (`MPI_SUM` across ranks) with optional optical
!<   filter (`'shadowgraph'`, `'schlieren'`, `'interferogram'`).
!< - `mpi_insitu_slice_adam_device`: slices ADAM's GPU-resident `q_gpu(nb, 1-ngc:ni+ngc, 1-ngc:nj+ngc, 1-ngc:nk+ngc, nv)`
!<   on device via FUNDAL (`slice_adam_device_blocks`, zero 3D D2H transfer) and merges the 2D slice across MPI ranks.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_quiet_nan, ieee_value
use foresight_insitu_device_kernels, only : INSITU_OP_GRAD, INSITU_OP_LAPL, INSITU_OP_VAR, INSITU_OP_VMAG, &
                                            slice_adam_device_blocks
use foresight_mesh, only : BLOCK_UNSET, mesh_object
use foresight_mesh_fields, only : field_expression
use foresight_mesh_slice, only : mesh_oblique_plane, mesh_plane
use foresight_optical, only : interferogram_filter, schlieren_filter, shadowgraph_filter
use mpi_f08
use penf, only : I4P, I8P, R8P

implicit none
private
public :: INSITU_OP_GRAD
public :: INSITU_OP_LAPL
public :: INSITU_OP_VAR
public :: INSITU_OP_VMAG
public :: insitu_bridge_object
public :: mpi_insitu_oblique
public :: mpi_insitu_optical
public :: mpi_insitu_slice
public :: mpi_insitu_slice_adam_device

type :: insitu_bridge_object
   !< MPI in-situ visualization bridge attached to a solver communicator.
   type(MPI_Comm) :: comm                    !< Isolated library communicator (`MPI_Comm_dup`).
   integer        :: rank          = 0       !< Local MPI rank in `comm`.
   integer        :: nprocs        = 1       !< Total MPI ranks in `comm`.
   integer(I8P)   :: cadence       = 1_I8P   !< Render every `cadence` solver steps.
   logical        :: gpu_aware_mpi = .false. !< Opt-in GPU-aware MPI via `FORESIGHT_GPU_AWARE_MPI=1`.
   logical        :: active        = .false. !< True after `init`, cleared by `free`.
   contains
      procedure, pass(self) :: init           !< Duplicate `comm`, record rank/size/cadence, check GPU-aware env.
      procedure, pass(self) :: free           !< Release duplicated communicator.
      procedure, pass(self) :: should_trigger !< True if `step` matches configured cadence.
      procedure, pass(self) :: is_root        !< True on rank 0.
endtype insitu_bridge_object

contains
   !--- Bridge Lifecycle -----------------------------------------------------------------------------------------------

   subroutine init(self, comm, cadence)
   !< Initialize the in-situ bridge on an isolated `MPI_Comm_dup` of `comm`.
   class(insitu_bridge_object), intent(inout)        :: self
   type(MPI_Comm),              intent(in)           :: comm
   integer(I8P),                intent(in), optional :: cadence
   integer                                           :: ierr
   character(len=32)                                 :: env_val
   integer(I4P)                                      :: env_len, env_stat

   if (self%active) call self%free()
   call MPI_Comm_dup(comm, self%comm, ierr)
   call MPI_Comm_rank(self%comm, self%rank, ierr)
   call MPI_Comm_size(self%comm, self%nprocs, ierr)
   self%cadence = 1_I8P
   if (present(cadence)) self%cadence = max(cadence, 1_I8P)
   self%gpu_aware_mpi = .false.
   call get_environment_variable('FORESIGHT_GPU_AWARE_MPI', value=env_val, length=env_len, status=env_stat)
   if (env_stat == 0_I4P .and. env_len > 0_I4P) then
      if (trim(adjustl(env_val)) == '1' .or. trim(adjustl(env_val)) == 'true') self%gpu_aware_mpi = .true.
   endif
   self%active = .true.
   endsubroutine init

   subroutine free(self)
   !< Release the duplicated MPI communicator.
   class(insitu_bridge_object), intent(inout) :: self
   integer                                    :: ierr

   if (self%active) then
      call MPI_Comm_free(self%comm, ierr)
      self%active = .false.
   endif
   self%rank = 0 ; self%nprocs = 1
   endsubroutine free

   pure function should_trigger(self, step) result(yes)
   !< Return `.true.` when `step` falls on `self%cadence` (`step >= 0` and `mod(step, cadence) == 0`).
   class(insitu_bridge_object), intent(in) :: self
   integer(I8P),                intent(in) :: step
   logical                                 :: yes

   yes = self%active .and. (step >= 0_I8P) .and. (mod(step, max(self%cadence, 1_I8P)) == 0_I8P)
   endfunction should_trigger

   pure function is_root(self) result(yes)
   !< Return `.true.` on rank 0 of the bridge communicator.
   class(insitu_bridge_object), intent(in) :: self
   logical                                 :: yes

   yes = (self%rank == 0)
   endfunction is_root

   !--- Distributed 2D Axis-Aligned Slice ------------------------------------------------------------------------------

   subroutine mpi_insitu_slice(bridge, local_mesh, expr, normal, position, global_plane, iostat, iomsg, nu, nv)
   !< Evaluate `expr` on an axis-aligned 2D slice (`normal = 1, 2, 3`, `position`) across all MPI ranks and merge onto
   !< rank 0 into `global_plane` (`O(W*H)` `MPI_Reduce`, bit-identical to serial on disjoint domain decompositions).
   type(insitu_bridge_object),    intent(in)           :: bridge
   type(mesh_object),             intent(in)           :: local_mesh
   character(len=*),              intent(in)           :: expr
   integer(I4P),                  intent(in)           :: normal
   real(R8P),                     intent(in)           :: position
   type(mesh_plane),              intent(out)          :: global_plane
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   integer(I4P),                  intent(in), optional :: nu, nv

   type(field_expression) :: fexpr
   type(mesh_plane)       :: lplane
   real(R8P)              :: llo(3), lhi(3), lsp(3), glo(3), ghi(3), gsp(3)
   integer(I4P)           :: a1, a2, n1, n2, nb, b, win(2, 3), vlo(3), lay(2, 3), i, j, ntot
   real(R8P), allocatable :: fv(:,:,:), lsum(:,:), lwt(:,:), gsum(:,:), gwt(:,:)
   real(R8P)              :: nan_v
   integer                :: mpi_err, lstat, gstat

   iostat = 0_I4P ; iomsg = ''
   if (.not. bridge%active) then
      iostat = 1_I4P ; iomsg = 'mpi_insitu_slice: bridge is not initialized' ; return
   endif
   if (normal < 1_I4P .or. normal > 3_I4P) then
      iostat = 1_I4P ; iomsg = 'mpi_insitu_slice: normal must be 1, 2, or 3' ; return
   endif

   call global_mesh_extents(bridge, local_mesh, llo, lhi, lsp, glo, ghi, gsp)
   call plane_axes_of(normal, a1, a2)
   if (present(nu) .and. present(nv)) then
      n1 = max(nu, 2_I4P) ; n2 = max(nv, 2_I4P)
   else
      n1 = max(2_I4P, nint((ghi(a1) - glo(a1)) / max(gsp(a1), 1.0e-30_R8P), I4P))
      n2 = max(2_I4P, nint((ghi(a2) - glo(a2)) / max(gsp(a2), 1.0e-30_R8P), I4P))
   endif

   nan_v = ieee_value(1.0_R8P, ieee_quiet_nan)
   lplane%normal   = normal
   lplane%axes     = [a1, a2]
   lplane%position = position
   lplane%flat     = .false.
   lplane%lo       = [glo(a1), glo(a2)]
   lplane%spacing  = [(ghi(a1) - glo(a1)) / real(n1, R8P), (ghi(a2) - glo(a2)) / real(n2, R8P)]
   lplane%n        = [n1, n2]
   allocate(lplane%values(n1, n2))
   lplane%values = nan_v

   call fexpr%compile(expr, local_mesh, iostat, iomsg)
   lstat = int(iostat)
   call MPI_Allreduce(lstat, gstat, 1, MPI_INTEGER, MPI_MAX, bridge%comm, mpi_err)
   if (gstat /= 0) then
      iostat = 1_I4P
      if (len(iomsg) == 0) iomsg = 'mpi_insitu_slice: expression compile failed on one or more ranks'
      return
   endif

   nb = 0_I4P
   if (allocated(local_mesh%blocks)) nb = size(local_mesh%blocks, kind=I4P)
   do b = 1_I4P, nb
      if (local_mesh%blocks(b)%kind == BLOCK_UNSET) cycle
      if (position < local_mesh%blocks(b)%lo(normal) - 1.0e-9_R8P * local_mesh%blocks(b)%spacing(normal)) cycle
      if (position > local_mesh%blocks(b)%hi(normal) + 1.0e-9_R8P * local_mesh%blocks(b)%spacing(normal)) cycle
      win = lplane%window(local_mesh%blocks(b))
      call fexpr%on_block_window(local_mesh, b, win, fv, vlo, lay, iostat, iomsg)
      if (iostat /= 0_I4P) exit
      call lplane%paint(local_mesh%blocks(b), fv, lay, v_lo=vlo)
   enddo

   lstat = int(iostat)
   call MPI_Allreduce(lstat, gstat, 1, MPI_INTEGER, MPI_MAX, bridge%comm, mpi_err)
   if (gstat /= 0) then
      iostat = 1_I4P
      if (len(iomsg) == 0) iomsg = 'mpi_insitu_slice: evaluation failed on one or more ranks'
      return
   endif

   allocate(lsum(n1, n2), lwt(n1, n2))
   do j = 1_I4P, n2
      do i = 1_I4P, n1
         if (ieee_is_finite(lplane%values(i, j))) then
            lsum(i, j) = lplane%values(i, j)
            lwt(i, j)  = 1.0_R8P
         else
            lsum(i, j) = 0.0_R8P
            lwt(i, j)  = 0.0_R8P
         endif
      enddo
   enddo
   if (bridge%is_root()) then
      allocate(gsum(n1, n2), gwt(n1, n2))
   else
      allocate(gsum(1, 1), gwt(1, 1))
   endif
   ntot = n1 * n2
   call MPI_Reduce(lsum, gsum, int(ntot), MPI_DOUBLE_PRECISION, MPI_SUM, 0, bridge%comm, mpi_err)
   call MPI_Reduce(lwt,  gwt,  int(ntot), MPI_DOUBLE_PRECISION, MPI_SUM, 0, bridge%comm, mpi_err)

   global_plane%normal   = lplane%normal
   global_plane%axes     = lplane%axes
   global_plane%position = lplane%position
   global_plane%flat     = .false.
   global_plane%lo       = lplane%lo
   global_plane%spacing  = lplane%spacing
   global_plane%n        = lplane%n
   if (bridge%is_root()) then
      allocate(global_plane%values(n1, n2))
      do j = 1_I4P, n2
         do i = 1_I4P, n1
            if (gwt(i, j) > 0.5_R8P) then
               global_plane%values(i, j) = gsum(i, j) / gwt(i, j)
            else
               global_plane%values(i, j) = nan_v
            endif
         enddo
      enddo
   endif
   endsubroutine mpi_insitu_slice

   !--- Distributed Oblique 2D Plane -----------------------------------------------------------------------------------

   subroutine mpi_insitu_oblique(bridge, local_mesh, expr, origin, normal_vec, global_plane, iostat, iomsg, &
                                 nu, nv, half_u, half_v)
   !< Evaluate `expr` on an arbitrary oblique 3D plane across all MPI ranks and merge onto rank 0 via `MPI_Reduce`.
   type(insitu_bridge_object),    intent(in)           :: bridge
   type(mesh_object),             intent(in)           :: local_mesh
   character(len=*),              intent(in)           :: expr
   real(R8P),                     intent(in)           :: origin(3), normal_vec(3)
   type(mesh_oblique_plane),      intent(out)          :: global_plane
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   integer(I4P),                  intent(in), optional :: nu, nv
   real(R8P),                     intent(in), optional :: half_u, half_v

   type(field_expression)   :: fexpr
   type(mesh_oblique_plane) :: lplane
   real(R8P)                :: llo(3), lhi(3), lsp(3), glo(3), ghi(3), gsp(3)
   real(R8P)                :: nrm(3), nn, uax(3), vax(3), c3(3), umin, umax, vmin, vmax, sp_min, hu, hv, nan_v
   integer(I4P)             :: n1, n2, nb, b, win(2, 3), vlo(3), lay(2, 3), i, j, ic, ntot
   real(R8P), allocatable   :: fv(:,:,:), lsum(:,:), lwt(:,:), gsum(:,:), gwt(:,:)
   integer                  :: mpi_err, lstat, gstat

   iostat = 0_I4P ; iomsg = ''
   if (.not. bridge%active) then
      iostat = 1_I4P ; iomsg = 'mpi_insitu_oblique: bridge is not initialized' ; return
   endif
   nn = sqrt(dot_product(normal_vec, normal_vec))
   if (nn <= 1.0e-30_R8P) then
      iostat = 1_I4P ; iomsg = 'mpi_insitu_oblique: zero normal vector' ; return
   endif
   nrm = normal_vec / nn
   if (abs(nrm(1)) < 0.9_R8P) then
      uax = [1.0_R8P, 0.0_R8P, 0.0_R8P] - nrm(1) * nrm
   else
      uax = [0.0_R8P, 1.0_R8P, 0.0_R8P] - nrm(2) * nrm
   endif
   uax = uax / max(sqrt(dot_product(uax, uax)), 1.0e-30_R8P)
   vax = cross3_r8(nrm, uax)

   call global_mesh_extents(bridge, local_mesh, llo, lhi, lsp, glo, ghi, gsp)
   umin = huge(1.0_R8P) ; umax = -huge(1.0_R8P)
   vmin = huge(1.0_R8P) ; vmax = -huge(1.0_R8P)
   do ic = 0_I4P, 7_I4P
      c3(1) = merge(ghi(1), glo(1), iand(ic, 1_I4P) /= 0_I4P) - origin(1)
      c3(2) = merge(ghi(2), glo(2), iand(ic, 2_I4P) /= 0_I4P) - origin(2)
      c3(3) = merge(ghi(3), glo(3), iand(ic, 4_I4P) /= 0_I4P) - origin(3)
      umin = min(umin, dot_product(c3, uax)) ; umax = max(umax, dot_product(c3, uax))
      vmin = min(vmin, dot_product(c3, vax)) ; vmax = max(vmax, dot_product(c3, vax))
   enddo
   if (present(half_u)) then ; hu = max(half_u, 1.0e-12_R8P) ; umin = -hu ; umax = hu ; endif
   if (present(half_v)) then ; hv = max(half_v, 1.0e-12_R8P) ; vmin = -hv ; vmax = hv ; endif
   sp_min = max(minval(gsp), 1.0e-30_R8P)
   if (present(nu) .and. present(nv)) then
      n1 = max(nu, 2_I4P) ; n2 = max(nv, 2_I4P)
   else
      n1 = max(2_I4P, nint((umax - umin) / sp_min, I4P))
      n2 = max(2_I4P, nint((vmax - vmin) / sp_min, I4P))
   endif

   nan_v = ieee_value(1.0_R8P, ieee_quiet_nan)
   lplane%origin  = origin
   lplane%normal  = nrm
   lplane%u_axis  = uax
   lplane%v_axis  = vax
   lplane%lo      = [umin, vmin]
   lplane%spacing = [(umax - umin) / real(n1, R8P), (vmax - vmin) / real(n2, R8P)]
   lplane%n       = [n1, n2]
   allocate(lplane%values(n1, n2))
   lplane%values = nan_v

   call fexpr%compile(expr, local_mesh, iostat, iomsg)
   lstat = int(iostat)
   call MPI_Allreduce(lstat, gstat, 1, MPI_INTEGER, MPI_MAX, bridge%comm, mpi_err)
   if (gstat /= 0) then ; iostat = 1_I4P ; return ; endif

   nb = 0_I4P
   if (allocated(local_mesh%blocks)) nb = size(local_mesh%blocks, kind=I4P)
   do b = 1_I4P, nb
      if (local_mesh%blocks(b)%kind == BLOCK_UNSET) cycle
      win(1, :) = 1_I4P
      win(2, :) = local_mesh%blocks(b)%stored()
      call fexpr%on_block_window(local_mesh, b, win, fv, vlo, lay, iostat, iomsg)
      if (iostat /= 0_I4P) exit
      call lplane%paint(local_mesh%blocks(b), fv, lay, v_lo=vlo)
   enddo

   lstat = int(iostat)
   call MPI_Allreduce(lstat, gstat, 1, MPI_INTEGER, MPI_MAX, bridge%comm, mpi_err)
   if (gstat /= 0) then ; iostat = 1_I4P ; return ; endif

   allocate(lsum(n1, n2), lwt(n1, n2))
   do j = 1_I4P, n2
      do i = 1_I4P, n1
         if (ieee_is_finite(lplane%values(i, j))) then
            lsum(i, j) = lplane%values(i, j) ; lwt(i, j) = 1.0_R8P
         else
            lsum(i, j) = 0.0_R8P ; lwt(i, j) = 0.0_R8P
         endif
      enddo
   enddo
   if (bridge%is_root()) then
      allocate(gsum(n1, n2), gwt(n1, n2))
   else
      allocate(gsum(1, 1), gwt(1, 1))
   endif
   ntot = n1 * n2
   call MPI_Reduce(lsum, gsum, int(ntot), MPI_DOUBLE_PRECISION, MPI_SUM, 0, bridge%comm, mpi_err)
   call MPI_Reduce(lwt,  gwt,  int(ntot), MPI_DOUBLE_PRECISION, MPI_SUM, 0, bridge%comm, mpi_err)

   global_plane%origin  = lplane%origin
   global_plane%normal  = lplane%normal
   global_plane%u_axis  = lplane%u_axis
   global_plane%v_axis  = lplane%v_axis
   global_plane%lo      = lplane%lo
   global_plane%spacing = lplane%spacing
   global_plane%n       = lplane%n
   if (bridge%is_root()) then
      allocate(global_plane%values(n1, n2))
      do j = 1_I4P, n2
         do i = 1_I4P, n1
            if (gwt(i, j) > 0.5_R8P) then
               global_plane%values(i, j) = gsum(i, j) / gwt(i, j)
            else
               global_plane%values(i, j) = nan_v
            endif
         enddo
      enddo
   endif
   endsubroutine mpi_insitu_oblique

   !--- Distributed 3D-to-2D Line-of-Sight Optical Diagnostic ----------------------------------------------------------

   subroutine mpi_insitu_optical(bridge, local_mesh, expr, axis, global_plane, iostat, iomsg, filter, nu, nv)
   !< Integrate `expr` along line-of-sight `axis` (`1, 2, 3`) across all MPI ranks via exact additive `MPI_SUM` into
   !< `global_plane` on rank 0, optionally applying `'shadowgraph'`, `'schlieren'`, or `'interferogram'` optical filter.
   type(insitu_bridge_object),    intent(in)           :: bridge
   type(mesh_object),             intent(in)           :: local_mesh
   character(len=*),              intent(in)           :: expr
   integer(I4P),                  intent(in)           :: axis
   type(mesh_plane),              intent(out)          :: global_plane
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   character(len=*),              intent(in), optional :: filter
   integer(I4P),                  intent(in), optional :: nu, nv

   type(field_expression) :: fexpr
   type(mesh_plane)       :: lplane
   real(R8P)              :: llo(3), lhi(3), lsp(3), glo(3), ghi(3), gsp(3)
   integer(I4P)           :: a1, a2, n1, n2, nb, b, win(2, 3), vlo(3), lay(2, 3), ntot
   real(R8P), allocatable :: fv(:,:,:), slab(:,:), gvals(:,:), filt(:,:)
   integer                :: mpi_err, lstat, gstat

   iostat = 0_I4P ; iomsg = ''
   if (.not. bridge%active) then
      iostat = 1_I4P ; iomsg = 'mpi_insitu_optical: bridge is not initialized' ; return
   endif
   if (axis < 1_I4P .or. axis > 3_I4P) then
      iostat = 1_I4P ; iomsg = 'mpi_insitu_optical: axis must be 1, 2, or 3' ; return
   endif

   call global_mesh_extents(bridge, local_mesh, llo, lhi, lsp, glo, ghi, gsp)
   call plane_axes_of(axis, a1, a2)
   if (present(nu) .and. present(nv)) then
      n1 = max(nu, 2_I4P) ; n2 = max(nv, 2_I4P)
   else
      n1 = max(2_I4P, nint((ghi(a1) - glo(a1)) / max(gsp(a1), 1.0e-30_R8P), I4P))
      n2 = max(2_I4P, nint((ghi(a2) - glo(a2)) / max(gsp(a2), 1.0e-30_R8P), I4P))
   endif

   lplane%normal   = axis
   lplane%axes     = [a1, a2]
   lplane%position = 0.5_R8P * (glo(axis) + ghi(axis))
   lplane%flat     = .false.
   lplane%lo       = [glo(a1), glo(a2)]
   lplane%spacing  = [(ghi(a1) - glo(a1)) / real(n1, R8P), (ghi(a2) - glo(a2)) / real(n2, R8P)]
   lplane%n        = [n1, n2]
   allocate(lplane%values(n1, n2))
   lplane%values = 0.0_R8P

   call fexpr%compile(expr, local_mesh, iostat, iomsg)
   lstat = int(iostat)
   call MPI_Allreduce(lstat, gstat, 1, MPI_INTEGER, MPI_MAX, bridge%comm, mpi_err)
   if (gstat /= 0) then ; iostat = 1_I4P ; return ; endif

   nb = 0_I4P
   if (allocated(local_mesh%blocks)) nb = size(local_mesh%blocks, kind=I4P)
   do b = 1_I4P, nb
      if (local_mesh%blocks(b)%kind == BLOCK_UNSET) cycle
      win = lplane%window_los(local_mesh%blocks(b))
      call fexpr%on_block_window(local_mesh, b, win, fv, vlo, lay, iostat, iomsg)
      if (iostat /= 0_I4P) exit
      call lplane%compute_los_slab(local_mesh%blocks(b), fv, lay, v_lo=vlo, slab=slab)
      call lplane%add_los_slab(local_mesh%blocks(b), lay, slab)
   enddo

   lstat = int(iostat)
   call MPI_Allreduce(lstat, gstat, 1, MPI_INTEGER, MPI_MAX, bridge%comm, mpi_err)
   if (gstat /= 0) then ; iostat = 1_I4P ; return ; endif

   if (bridge%is_root()) then
      allocate(gvals(n1, n2))
   else
      allocate(gvals(1, 1))
   endif
   ntot = n1 * n2
   call MPI_Reduce(lplane%values, gvals, int(ntot), MPI_DOUBLE_PRECISION, MPI_SUM, 0, bridge%comm, mpi_err)

   global_plane%normal   = lplane%normal
   global_plane%axes     = lplane%axes
   global_plane%position = lplane%position
   global_plane%flat     = .false.
   global_plane%lo       = lplane%lo
   global_plane%spacing  = lplane%spacing
   global_plane%n        = lplane%n
   if (bridge%is_root()) then
      if (present(filter)) then
         select case (trim(adjustl(filter)))
         case ('shadowgraph')
            call shadowgraph_filter(gvals, filt)
            call move_alloc(filt, global_plane%values)
         case ('schlieren')
            call schlieren_filter(gvals, filt)
            call move_alloc(filt, global_plane%values)
         case ('interferogram')
            call interferogram_filter(gvals, max((maxval(gvals) - minval(gvals)) / 8.0_R8P, 1.0e-12_R8P), &
                                      minval(gvals), filt)
            call move_alloc(filt, global_plane%values)
         case default
            call move_alloc(gvals, global_plane%values)
         endselect
      else
         call move_alloc(gvals, global_plane%values)
      endif
   endif
   endsubroutine mpi_insitu_optical

   !--- Distributed FUNDAL GPU-Resident ADAM-Layout Slice --------------------------------------------------------------

   subroutine mpi_insitu_slice_adam_device(bridge, nb, ni, nj, nk, ngc, nv, q_dev, bmin, dxyz, normal, position, &
                                           nu, nv_pix, var_id, global_plane, op_id, q_on_device)
   !< Slice ADAM's GPU-resident `q_gpu(nb, 1-ngc:ni+ngc, 1-ngc:nj+ngc, 1-ngc:nk+ngc, nv)` on each rank's device via
   !< FUNDAL (zero 3D D2H transfer) and merge the compact `(nu, nv_pix)` 2D slices onto rank 0 via `MPI_Reduce`.
   type(insitu_bridge_object), intent(in)           :: bridge
   integer(I4P),               intent(in)           :: nb, ni, nj, nk, ngc, nv, normal, nu, nv_pix, var_id
   real(R8P),                  intent(in), target   :: q_dev(nb, ni + 2_I4P * ngc, nj + 2_I4P * ngc, nk + 2_I4P * ngc, nv)
   real(R8P),                  intent(in), target   :: bmin(3, nb), dxyz(3, nb)
   real(R8P),                  intent(in)           :: position
   type(mesh_plane),           intent(out)          :: global_plane
   integer(I4P),               intent(in), optional :: op_id
   logical,                    intent(in), optional :: q_on_device

   real(R8P)              :: llo(3), lhi(3), glo(3), ghi(3), lo2(2), hi2(2), nan_v
   integer(I4P)           :: a1, a2, b, i, j, ntot
   real(R8P), allocatable :: lvals(:,:), lwt(:,:), gsum(:,:), gwt(:,:)
   integer(I4P), allocatable :: lvalid(:,:)
   integer                :: mpi_err

   llo = huge(1.0_R8P) ; lhi = -huge(1.0_R8P)
   do b = 1_I4P, nb
      llo = min(llo, bmin(:, b))
      lhi(1) = max(lhi(1), bmin(1, b) + real(ni, R8P) * dxyz(1, b))
      lhi(2) = max(lhi(2), bmin(2, b) + real(nj, R8P) * dxyz(2, b))
      lhi(3) = max(lhi(3), bmin(3, b) + real(nk, R8P) * dxyz(3, b))
   enddo
   call MPI_Allreduce(llo, glo, 3, MPI_DOUBLE_PRECISION, MPI_MIN, bridge%comm, mpi_err)
   call MPI_Allreduce(lhi, ghi, 3, MPI_DOUBLE_PRECISION, MPI_MAX, bridge%comm, mpi_err)
   call plane_axes_of(normal, a1, a2)
   lo2 = [glo(a1), glo(a2)] ; hi2 = [ghi(a1), ghi(a2)]

   allocate(lvals(nu, nv_pix), lvalid(nu, nv_pix), lwt(nu, nv_pix))
   call slice_adam_device_blocks(nb, ni, nj, nk, ngc, nv, q_dev, bmin, dxyz, normal, position, &
                                 lo2, hi2, nu, nv_pix, lvals, lvalid, var_id, op_id=op_id, q_on_device=q_on_device)
   do j = 1_I4P, nv_pix
      do i = 1_I4P, nu
         if (lvalid(i, j) > 0_I4P) then
            lwt(i, j) = 1.0_R8P
         else
            lvals(i, j) = 0.0_R8P
            lwt(i, j)   = 0.0_R8P
         endif
      enddo
   enddo

   if (bridge%is_root()) then
      allocate(gsum(nu, nv_pix), gwt(nu, nv_pix))
   else
      allocate(gsum(1, 1), gwt(1, 1))
   endif
   ntot = nu * nv_pix
   call MPI_Reduce(lvals, gsum, int(ntot), MPI_DOUBLE_PRECISION, MPI_SUM, 0, bridge%comm, mpi_err)
   call MPI_Reduce(lwt,   gwt,  int(ntot), MPI_DOUBLE_PRECISION, MPI_SUM, 0, bridge%comm, mpi_err)

   global_plane%normal   = normal
   global_plane%axes     = [a1, a2]
   global_plane%position = position
   global_plane%flat     = .false.
   global_plane%lo       = lo2
   global_plane%spacing  = [(hi2(1) - lo2(1)) / real(nu, R8P), (hi2(2) - lo2(2)) / real(nv_pix, R8P)]
   global_plane%n        = [nu, nv_pix]
   if (bridge%is_root()) then
      nan_v = ieee_value(1.0_R8P, ieee_quiet_nan)
      allocate(global_plane%values(nu, nv_pix))
      do j = 1_I4P, nv_pix
         do i = 1_I4P, nu
            if (gwt(i, j) > 0.5_R8P) then
               global_plane%values(i, j) = gsum(i, j) / gwt(i, j)
            else
               global_plane%values(i, j) = nan_v
            endif
         enddo
      enddo
   endif
   endsubroutine mpi_insitu_slice_adam_device

   !--- Internal Helpers -----------------------------------------------------------------------------------------------

   subroutine global_mesh_extents(bridge, local_mesh, llo, lhi, lsp, glo, ghi, gsp)
   type(insitu_bridge_object), intent(in)  :: bridge
   type(mesh_object),          intent(in)  :: local_mesh
   real(R8P),                  intent(out) :: llo(3), lhi(3), lsp(3), glo(3), ghi(3), gsp(3)
   integer(I4P)                            :: nb, b
   integer                                 :: mpi_err

   llo = huge(1.0_R8P) ; lhi = -huge(1.0_R8P) ; lsp = huge(1.0_R8P)
   nb = 0_I4P
   if (allocated(local_mesh%blocks)) nb = size(local_mesh%blocks, kind=I4P)
   do b = 1_I4P, nb
      if (local_mesh%blocks(b)%kind == BLOCK_UNSET) cycle
      llo = min(llo, local_mesh%blocks(b)%lo)
      lhi = max(lhi, local_mesh%blocks(b)%hi)
      lsp = min(lsp, local_mesh%blocks(b)%spacing)
   enddo
   call MPI_Allreduce(llo, glo, 3, MPI_DOUBLE_PRECISION, MPI_MIN, bridge%comm, mpi_err)
   call MPI_Allreduce(lhi, ghi, 3, MPI_DOUBLE_PRECISION, MPI_MAX, bridge%comm, mpi_err)
   call MPI_Allreduce(lsp, gsp, 3, MPI_DOUBLE_PRECISION, MPI_MIN, bridge%comm, mpi_err)
   endsubroutine global_mesh_extents

   pure subroutine plane_axes_of(normal, a1, a2)
   integer(I4P), intent(in)  :: normal
   integer(I4P), intent(out) :: a1, a2
   select case (normal)
   case (1_I4P) ; a1 = 2_I4P ; a2 = 3_I4P
   case (2_I4P) ; a1 = 1_I4P ; a2 = 3_I4P
   case default ; a1 = 1_I4P ; a2 = 2_I4P
   endselect
   endsubroutine plane_axes_of

   pure function cross3_r8(a, b) result(c)
   real(R8P), intent(in) :: a(3), b(3)
   real(R8P)             :: c(3)
   c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
   endfunction cross3_r8
endmodule foresight_mpi_insitu
