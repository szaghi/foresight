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
use foresight_png, only : png_write
use foresight_render3d, only : scene3d_object
use foresight_render3d_annot, only : draw_scene3d_annotations
use foresight_volume_render, only : raycast_multivolume_ray, raycast_volume_ray
use mpi_f08
use penf, only : I4P, I8P, R4P, R8P

implicit none
private
public :: INSITU_OP_GRAD
public :: INSITU_OP_LAPL
public :: INSITU_OP_VAR
public :: INSITU_OP_VMAG
public :: insitu_bridge_object
public :: mpi_insitu_oblique
public :: mpi_insitu_optical
public :: mpi_insitu_render3d
public :: mpi_insitu_slice
public :: mpi_insitu_slice_adam_device
public :: mpi_insitu_step_3d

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

   !--- Distributed Sort-Last 3D Scene Compositing ----------------------------------------------------------------------

   subroutine mpi_insitu_render3d(bridge, local_scene, rgba_global, iostat, iomsg)
   !< Render each rank's local 3D geometry and optional sub-volume, then sort-last composite across `bridge%comm` in
   !< `O(log P)` binary-tree stages (`O(W*H)` memory and communication per rank) onto rank 0 into `rgba_global(4,W,H)`.
   !< - Opaque pass: exact Z-buffer minimum reduction (`0` byte diffs vs serial when `ssao=.false.` and `shadows=.false.`).
   !< - Volume pass: global opaque Z-buffer broadcast + front-to-back visibility-ordered Porter-Duff binary-tree merge.
   !< - Annotations (`axes_box`, `triad`, `scalebar`): applied once on rank 0 using global reduced geometry bounds.
   type(insitu_bridge_object),    intent(in)    :: bridge
   type(scene3d_object),          intent(inout) :: local_scene
   integer(I4P), allocatable,     intent(out)   :: rgba_global(:,:,:)
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg

   real(R4P), parameter :: Z_INF = 1.0e30_R4P
   real(R8P), parameter :: PI_R8 = acos(-1.0_R8P)
   integer(I4P), parameter :: N_OVERLAP_SUB = 24_I4P
   integer(I4P) :: w, h, rw, rh, px, py, qx, qy, m, iv, cut_a1, cut_a2
   integer(I4P) :: my_level, max_level, n_excl, ie, n_planes, ip, n_slabs, is, n_sub, jsub, n_ov_ranks
   integer      :: mpi_err, step_p, peer, has_vol, any_vol, r, r2, k, tmp_i, my_pos, front_rank, ci, cj, ck
   real(R4P), allocatable :: lrgb(:,:,:), lzbuf(:,:), rrgb(:,:,:), rzbuf(:,:)
   real(R4P), allocatable :: vrgba(:,:,:), rvrgba(:,:,:), slab_loc(:,:,:), slab_sum(:,:,:)
   real(R4P), allocatable :: excl_lo(:,:), excl_hi(:,:)
   real(R8P), allocatable :: depths(:), all_meta(:,:), raw_planes(:), planes(:), slab_z0(:), slab_z1(:)
   integer,   allocatable :: order(:)
   real(R8P) :: lbmin(3), lbmax(3), gbmin(3), gbmax(3), my_depth, vctr(3), my_meta(10)
   real(R8P) :: z_min_r, z_max_r, z_cor, cor(3), z_diag, z_eps, za, zb, z_mid, tmp_r
   real(R4P) :: cpos(3), cr(3), cu(3), cf(3), zn, hw, hh, inv_fy, inv_so
   real(R4P) :: lkey_w(3), cam_az(2), cos_cut, r_uv, sx, sy, ro(3), rd(3), cos_th, t_op, t_a, t_b
   real(R4P) :: acc_r, acc_g, acc_b, acc_a, one_ma, r_a, g_a, b_a, tau_r, w_scale, tau_tot, a_slab, c_scale
   logical   :: is_ortho, has_local_bnds, has_overlap, ov_boxes
   integer   :: has_bnds_i, any_bnds_i

   iostat = 0_I4P ; iomsg = ''
   if (.not. bridge%active) then
      iostat = 1_I4P ; iomsg = 'mpi_insitu_render3d: bridge is not initialized' ; return
   endif
   w = local_scene%width ; h = local_scene%height
   if (w < 1_I4P .or. h < 1_I4P) then
      iostat = 1_I4P ; iomsg = 'mpi_insitu_render3d: invalid scene dimensions' ; return
   endif
   if (local_scene%ssaa) then
      rw = 2_I4P * w ; rh = 2_I4P * h
   else
      rw = w ; rh = h
   endif

   ! 1. Local opaque rasterization (also calls camera%compute_basis)
   call local_scene%render_opaque(rw, rh, lrgb, lzbuf)

   ! 2. Sort-last O(log P) binary-tree Z-buffer opaque compositing onto rank 0
   if (bridge%nprocs > 1) then
      allocate(rzbuf(rw, rh), rrgb(3, rw, rh))
      step_p = 1
      do while (step_p < bridge%nprocs)
         if (mod(bridge%rank, 2 * step_p) == 0) then
            peer = bridge%rank + step_p
            if (peer < bridge%nprocs) then
               call MPI_Recv(rzbuf, int(rw * rh),     MPI_REAL, peer, 101, bridge%comm, MPI_STATUS_IGNORE, mpi_err)
               call MPI_Recv(rrgb,  int(3 * rw * rh), MPI_REAL, peer, 102, bridge%comm, MPI_STATUS_IGNORE, mpi_err)
               !$omp parallel do default(none) shared(rw, rh, lzbuf, lrgb, rzbuf, rrgb) private(px, py) schedule(static)
               do py = 1_I4P, rh
                  do px = 1_I4P, rw
                     if (rzbuf(px, py) < lzbuf(px, py)) then
                        lzbuf(px, py)  = rzbuf(px, py)
                        lrgb(:, px, py) = rrgb(:, px, py)
                     endif
                  enddo
               enddo
               !$omp end parallel do
            endif
         else
            peer = bridge%rank - step_p
            call MPI_Send(lzbuf, int(rw * rh),     MPI_REAL, peer, 101, bridge%comm, mpi_err)
            call MPI_Send(lrgb,  int(3 * rw * rh), MPI_REAL, peer, 102, bridge%comm, mpi_err)
            exit
         endif
         step_p = step_p * 2
      enddo
      deallocate(rzbuf, rrgb)
   endif

   ! 3. General sort-last 3D volume raycasting: fast disjoint binary-tree merge OR overlapping/AMR Beer-Lambert slabs
   has_vol = 0
   if (allocated(local_scene%volumes)) then
      do iv = 1_I4P, local_scene%n_volumes
         if (local_scene%volumes(iv)%active) then ; has_vol = 1 ; exit ; endif
      enddo
   endif
   call MPI_Allreduce(has_vol, any_vol, 1, MPI_INTEGER, MPI_MAX, bridge%comm, mpi_err)
   if (any_vol > 0) then
      ! Broadcast global opaque Z-buffer so every rank clips its volume rays against all ranks' opaque geometry
      call MPI_Bcast(lzbuf, int(rw * rh), MPI_REAL, 0, bridge%comm, mpi_err)

      cpos = real(local_scene%camera%position, R4P)
      cr = real(local_scene%camera%right, R4P)
      cu = real(local_scene%camera%cam_up, R4P)
      cf = real(local_scene%camera%forward, R4P)
      zn = real(local_scene%camera%eff_near, R4P)
      is_ortho = local_scene%camera%orthographic
      hw = 0.5_R4P * real(rw, R4P) ; hh = 0.5_R4P * real(rh, R4P)
      inv_fy = real(tan(0.5_R8P * min(max(local_scene%camera%fov_deg, 1.0_R8P), 170.0_R8P) * PI_R8 / 180.0_R8P) / &
                    (0.5_R8P * real(rh, R8P)), R4P)
      inv_so = real(max(local_scene%camera%eff_ortho, 1.0e-12_R8P) / (0.5_R8P * real(rh, R8P)), R4P)
      if (local_scene%custom_light) then
         lkey_w = local_scene%custom_light_dir / &
                  max(sqrt(sum(local_scene%custom_light_dir * local_scene%custom_light_dir)), 1.0e-20_R4P)
      else
         lkey_w = 0.42_R4P * cr + 0.55_R4P * cu - 0.72_R4P * cf
         lkey_w = lkey_w / max(sqrt(sum(lkey_w * lkey_w)), 1.0e-20_R4P)
      endif
      cut_a1 = 2_I4P ; cut_a2 = 3_I4P ; cam_az = [1.0_R4P, 0.0_R4P] ; cos_cut = 1.0_R4P
      if (has_vol > 0 .and. local_scene%n_volumes == 1_I4P) then
         select case (local_scene%volumes(1)%cutaway_axis)
         case (1_I4P) ; cut_a1 = 2_I4P ; cut_a2 = 3_I4P
         case (2_I4P) ; cut_a1 = 1_I4P ; cut_a2 = 3_I4P
         case default ; cut_a1 = 1_I4P ; cut_a2 = 2_I4P
         endselect
         cam_az = [cpos(cut_a1), cpos(cut_a2)]
         r_uv = sqrt(cam_az(1) * cam_az(1) + cam_az(2) * cam_az(2))
         if (r_uv > 1.0e-12_R4P) then ; cam_az = cam_az / r_uv ; else ; cam_az = [1.0_R4P, 0.0_R4P] ; endif
         cos_cut = real(cos(0.5_R8P * real(local_scene%volumes(1)%cutaway_angle, R8P) * PI_R8 / 180.0_R8P), R4P)
      endif

      ! Compute local volume AABB, view-depth span [z_min_r, z_max_r], and AMR level
      my_level = 0_I4P
      if (has_vol > 0) then
         lbmin = huge(1.0_R8P) ; lbmax = -huge(1.0_R8P)
         do iv = 1_I4P, local_scene%n_volumes
            if (local_scene%volumes(iv)%active) then
               lbmin = min(lbmin, real(local_scene%volumes(iv)%lo, R8P))
               lbmax = max(lbmax, real(local_scene%volumes(iv)%hi, R8P))
               my_level = max(my_level, local_scene%volumes(iv)%amr_level)
            endif
         enddo
         vctr = 0.5_R8P * (lbmin + lbmax)
         my_depth = dot_product(vctr - local_scene%camera%position, local_scene%camera%forward)
         z_min_r = huge(1.0_R8P) ; z_max_r = -huge(1.0_R8P)
         do ck = 0, 1
            do cj = 0, 1
               do ci = 0, 1
                  cor(1) = merge(lbmax(1), lbmin(1), ci == 1)
                  cor(2) = merge(lbmax(2), lbmin(2), cj == 1)
                  cor(3) = merge(lbmax(3), lbmin(3), ck == 1)
                  z_cor = dot_product(cor - local_scene%camera%position, local_scene%camera%forward)
                  z_min_r = min(z_min_r, z_cor)
                  z_max_r = max(z_max_r, z_cor)
               enddo
            enddo
         enddo
         z_min_r = max(z_min_r, real(zn, R8P))
      else
         lbmin = 0.0_R8P ; lbmax = 0.0_R8P
         my_depth = huge(1.0_R8P)
         z_min_r = huge(1.0_R8P) ; z_max_r = -huge(1.0_R8P)
      endif

      my_meta(1:3) = lbmin ; my_meta(4:6) = lbmax
      my_meta(7)   = z_min_r ; my_meta(8) = z_max_r
      my_meta(9)   = real(my_level, R8P) ; my_meta(10) = real(has_vol, R8P)
      allocate(all_meta(10, 0:bridge%nprocs - 1))
      call MPI_Allgather(my_meta, 10, MPI_DOUBLE_PRECISION, all_meta, 10, MPI_DOUBLE_PRECISION, bridge%comm, mpi_err)

      ! Build AMR fine-box exclusion list (higher-level intersecting ranks mask coarser ranks)
      n_excl = 0_I4P
      max_level = 0_I4P
      do r = 0, bridge%nprocs - 1
         if (all_meta(10, r) > 0.5_R8P) max_level = max(max_level, nint(all_meta(9, r), I4P))
      enddo
      if (has_vol > 0 .and. max_level > my_level) then
         do r = 0, bridge%nprocs - 1
            if (r == bridge%rank .or. all_meta(10, r) < 0.5_R8P) cycle
            if (nint(all_meta(9, r), I4P) > my_level) then
               ov_boxes = (all_meta(1, r) < lbmax(1) .and. all_meta(4, r) > lbmin(1)) .and. &
                          (all_meta(2, r) < lbmax(2) .and. all_meta(5, r) > lbmin(2)) .and. &
                          (all_meta(3, r) < lbmax(3) .and. all_meta(6, r) > lbmin(3))
               if (ov_boxes) n_excl = n_excl + 1_I4P
            endif
         enddo
         if (n_excl > 0_I4P) then
            allocate(excl_lo(3, n_excl), excl_hi(3, n_excl))
            ie = 0_I4P
            do r = 0, bridge%nprocs - 1
               if (r == bridge%rank .or. all_meta(10, r) < 0.5_R8P) cycle
               if (nint(all_meta(9, r), I4P) > my_level) then
                  ov_boxes = (all_meta(1, r) < lbmax(1) .and. all_meta(4, r) > lbmin(1)) .and. &
                             (all_meta(2, r) < lbmax(2) .and. all_meta(5, r) > lbmin(2)) .and. &
                             (all_meta(3, r) < lbmax(3) .and. all_meta(6, r) > lbmin(3))
                  if (ov_boxes) then
                     ie = ie + 1_I4P
                     excl_lo(:, ie) = real(all_meta(1:3, r), R4P)
                     excl_hi(:, ie) = real(all_meta(4:6, r), R4P)
                  endif
               endif
            enddo
         endif
      endif

      ! Detect view-depth interval overlap across active ranks
      za = huge(1.0_R8P) ; zb = -huge(1.0_R8P)
      do r = 0, bridge%nprocs - 1
         if (all_meta(10, r) > 0.5_R8P .and. all_meta(8, r) > all_meta(7, r)) then
            za = min(za, all_meta(7, r)) ; zb = max(zb, all_meta(8, r))
         endif
      enddo
      z_diag = max(zb - za, 1.0e-6_R8P)
      z_eps = 1.0e-5_R8P * z_diag
      has_overlap = .false.
      if (bridge%nprocs > 1) then
         do r = 0, bridge%nprocs - 2
            if (all_meta(10, r) < 0.5_R8P) cycle
            do r2 = r + 1, bridge%nprocs - 1
               if (all_meta(10, r2) < 0.5_R8P) cycle
               if (min(all_meta(8, r), all_meta(8, r2)) > max(all_meta(7, r), all_meta(7, r2)) + z_eps) then
                  has_overlap = .true. ; exit
               endif
            enddo
            if (has_overlap) exit
         enddo
      endif

      allocate(vrgba(4, rw, rh))
      vrgba = 0.0_R4P

      if (.not. has_overlap .and. max_level == 0_I4P) then
         ! Fast path: depth-separable rank sub-volumes -> single-pass raycast + O(log P) binary-tree Porter-Duff merge
         if (has_vol > 0) then
            !$omp parallel do default(none) &
            !$omp shared(rw, rh, local_scene, lzbuf, vrgba, cpos, cr, cu, cf, zn, hw, hh, inv_fy, inv_so, is_ortho, &
            !$omp        lkey_w, cam_az, cos_cut, cut_a1, cut_a2) &
            !$omp private(px, py, sx, sy, ro, rd, cos_th, t_op, acc_r, acc_g, acc_b, acc_a) schedule(dynamic, 1)
            do py = 1_I4P, rh
               sy = hh - (real(py, R4P) - 0.5_R4P)
               do px = 1_I4P, rw
                  sx = (real(px, R4P) - 0.5_R4P) - hw
                  if (is_ortho) then
                     ro = cpos + (sx * inv_so) * cr + (sy * inv_so) * cu
                     rd = cf ; cos_th = 1.0_R4P
                  else
                     ro = cpos
                     rd = (sx * inv_fy) * cr + (sy * inv_fy) * cu + cf
                     cos_th = 1.0_R4P / sqrt(rd(1) * rd(1) + rd(2) * rd(2) + rd(3) * rd(3))
                     rd = rd * cos_th
                  endif
                  if (lzbuf(px, py) < Z_INF * 0.5_R4P) then
                     t_op = lzbuf(px, py) / cos_th
                  else
                     t_op = Z_INF
                  endif
                  acc_r = 0.0_R4P ; acc_g = 0.0_R4P ; acc_b = 0.0_R4P ; acc_a = 0.0_R4P
                  if (local_scene%n_volumes == 1_I4P) then
                     call raycast_volume_ray(local_scene%volumes(1), ro, rd, px, py, zn, t_op, lkey_w, cam_az, cos_cut, &
                                             cut_a1, cut_a2, acc_r, acc_g, acc_b, acc_a)
                  else
                     call raycast_multivolume_ray(local_scene%volumes, local_scene%n_volumes, ro, rd, px, py, zn, t_op, &
                                                  lkey_w, cpos, acc_r, acc_g, acc_b, acc_a)
                  endif
                  vrgba(1, px, py) = acc_r ; vrgba(2, px, py) = acc_g
                  vrgba(3, px, py) = acc_b ; vrgba(4, px, py) = acc_a
               enddo
            enddo
            !$omp end parallel do
         endif

         allocate(depths(0:bridge%nprocs - 1), order(0:bridge%nprocs - 1))
         call MPI_Allgather(my_depth, 1, MPI_DOUBLE_PRECISION, depths, 1, MPI_DOUBLE_PRECISION, bridge%comm, mpi_err)
         do r = 0, bridge%nprocs - 1
            order(r) = r
         enddo
         do r = 1, bridge%nprocs - 1
            tmp_i = order(r)
            k = r - 1
            do while (k >= 0)
               if (depths(order(k)) > depths(tmp_i) .or. &
                   (depths(order(k)) == depths(tmp_i) .and. order(k) > tmp_i)) then
                  order(k + 1) = order(k)
                  k = k - 1
               else
                  exit
               endif
            enddo
            order(k + 1) = tmp_i
         enddo
         my_pos = 0
         do r = 0, bridge%nprocs - 1
            if (order(r) == bridge%rank) then ; my_pos = r ; exit ; endif
         enddo

         if (bridge%nprocs > 1) then
            allocate(rvrgba(4, rw, rh))
            step_p = 1
            do while (step_p < bridge%nprocs)
               if (mod(my_pos, 2 * step_p) == 0) then
                  if (my_pos + step_p < bridge%nprocs) then
                     peer = order(my_pos + step_p)
                     call MPI_Recv(rvrgba, int(4 * rw * rh), MPI_REAL, peer, 201, bridge%comm, MPI_STATUS_IGNORE, mpi_err)
                     !$omp parallel do default(none) shared(rw, rh, vrgba, rvrgba) private(px, py, one_ma) schedule(static)
                     do py = 1_I4P, rh
                        do px = 1_I4P, rw
                           one_ma = 1.0_R4P - vrgba(4, px, py)
                           vrgba(1, px, py) = vrgba(1, px, py) + one_ma * rvrgba(1, px, py)
                           vrgba(2, px, py) = vrgba(2, px, py) + one_ma * rvrgba(2, px, py)
                           vrgba(3, px, py) = vrgba(3, px, py) + one_ma * rvrgba(3, px, py)
                           vrgba(4, px, py) = vrgba(4, px, py) + one_ma * rvrgba(4, px, py)
                        enddo
                     enddo
                     !$omp end parallel do
                  endif
               else
                  peer = order(my_pos - step_p)
                  call MPI_Send(vrgba, int(4 * rw * rh), MPI_REAL, peer, 201, bridge%comm, mpi_err)
                  exit
               endif
               step_p = step_p * 2
            enddo
            deallocate(rvrgba)

            front_rank = order(0)
            if (front_rank /= 0) then
               if (bridge%rank == front_rank) then
                  call MPI_Send(vrgba, int(4 * rw * rh), MPI_REAL, 0, 202, bridge%comm, mpi_err)
               elseif (bridge%is_root()) then
                  call MPI_Recv(vrgba, int(4 * rw * rh), MPI_REAL, front_rank, 202, bridge%comm, MPI_STATUS_IGNORE, mpi_err)
               endif
            endif
         endif
         deallocate(depths, order)
      else
         ! General overlapping / nested-AMR path: partition global view-depth span into slabs and combine overlapping
         ! ranks per slab via order-invariant additive Beer-Lambert optical-depth mixing (tau_tot = sum_r tau_r)
         allocate(raw_planes(2_I4P * bridge%nprocs))
         n_planes = 0_I4P
         do r = 0, bridge%nprocs - 1
            if (all_meta(10, r) > 0.5_R8P .and. all_meta(8, r) > all_meta(7, r) + z_eps) then
               n_planes = n_planes + 1_I4P ; raw_planes(n_planes) = all_meta(7, r)
               n_planes = n_planes + 1_I4P ; raw_planes(n_planes) = all_meta(8, r)
            endif
         enddo
         ! Insertion sort planes ascending
         do ip = 2_I4P, n_planes
            tmp_r = raw_planes(ip)
            k = int(ip) - 1
            do while (k >= 1)
               if (raw_planes(k) > tmp_r) then
                  raw_planes(k + 1) = raw_planes(k) ; k = k - 1
               else
                  exit
               endif
            enddo
            raw_planes(k + 1) = tmp_r
         enddo
         ! Deduplicate within z_eps
         allocate(planes(max(n_planes, 1_I4P)))
         k = 0
         do ip = 1_I4P, n_planes
            if (k == 0) then
               k = 1 ; planes(1) = raw_planes(ip)
            elseif (raw_planes(ip) > planes(k) + z_eps) then
               k = k + 1 ; planes(k) = raw_planes(ip)
            endif
         enddo
         n_planes = int(k, I4P)

         ! Count & build final slabs (subdivide intervals where >= 2 ranks overlap in depth)
         n_slabs = 0_I4P
         do ip = 1_I4P, n_planes - 1_I4P
            z_mid = 0.5_R8P * (planes(ip) + planes(ip + 1_I4P))
            n_ov_ranks = 0_I4P
            do r = 0, bridge%nprocs - 1
               if (all_meta(10, r) > 0.5_R8P .and. z_mid > all_meta(7, r) .and. z_mid < all_meta(8, r)) then
                  n_ov_ranks = n_ov_ranks + 1_I4P
               endif
            enddo
            if (n_ov_ranks == 0_I4P) cycle
            n_sub = merge(N_OVERLAP_SUB, 1_I4P, n_ov_ranks >= 2_I4P)
            n_slabs = n_slabs + n_sub
         enddo

         if (n_slabs > 0_I4P) then
            allocate(slab_z0(n_slabs), slab_z1(n_slabs))
            is = 0_I4P
            do ip = 1_I4P, n_planes - 1_I4P
               za = planes(ip) ; zb = planes(ip + 1_I4P)
               z_mid = 0.5_R8P * (za + zb)
               n_ov_ranks = 0_I4P
               do r = 0, bridge%nprocs - 1
                  if (all_meta(10, r) > 0.5_R8P .and. z_mid > all_meta(7, r) .and. z_mid < all_meta(8, r)) then
                     n_ov_ranks = n_ov_ranks + 1_I4P
                  endif
               enddo
               if (n_ov_ranks == 0_I4P) cycle
               n_sub = merge(N_OVERLAP_SUB, 1_I4P, n_ov_ranks >= 2_I4P)
               do jsub = 1_I4P, n_sub
                  is = is + 1_I4P
                  slab_z0(is) = za + (zb - za) * real(jsub - 1_I4P, R8P) / real(n_sub, R8P)
                  slab_z1(is) = za + (zb - za) * real(jsub, R8P) / real(n_sub, R8P)
               enddo
            enddo

            allocate(slab_loc(4, rw, rh))
            if (bridge%is_root()) then
               allocate(slab_sum(4, rw, rh))
            else
               allocate(slab_sum(1, 1, 1))
            endif

            do is = 1_I4P, n_slabs
               za = slab_z0(is) ; zb = slab_z1(is)
               slab_loc = 0.0_R4P
               if (has_vol > 0 .and. z_max_r > za + z_eps .and. z_min_r < zb - z_eps) then
                  !$omp parallel do default(none) &
                  !$omp shared(rw, rh, local_scene, lzbuf, slab_loc, cpos, cr, cu, cf, zn, hw, hh, inv_fy, inv_so, &
                  !$omp        is_ortho, lkey_w, cam_az, cos_cut, cut_a1, cut_a2, za, zb, n_excl, excl_lo, excl_hi) &
                  !$omp private(px, py, sx, sy, ro, rd, cos_th, t_op, t_a, t_b, acc_r, acc_g, acc_b, acc_a, tau_r, w_scale) &
                  !$omp schedule(dynamic, 1)
                  do py = 1_I4P, rh
                     sy = hh - (real(py, R4P) - 0.5_R4P)
                     do px = 1_I4P, rw
                        sx = (real(px, R4P) - 0.5_R4P) - hw
                        if (is_ortho) then
                           ro = cpos + (sx * inv_so) * cr + (sy * inv_so) * cu
                           rd = cf ; cos_th = 1.0_R4P
                        else
                           ro = cpos
                           rd = (sx * inv_fy) * cr + (sy * inv_fy) * cu + cf
                           cos_th = 1.0_R4P / sqrt(rd(1) * rd(1) + rd(2) * rd(2) + rd(3) * rd(3))
                           rd = rd * cos_th
                        endif
                        if (lzbuf(px, py) < Z_INF * 0.5_R4P) then
                           t_op = lzbuf(px, py) / cos_th
                        else
                           t_op = Z_INF
                        endif
                        t_a = max(real(za, R4P), zn) / cos_th
                        t_b = min(real(zb, R4P) / cos_th, t_op)
                        if (t_b <= t_a + 1.0e-6_R4P) cycle
                        acc_r = 0.0_R4P ; acc_g = 0.0_R4P ; acc_b = 0.0_R4P ; acc_a = 0.0_R4P
                        if (local_scene%n_volumes == 1_I4P) then
                           if (n_excl > 0_I4P) then
                              call raycast_volume_ray(local_scene%volumes(1), ro, rd, px, py, t_a, t_b, lkey_w, &
                                                      cam_az, cos_cut, cut_a1, cut_a2, acc_r, acc_g, acc_b, acc_a, &
                                                      exclude_lo=excl_lo, exclude_hi=excl_hi)
                           else
                              call raycast_volume_ray(local_scene%volumes(1), ro, rd, px, py, t_a, t_b, lkey_w, &
                                                      cam_az, cos_cut, cut_a1, cut_a2, acc_r, acc_g, acc_b, acc_a)
                           endif
                        else
                           if (n_excl > 0_I4P) then
                              call raycast_multivolume_ray(local_scene%volumes, local_scene%n_volumes, ro, rd, px, py, &
                                                           t_a, t_b, lkey_w, cpos, acc_r, acc_g, acc_b, acc_a, &
                                                           exclude_lo=excl_lo, exclude_hi=excl_hi)
                           else
                              call raycast_multivolume_ray(local_scene%volumes, local_scene%n_volumes, ro, rd, px, py, &
                                                           t_a, t_b, lkey_w, cpos, acc_r, acc_g, acc_b, acc_a)
                           endif
                        endif
                        if (acc_a > 1.0e-7_R4P) then
                           tau_r = -log(max(1.0_R4P - acc_a, 1.0e-6_R4P))
                           w_scale = tau_r / acc_a
                           slab_loc(1, px, py) = acc_r * w_scale
                           slab_loc(2, px, py) = acc_g * w_scale
                           slab_loc(3, px, py) = acc_b * w_scale
                           slab_loc(4, px, py) = tau_r
                        endif
                     enddo
                  enddo
                  !$omp end parallel do
               endif

               if (bridge%nprocs > 1) then
                  call MPI_Reduce(slab_loc, slab_sum, int(4 * rw * rh), MPI_REAL, MPI_SUM, 0, bridge%comm, mpi_err)
               else
                  slab_sum = slab_loc
               endif

               if (bridge%is_root()) then
                  !$omp parallel do default(none) shared(rw, rh, vrgba, slab_sum) &
                  !$omp private(px, py, tau_tot, a_slab, c_scale, one_ma) schedule(static)
                  do py = 1_I4P, rh
                     do px = 1_I4P, rw
                        tau_tot = slab_sum(4, px, py)
                        if (tau_tot > 1.0e-7_R4P .and. vrgba(4, px, py) < 0.995_R4P) then
                           a_slab = 1.0_R4P - exp(-tau_tot)
                           c_scale = a_slab / tau_tot
                           one_ma = 1.0_R4P - vrgba(4, px, py)
                           vrgba(1, px, py) = vrgba(1, px, py) + one_ma * slab_sum(1, px, py) * c_scale
                           vrgba(2, px, py) = vrgba(2, px, py) + one_ma * slab_sum(2, px, py) * c_scale
                           vrgba(3, px, py) = vrgba(3, px, py) + one_ma * slab_sum(3, px, py) * c_scale
                           vrgba(4, px, py) = vrgba(4, px, py) + one_ma * a_slab
                        endif
                     enddo
                  enddo
                  !$omp end parallel do
               endif
            enddo
            deallocate(slab_z0, slab_z1, slab_loc, slab_sum)
         endif
         deallocate(raw_planes, planes)
      endif

      ! Composite global volume over global opaque image on rank 0
      if (bridge%is_root()) then
         !$omp parallel do default(none) shared(rw, rh, lrgb, vrgba) private(px, py, one_ma) schedule(static)
         do py = 1_I4P, rh
            do px = 1_I4P, rw
               if (vrgba(4, px, py) > 0.0_R4P) then
                  one_ma = 1.0_R4P - vrgba(4, px, py)
                  lrgb(1, px, py) = min(1.0_R4P, max(0.0_R4P, vrgba(1, px, py) + one_ma * lrgb(1, px, py)))
                  lrgb(2, px, py) = min(1.0_R4P, max(0.0_R4P, vrgba(2, px, py) + one_ma * lrgb(2, px, py)))
                  lrgb(3, px, py) = min(1.0_R4P, max(0.0_R4P, vrgba(3, px, py) + one_ma * lrgb(3, px, py)))
               endif
            enddo
         enddo
         !$omp end parallel do
      endif
      if (allocated(excl_lo)) deallocate(excl_lo, excl_hi)
      deallocate(vrgba, all_meta)
   endif

   ! 4. Global geometry bounds reduction for 3D annotations (if any enabled)
   if (local_scene%axes_box%active .or. local_scene%triad%active .or. local_scene%scalebar%active) then
      lbmin = huge(1.0_R8P) ; lbmax = -huge(1.0_R8P) ; has_local_bnds = .false.
      do m = 1_I4P, local_scene%n_meshes
         do iv = 1_I4P, local_scene%meshes(m)%n_vertices
            lbmin(1) = min(lbmin(1), real(local_scene%meshes(m)%vertices(1, iv), R8P))
            lbmin(2) = min(lbmin(2), real(local_scene%meshes(m)%vertices(2, iv), R8P))
            lbmin(3) = min(lbmin(3), real(local_scene%meshes(m)%vertices(3, iv), R8P))
            lbmax(1) = max(lbmax(1), real(local_scene%meshes(m)%vertices(1, iv), R8P))
            lbmax(2) = max(lbmax(2), real(local_scene%meshes(m)%vertices(2, iv), R8P))
            lbmax(3) = max(lbmax(3), real(local_scene%meshes(m)%vertices(3, iv), R8P))
            has_local_bnds = .true.
         enddo
      enddo
      if (allocated(local_scene%volumes)) then
         do iv = 1_I4P, local_scene%n_volumes
            if (local_scene%volumes(iv)%active) then
               lbmin = min(lbmin, real(local_scene%volumes(iv)%lo, R8P))
               lbmax = max(lbmax, real(local_scene%volumes(iv)%hi, R8P))
               has_local_bnds = .true.
            endif
         enddo
      endif
      has_bnds_i = merge(1, 0, has_local_bnds)
      call MPI_Reduce(lbmin,      gbmin,      3, MPI_DOUBLE_PRECISION, MPI_MIN, 0, bridge%comm, mpi_err)
      call MPI_Reduce(lbmax,      gbmax,      3, MPI_DOUBLE_PRECISION, MPI_MAX, 0, bridge%comm, mpi_err)
      call MPI_Reduce(has_bnds_i, any_bnds_i, 1, MPI_INTEGER,          MPI_MAX, 0, bridge%comm, mpi_err)
   endif

   ! 5. Quantize final RGBA (with optional 2x2 SSAA downsample) and draw annotations once on rank 0
   if (bridge%is_root()) then
      allocate(rgba_global(4, w, h))
      if (local_scene%ssaa) then
         !$omp parallel do default(none) shared(w, h, lrgb, rgba_global) private(px, py, qx, qy, r_a, g_a, b_a) schedule(static)
         do py = 1_I4P, h
            qy = 2_I4P * py - 1_I4P
            do px = 1_I4P, w
               qx = 2_I4P * px - 1_I4P
               r_a = 0.25_R4P * (lrgb(1, qx, qy) + lrgb(1, qx+1_I4P, qy) + lrgb(1, qx, qy+1_I4P) + lrgb(1, qx+1_I4P, qy+1_I4P))
               g_a = 0.25_R4P * (lrgb(2, qx, qy) + lrgb(2, qx+1_I4P, qy) + lrgb(2, qx, qy+1_I4P) + lrgb(2, qx+1_I4P, qy+1_I4P))
               b_a = 0.25_R4P * (lrgb(3, qx, qy) + lrgb(3, qx+1_I4P, qy) + lrgb(3, qx, qy+1_I4P) + lrgb(3, qx+1_I4P, qy+1_I4P))
               rgba_global(1, px, py) = min(255_I4P, max(0_I4P, nint(255.0_R4P * r_a, I4P)))
               rgba_global(2, px, py) = min(255_I4P, max(0_I4P, nint(255.0_R4P * g_a, I4P)))
               rgba_global(3, px, py) = min(255_I4P, max(0_I4P, nint(255.0_R4P * b_a, I4P)))
               rgba_global(4, px, py) = 255_I4P
            enddo
         enddo
         !$omp end parallel do
      else
         !$omp parallel do default(none) shared(w, h, lrgb, rgba_global) private(px, py) schedule(static)
         do py = 1_I4P, h
            do px = 1_I4P, w
               rgba_global(1, px, py) = min(255_I4P, max(0_I4P, nint(255.0_R4P * lrgb(1, px, py), I4P)))
               rgba_global(2, px, py) = min(255_I4P, max(0_I4P, nint(255.0_R4P * lrgb(2, px, py), I4P)))
               rgba_global(3, px, py) = min(255_I4P, max(0_I4P, nint(255.0_R4P * lrgb(3, px, py), I4P)))
               rgba_global(4, px, py) = 255_I4P
            enddo
         enddo
         !$omp end parallel do
      endif
      if (local_scene%axes_box%active .or. local_scene%triad%active .or. local_scene%scalebar%active .or. &
          local_scene%title_hud%active .or. local_scene%title_hud%ts_active .or. local_scene%n_colorbars > 0_I4P) then
         if (any_bnds_i == 0) then ; gbmin = 0.0_R8P ; gbmax = 1.0_R8P ; endif
         call draw_scene3d_annotations(rgba_global, w, h, local_scene%camera%position, local_scene%camera%focal, &
                                       local_scene%camera%right, local_scene%camera%cam_up, local_scene%camera%forward, &
                                       local_scene%camera%fov_deg, local_scene%camera%orthographic, &
                                       local_scene%camera%eff_ortho, local_scene%camera%eff_near, &
                                       local_scene%background, gbmin, gbmax, local_scene%axes_box, local_scene%triad, &
                                       local_scene%scalebar, title_hud=local_scene%title_hud, &
                                       n_colorbars=local_scene%n_colorbars, colorbars=local_scene%colorbars)
      endif
   else
      allocate(rgba_global(4, 0, 0))
   endif
   endsubroutine mpi_insitu_render3d

   subroutine mpi_insitu_step_3d(bridge, step, local_scene, prefix, rendered, iostat, iomsg, out_dir)
   !< Solver time-loop cadence helper: early-returns on non-trigger steps, otherwise composites `local_scene` via
   !< `mpi_insitu_render3d` and saves `<out_dir>/<prefix>_<step:06d>.png` from rank 0 (zero checkpoint files written).
   type(insitu_bridge_object),    intent(in)           :: bridge
   integer(I8P),                  intent(in)           :: step
   type(scene3d_object),          intent(inout)        :: local_scene
   character(len=*),              intent(in)           :: prefix
   logical,                       intent(out)          :: rendered
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   character(len=*),              intent(in), optional :: out_dir

   integer(I4P), allocatable :: rgba(:,:,:)
   character(len=512)        :: fname
   integer                   :: mpi_err, lstat, gstat

   rendered = .false. ; iostat = 0_I4P ; iomsg = ''
   if (.not. bridge%should_trigger(step)) return
   call mpi_insitu_render3d(bridge, local_scene, rgba, iostat, iomsg)
   if (iostat /= 0_I4P) return
   if (bridge%is_root()) then
      if (present(out_dir)) then
         if (len_trim(out_dir) > 0) then
            write(fname, '(A,A,A,A,I6.6,A)') trim(out_dir), '/', trim(prefix), '_', int(step, I4P), '.png'
         else
            write(fname, '(A,A,I6.6,A)') trim(prefix), '_', int(step, I4P), '.png'
         endif
      else
         write(fname, '(A,A,I6.6,A)') trim(prefix), '_', int(step, I4P), '.png'
      endif
      call png_write(trim(fname), rgba, iostat=iostat, iomsg=iomsg)
   endif
   lstat = int(iostat)
   call MPI_Bcast(lstat, 1, MPI_INTEGER, 0, bridge%comm, mpi_err)
   if (lstat /= 0) then ; iostat = int(lstat, I4P) ; return ; endif
   rendered = .true.
   endsubroutine mpi_insitu_step_3d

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
