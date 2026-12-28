!< foresight_io_vtk, VTK XML and VTKHDF readers and writers for foresight's `mesh_object` via VTKFortran.
module foresight_io_vtk
!< foresight_io_vtk, VTK XML and VTKHDF readers and writers for foresight's `mesh_object` via VTKFortran.
!<
!< Bridges `foresight_mesh`'s `mesh_object` with VTKFortran's pure-Fortran XML (`FoXy`) and VTKHDF (`HDFor`)
!< readers and writers:
!<
!< - **Readers (`read_vtk`)**: `.vti` (ImageData -> uniform), `.vtr` (RectilinearGrid -> rectilinear), `.vts`
!<   (StructuredGrid -> curvilinear), `.pvti`/`.pvtr`/`.pvts` (parallel VTK XML), `.vtm`/`.vthb` (MultiBlockDataSet /
!<   XML OverlappingAMR), `.pvd`/`.series` (time series), and `.vtkhdf` (ImageData, RectilinearGrid, StructuredGrid,
!<   OverlappingAMR, HyperTreeGrid, MultiBlockDataSet, PartitionedDataSetCollection, and time series).
!< - **Writers (`write_vtk`, `write_pvd`)**: `.vti`, `.vtr`, `.vts`, `.vtm`, `.vtkhdf` (single-block grids, multi-level
!<   OverlappingAMR, or MultiBlockDataSet), and `.pvd`/`.series` collections.
!<
!< Cell-centered scalar and multi-component arrays are loaded verbatim (`name`, or `name_1`..`name_c` for components).
!< When a dataset holds only point-centered arrays, corner values are averaged onto cell centers so every VTK grid can
!< be visualized directly.
use, intrinsic :: ieee_arithmetic, only : ieee_is_nan, ieee_quiet_nan, ieee_value
use foresight_format, only : int_str
use foresight_mesh, only : BLOCK_CURVILINEAR, BLOCK_RECTILINEAR, BLOCK_UNIFORM, MESH_NAME_LEN, mesh_block, mesh_object
use foresight_unstructured, only : unstructured_mesh_object
use hdfor, only : hdf5_error, hdf5_file
use penf, only : I1P, I4P, I8P, R8P
use vtk_fortran, only : pvd_file, pvtk_file, vtk_file, vtm_file

implicit none
private
public :: is_unstructured_vtk
public :: is_vtk_file
public :: read_vtk
public :: read_vtk_unstructured
public :: write_pvd
public :: write_pvtu_unstructured
public :: write_vtk
public :: write_vtk_unstructured
public :: write_vtk_unstructured_series

contains
   pure function is_vtk_file(file) result(yes)
   !< Return `.true.` when `file` carries a recognized VTK XML or VTKHDF extension (case-insensitive).
   character(len=*), intent(in)  :: file !< File path.
   logical                       :: yes  !< Recognized VTK file.
   character(len=:), allocatable :: ext  !< Lower-case extension.

   ext = lower_ext(file)
   select case (ext)
   case ('.vti', '.vtr', '.vts', '.vtu', '.pvti', '.pvtr', '.pvts', '.pvtu', '.vtm', '.vthb', '.pvd', '.series', '.vtkhdf')
      yes = .true.
   case default
      yes = .false.
   endselect
   endfunction is_vtk_file

   recursive function is_unstructured_vtk(file) result(yes)
   !< Return `.true.` when `file` is a VTK XML `.vtu`/`.pvtu` or a `.vtkhdf`/`.pvd`/`.vtm` whose dataset topology
   !< is `UnstructuredGrid`.
   character(len=*), intent(in)  :: file     !< File path.
   logical                       :: yes      !< True for unstructured VTK datasets.
   character(len=:), allocatable :: ext, topology, dfiles(:), kinds(:), names(:), efiles(:) !< Metadata.
   real(R8P),        allocatable :: times(:) !< PVD times.
   type(vtk_file)                :: vtk      !< Reader.
   type(pvd_file)                :: pvd      !< PVD reader.
   type(vtm_file)                :: vtm      !< VTM reader.
   integer(I4P)                  :: err, k   !< Status, counter.
   logical                       :: exists   !< File exists.

   yes = .false.
   ext = lower_ext(file)
   select case (ext)
   case ('.vtu', '.pvtu')
      yes = .true.
      return
   case ('.vti', '.vtr', '.vts', '.pvti', '.pvtr', '.pvts', '.vthb')
      yes = .false.
      return
   case ('.pvd', '.series')
      inquire(file=trim(file), exist=exists)
      if (.not. exists) return
      err = pvd%initialize(filename=trim(file), action='read')
      if (err /= 0_I4P) return
      err = pvd%get_datasets(timestep=times, file=dfiles)
      err = pvd%finalize()
      if (allocated(dfiles)) then
         if (size(dfiles) > 0) yes = is_unstructured_vtk(resolve_relative(trim(file), trim(dfiles(1))))
      endif
   case ('.vtm')
      inquire(file=trim(file), exist=exists)
      if (.not. exists) return
      err = vtm%initialize(filename=trim(file), action='read')
      if (err /= 0_I4P) return
      err = vtm%get_entries(kind=kinds, name=names, file=efiles)
      err = vtm%finalize()
      if (allocated(kinds) .and. allocated(efiles)) then
         do k = 1_I4P, size(kinds, kind=I4P)
            if (trim(kinds(k)) == 'dataset' .and. len_trim(efiles(k)) > 0) then
               yes = is_unstructured_vtk(resolve_relative(trim(file), trim(efiles(k))))
               return
            endif
         enddo
      endif
   case ('.vtkhdf')
      inquire(file=trim(file), exist=exists)
      if (.not. exists) return
      err = vtk%initialize(filename=trim(file), action='read')
      if (err == 0_I4P) then
         err = vtk%xml_reader%get_info(mesh_topology=topology)
         if (err == 0_I4P .and. allocated(topology)) yes = (trim(topology) == 'UnstructuredGrid')
         err = vtk%finalize()
         return
      endif
      ! Could be a VTKHDF MultiBlockDataSet containing UnstructuredGrid datasets
      err = vtm%initialize(filename=trim(file), action='read')
      if (err /= 0_I4P) return
      err = vtm%get_entries(kind=kinds, name=names, file=efiles)
      err = vtm%finalize()
      if (allocated(kinds) .and. allocated(efiles)) then
         do k = 1_I4P, size(kinds, kind=I4P)
            if (trim(kinds(k)) == 'dataset' .and. len_trim(efiles(k)) > 0) then
               err = vtk%initialize(filename=trim(file), action='read', dataset=trim(efiles(k)))
               if (err == 0_I4P) then
                  err = vtk%xml_reader%get_info(mesh_topology=topology)
                  if (err == 0_I4P .and. allocated(topology)) yes = (trim(topology) == 'UnstructuredGrid')
                  err = vtk%finalize()
               endif
               return
            endif
         enddo
      endif
   endselect
   endfunction is_unstructured_vtk

   recursive subroutine read_vtk(file, mesh, iostat, iomsg, step, ghosts, null_axis, dataset)
   !< Read any supported VTK XML or VTKHDF file into `mesh`.
   !< For time series (`.pvd`, `.series`, VTKHDF Steps), `step` selects a 1-based step (<= 0 or absent: last step).
   character(len=*),              intent(in)           :: file         !< Input file path.
   type(mesh_object),             intent(inout)        :: mesh         !< Output mesh.
   integer(I4P),                  intent(out)          :: iostat       !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg        !< Error message.
   integer(I4P),                  intent(in), optional :: step         !< 1-based time step (<=0: last).
   integer(I4P),                  intent(in), optional :: ghosts(2,3)  !< Optional ghost layers.
   logical,                       intent(in), optional :: null_axis(3) !< Optional null axes override.
   character(len=*),              intent(in), optional :: dataset      !< Dataset path inside VTKHDF composite.
   character(len=:), allocatable                       :: ext          !< Lower-case extension.
   logical                                             :: exists       !< File exists.

   iostat = 0_I4P
   iomsg = ''
   inquire(file=trim(file), exist=exists)
   if (.not. exists) then
      call fail(trim(file)//': no such file', iostat, iomsg)
      return
   endif
   ext = lower_ext(file)
   select case (ext)
   case ('.pvd', '.series')
      call read_pvd_collection(trim(file), mesh, iostat, iomsg, step=step, ghosts=ghosts, null_axis=null_axis)
   case ('.vtm', '.vthb')
      call read_vtm_composite(trim(file), mesh, iostat, iomsg, step=step, ghosts=ghosts, null_axis=null_axis)
   case ('.pvti', '.pvtr', '.pvts')
      call read_pvtk_pieces(trim(file), mesh, iostat, iomsg, ghosts=ghosts, null_axis=null_axis)
   case ('.vti', '.vtr', '.vts', '.vtkhdf')
      call read_single_vtk(trim(file), mesh, iostat, iomsg, step=step, ghosts=ghosts, null_axis=null_axis, dataset=dataset)
   case default
      call fail(trim(file)//': unsupported VTK extension "'//ext//'"', iostat, iomsg)
   endselect
   endsubroutine read_vtk

   subroutine write_vtk(file, mesh, iostat, iomsg, format)
   !< Write `mesh` to a VTK XML (`.vti`, `.vtr`, `.vts`, `.vtm`) or VTKHDF (`.vtkhdf`) file.
   character(len=*),              intent(in)           :: file   !< Output file path.
   type(mesh_object),             intent(in)           :: mesh   !< Mesh to write.
   integer(I4P),                  intent(out)          :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg  !< Error message.
   character(len=*),              intent(in), optional :: format !< XML encoding: 'binary' (default), 'ascii', 'raw'.
   character(len=:), allocatable                       :: ext    !< Lower-case extension.
   character(len=:), allocatable                       :: fmt    !< Encoding format.
   integer(I4P)                                        :: nb     !< Block count.

   iostat = 0_I4P
   iomsg = ''
   if (.not. allocated(mesh%blocks)) then
      call fail('write_vtk: mesh has no blocks', iostat, iomsg)
      return
   endif
   nb = size(mesh%blocks, kind=I4P)
   if (nb < 1_I4P) then
      call fail('write_vtk: mesh has no blocks', iostat, iomsg)
      return
   endif
   fmt = 'binary'
   if (present(format)) then
      if (len_trim(format) > 0) fmt = trim(adjustl(format))
   endif
   ext = lower_ext(file)
   select case (ext)
   case ('.vti', '.vtr', '.vts')
      if (nb /= 1_I4P) then
         call fail(trim(file)//': single-block format requires 1 block (use .vtm or .vtkhdf for multi-block)', iostat, iomsg)
         return
      endif
      call write_single_block_file(trim(file), mesh, 1_I4P, fmt, iostat, iomsg)
   case ('.vtm')
      call write_vtm_mesh(trim(file), mesh, fmt, iostat, iomsg)
   case ('.vtkhdf')
      call write_vtkhdf_mesh(trim(file), mesh, iostat, iomsg)
   case default
      call fail(trim(file)//': unsupported VTK output extension "'//ext//'"', iostat, iomsg)
   endselect
   endsubroutine write_vtk

   subroutine write_pvd(file, times, files, iostat, iomsg)
   !< Write a `.pvd` or `.series` time-series collection referencing `files(1:n)` at `times(1:n)`.
   character(len=*),              intent(in)  :: file     !< Output `.pvd` or `.series` path.
   real(R8P),                     intent(in)  :: times(:) !< Time value per entry.
   character(len=*),              intent(in)  :: files(:) !< Dataset path per entry.
   integer(I4P),                  intent(out) :: iostat   !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg    !< Error message.
   type(pvd_file)                             :: pvd      !< PVD writer.
   integer(I4P)                               :: err, k   !< Error, counter.

   iostat = 0_I4P
   iomsg = ''
   if (size(times) /= size(files) .or. size(times) == 0) then
      call fail('write_pvd: times and files must have the same positive length', iostat, iomsg)
      return
   endif
   err = pvd%initialize(filename=trim(file))
   if (err /= 0_I4P) then
      call fail(trim(file)//': cannot create PVD file', iostat, iomsg)
      return
   endif
   do k = 1_I4P, size(times, kind=I4P)
      err = pvd%write_dataset(timestep=times(k), filename=trim(files(k)))
      if (err /= 0_I4P) then
         err = pvd%finalize()
         call fail(trim(file)//': failed writing PVD entry '//int_str(int(k, I8P)), iostat, iomsg)
         return
      endif
   enddo
   err = pvd%finalize()
   if (err /= 0_I4P) call fail(trim(file)//': failed finalizing PVD file', iostat, iomsg)
   endsubroutine write_pvd

   !--- Readers ---------------------------------------------------------------------------------------------------------

   recursive subroutine read_pvd_collection(file, mesh, iostat, iomsg, step, ghosts, null_axis)
   !< Read one time step from a `.pvd` or `.series` collection.
   character(len=*),              intent(in)           :: file         !< Collection path.
   type(mesh_object),             intent(inout)        :: mesh         !< Output mesh.
   integer(I4P),                  intent(out)          :: iostat       !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg        !< Error message.
   integer(I4P),                  intent(in), optional :: step         !< 1-based step (<=0 or absent: last).
   integer(I4P),                  intent(in), optional :: ghosts(2,3)  !< Optional ghosts.
   logical,                       intent(in), optional :: null_axis(3) !< Optional null_axis.
   type(pvd_file)                                      :: pvd          !< Reader.
   real(R8P),                     allocatable          :: times(:)     !< Timesteps.
   character(len=:),              allocatable          :: dfiles(:)    !< Dataset paths.
   integer(I4P)                                        :: err, idx, n  !< Status, selected index, count.
   character(len=:),              allocatable          :: target       !< Resolved path.

   iostat = 0_I4P
   iomsg = ''
   err = pvd%initialize(filename=file, action='read')
   if (err /= 0_I4P) then
      call fail(file//': cannot read VTK collection', iostat, iomsg)
      return
   endif
   err = pvd%get_datasets(timestep=times, file=dfiles)
   if (err /= 0_I4P .or. .not. allocated(dfiles)) then
      err = pvd%finalize()
      call fail(file//': collection has no datasets', iostat, iomsg)
      return
   endif
   n = size(dfiles, kind=I4P)
   if (n < 1_I4P) then
      err = pvd%finalize()
      call fail(file//': collection is empty', iostat, iomsg)
      return
   endif
   idx = n
   if (present(step)) then
      if (step > 0_I4P) idx = step
   endif
   if (idx < 1_I4P .or. idx > n) then
      err = pvd%finalize()
      call fail(file//': step '//int_str(int(idx, I8P))//' out of range 1..'//int_str(int(n, I8P)), iostat, iomsg)
      return
   endif
   target = resolve_relative(file, trim(dfiles(idx)))
   err = pvd%finalize()
   call read_vtk(target, mesh, iostat, iomsg, ghosts=ghosts, null_axis=null_axis)
   if (iostat /= 0_I4P) return
   mesh%time = times(idx)
   mesh%iteration = int(idx, I8P)
   endsubroutine read_pvd_collection

   recursive subroutine read_vtm_composite(file, mesh, iostat, iomsg, step, ghosts, null_axis)
   !< Read a `.vtm`, `.vthb`, or VTKHDF composite (`MultiBlockDataSet`/`PartitionedDataSetCollection`) into `mesh`.
   character(len=*),              intent(in)           :: file         !< Composite file path.
   type(mesh_object),             intent(inout)        :: mesh         !< Output mesh.
   integer(I4P),                  intent(out)          :: iostat       !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg        !< Error message.
   integer(I4P),                  intent(in), optional :: step         !< 1-based step for VTKHDF time series.
   integer(I4P),                  intent(in), optional :: ghosts(2,3)  !< Optional ghosts.
   logical,                       intent(in), optional :: null_axis(3) !< Optional null_axis.
   type(vtm_file)                                      :: vtm          !< Composite reader.
   character(len=:),              allocatable          :: kinds(:), names(:), efiles(:) !< Entries.
   type(mesh_object),             allocatable          :: parts(:)     !< Sub-meshes.
   integer(I4P)                                        :: err, ne, np, k !< Counters.
   logical                                             :: is_hdf       !< Reading VTKHDF composite.
   character(len=:),              allocatable          :: sub_path     !< Sub-file path.

   iostat = 0_I4P
   iomsg = ''
   is_hdf = lower_ext(file) == '.vtkhdf'
   err = vtm%initialize(filename=file, action='read')
   if (err /= 0_I4P) then
      call fail(file//': cannot read VTK composite file', iostat, iomsg)
      return
   endif
   err = vtm%get_entries(kind=kinds, name=names, file=efiles)
   if (err /= 0_I4P .or. .not. allocated(kinds)) then
      err = vtm%finalize()
      call fail(file//': composite has no entries', iostat, iomsg)
      return
   endif
   ne = size(kinds, kind=I4P)
   np = 0_I4P
   do k = 1_I4P, ne
      if (trim(kinds(k)) == 'dataset' .and. len_trim(efiles(k)) > 0) np = np + 1_I4P
   enddo
   if (np == 0_I4P) then
      err = vtm%finalize()
      call fail(file//': composite has no dataset files', iostat, iomsg)
      return
   endif
   allocate(parts(np))
   np = 0_I4P
   do k = 1_I4P, ne
      if (trim(kinds(k)) /= 'dataset' .or. len_trim(efiles(k)) == 0) cycle
      np = np + 1_I4P
      if (is_hdf) then
         call read_single_vtk(file, parts(np), iostat, iomsg, step=step, ghosts=ghosts, null_axis=null_axis, &
                              dataset=trim(efiles(k)))
      else
         sub_path = resolve_relative(file, trim(efiles(k)))
         call read_vtk(sub_path, parts(np), iostat, iomsg, step=step, ghosts=ghosts, null_axis=null_axis)
      endif
      if (iostat /= 0_I4P) then
         err = vtm%finalize()
         return
      endif
      if (size(parts(np)%blocks) == 1 .and. len_trim(names(k)) > 0) then
         parts(np)%blocks(1)%name = adjustl(trim(names(k)))
      endif
   enddo
   err = vtm%finalize()
   call merge_meshes(parts, mesh, iostat, iomsg)
   endsubroutine read_vtm_composite

   recursive subroutine read_pvtk_pieces(file, mesh, iostat, iomsg, ghosts, null_axis)
   !< Read a parallel VTK XML file (`.pvti`, `.pvtr`, `.pvts`) by loading each referenced piece file.
   character(len=*),              intent(in)           :: file         !< Parallel VTK file path.
   type(mesh_object),             intent(inout)        :: mesh         !< Output mesh.
   integer(I4P),                  intent(out)          :: iostat       !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg        !< Error message.
   integer(I4P),                  intent(in), optional :: ghosts(2,3)  !< Optional ghosts.
   logical,                       intent(in), optional :: null_axis(3) !< Optional null_axis.
   type(pvtk_file)                                     :: pvtk         !< Reader.
   character(len=:),              allocatable          :: sources(:)   !< Piece file names.
   type(mesh_object),             allocatable          :: parts(:)     !< Piece meshes.
   integer(I4P)                                        :: err, np, k   !< Counters.

   iostat = 0_I4P
   iomsg = ''
   err = pvtk%initialize(filename=file, action='read')
   if (err /= 0_I4P) then
      call fail(file//': cannot read parallel VTK file', iostat, iomsg)
      return
   endif
   err = pvtk%xml_reader%get_sources(sources)
   if (err /= 0_I4P .or. .not. allocated(sources)) then
      err = pvtk%finalize()
      call fail(file//': parallel VTK file lists no piece sources', iostat, iomsg)
      return
   endif
   np = size(sources, kind=I4P)
   if (np < 1_I4P) then
      err = pvtk%finalize()
      call fail(file//': parallel VTK file has no pieces', iostat, iomsg)
      return
   endif
   allocate(parts(np))
   do k = 1_I4P, np
      call read_vtk(resolve_relative(file, trim(sources(k))), parts(k), iostat, iomsg, ghosts=ghosts, null_axis=null_axis)
      if (iostat /= 0_I4P) then
         err = pvtk%finalize()
         return
      endif
   enddo
   err = pvtk%finalize()
   call merge_meshes(parts, mesh, iostat, iomsg)
   endsubroutine read_pvtk_pieces

   recursive subroutine read_single_vtk(file, mesh, iostat, iomsg, step, ghosts, null_axis, dataset)
   !< Read a single VTK XML (`.vti`/`.vtr`/`.vts`) or VTKHDF file (including OverlappingAMR, HyperTreeGrid, Steps).
   character(len=*),              intent(in)           :: file         !< File path.
   type(mesh_object),             intent(inout)        :: mesh         !< Output mesh.
   integer(I4P),                  intent(out)          :: iostat       !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg        !< Error message.
   integer(I4P),                  intent(in), optional :: step         !< 1-based time step (<=0 or absent: last).
   integer(I4P),                  intent(in), optional :: ghosts(2,3)  !< Optional ghost layers.
   logical,                       intent(in), optional :: null_axis(3) !< Optional null axes override.
   character(len=*),              intent(in), optional :: dataset      !< Dataset inside VTKHDF composite.
   type(vtk_file)                                      :: vtk          !< Reader.
   character(len=:),              allocatable          :: topology     !< VTK topology name.
   real(R8P),                     allocatable          :: times(:)     !< Time steps (if series).
   integer(I4P)                                        :: err, sidx, nsteps !< Status, step.
   real(R8P)                                           :: mtime        !< Time.
   integer(I8P)                                        :: miter        !< Iteration.

   iostat = 0_I4P
   iomsg = ''
   if (present(dataset)) then
      err = vtk%initialize(filename=file, action='read', dataset=dataset)
   else
      err = vtk%initialize(filename=file, action='read')
   endif
   if (err /= 0_I4P) then
      ! Could be a VTKHDF MultiBlockDataSet or PartitionedDataSetCollection: delegate to vtm_file.
      if (lower_ext(file) == '.vtkhdf' .and. .not. present(dataset)) then
         call read_vtm_composite(file, mesh, iostat, iomsg, step=step, ghosts=ghosts, null_axis=null_axis)
         return
      endif
      call fail(file//': cannot read VTK file (error '//int_str(int(err, I8P))//')', iostat, iomsg)
      return
   endif

   mtime = ieee_value(1.0_R8P, ieee_quiet_nan)
   miter = -1_I8P
   err = vtk%xml_reader%get_steps(times=times)
   if (err == 0_I4P .and. allocated(times)) then
      nsteps = size(times, kind=I4P)
      if (nsteps > 0_I4P) then
         sidx = nsteps
         if (present(step)) then
            if (step > 0_I4P) sidx = step
         endif
         if (sidx < 1_I4P .or. sidx > nsteps) then
            err = vtk%finalize()
            call fail(file//': step '//int_str(int(sidx, I8P))//' out of range 1..'//int_str(int(nsteps, I8P)), &
                      iostat, iomsg)
            return
         endif
         err = vtk%xml_reader%set_step(step=sidx)
         if (err /= 0_I4P) then
            err = vtk%finalize()
            call fail(file//': cannot select time step '//int_str(int(sidx, I8P)), iostat, iomsg)
            return
         endif
         mtime = times(sidx)
         miter = int(sidx, I8P)
      endif
   endif

   err = vtk%xml_reader%get_info(mesh_topology=topology)
   if (err /= 0_I4P .or. .not. allocated(topology)) then
      err = vtk%finalize()
      call fail(file//': cannot query VTK topology', iostat, iomsg)
      return
   endif

   select case (trim(topology))
   case ('ImageData')
      call read_imagedata(vtk, file, mesh, mtime, miter, ghosts, null_axis, iostat, iomsg)
   case ('RectilinearGrid')
      call read_rectilineargrid(vtk, file, mesh, mtime, miter, ghosts, null_axis, iostat, iomsg)
   case ('StructuredGrid')
      call read_structuredgrid(vtk, file, mesh, mtime, miter, ghosts, null_axis, iostat, iomsg)
   case ('OverlappingAMR')
      call read_overlapping_amr(vtk, file, mesh, mtime, miter, null_axis, iostat, iomsg)
   case ('HyperTreeGrid')
      call read_hypertreegrid(vtk, file, mesh, mtime, miter, null_axis, iostat, iomsg)
   case default
      call fail(file//': unsupported VTK topology "'//trim(topology)//'" (supported: ImageData, RectilinearGrid, '// &
                'StructuredGrid, OverlappingAMR, HyperTreeGrid)', iostat, iomsg)
   endselect
   err = vtk%finalize()
   endsubroutine read_single_vtk

   subroutine read_imagedata(vtk, file, mesh, mtime, miter, ghosts, null_axis, iostat, iomsg)
   !< Load an ImageData dataset (possibly multi-piece) into `mesh` as uniform blocks.
   type(vtk_file),                intent(inout)        :: vtk          !< Open reader.
   character(len=*),              intent(in)           :: file         !< File path.
   type(mesh_object),             intent(inout)        :: mesh         !< Output mesh.
   real(R8P),                     intent(in)           :: mtime        !< Time.
   integer(I8P),                  intent(in)           :: miter        !< Iteration.
   integer(I4P),                  intent(in), optional :: ghosts(2,3)  !< Optional ghosts.
   logical,                       intent(in), optional :: null_axis(3) !< Optional null_axis.
   integer(I4P),                  intent(out)          :: iostat       !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg        !< Error message.
   integer(I4P)                                        :: ext(6), pext(6), np, p, err !< Extents, pieces.
   real(R8P)                                           :: origin(3), spacing(3), blo(3) !< Geometry.
   integer(I4P)                                        :: g(2,3), cells(3), stored(3) !< Cells.
   logical                                             :: nax(3)       !< Null axes.
   character(len=MESH_NAME_LEN),  allocatable          :: fnames(:)    !< Scalar field names.
   logical                                             :: use_point    !< Fallback to point data.
   character(len=32)                                   :: bname        !< Block name.

   iostat = 0_I4P
   iomsg = ''
   err = vtk%xml_reader%get_info(npieces=np, nx1=ext(1), nx2=ext(2), ny1=ext(3), ny2=ext(4), nz1=ext(5), nz2=ext(6), &
                                 origin=origin, spacing=spacing)
   if (err /= 0_I4P) then
      call fail(file//': cannot read ImageData header', iostat, iomsg)
      return
   endif
   np = max(np, 1_I4P)
   g = 0_I4P
   if (present(ghosts)) g = ghosts
   nax = [ext(2) == ext(1), ext(4) == ext(3), ext(6) == ext(5)]
   if (present(null_axis)) nax = null_axis

   call discover_fields(vtk, 1_I4P, fnames, use_point)
   call mesh%init(np, fnames, null_axis=nax, time=mtime, iteration=miter)
   do p = 1_I4P, np
      pext = ext
      if (np > 1_I4P) then
         err = vtk%xml_reader%read_piece(piece=p, nx1=pext(1), nx2=pext(2), ny1=pext(3), ny2=pext(4), &
                                         nz1=pext(5), nz2=pext(6))
         if (err /= 0_I4P) pext = ext
      endif
      stored = [max(pext(2) - pext(1), 1_I4P), max(pext(4) - pext(3), 1_I4P), max(pext(6) - pext(5), 1_I4P)]
      cells = stored - g(1, :) - g(2, :)
      blo = origin + real([pext(1), pext(3), pext(5)] + g(1, :), R8P) * spacing
      write(bname, '(A,I0)') 'block_', p
      call mesh%set_block(p, trim(bname), blo, spacing, cells, g, level=0_I4P, iostat=iostat, iomsg=iomsg)
      if (iostat /= 0_I4P) return
      call load_piece_fields(vtk, mesh, p, p, [pext(2) - pext(1) + 1_I4P, pext(4) - pext(3) + 1_I4P, &
                                               pext(6) - pext(5) + 1_I4P], stored, use_point, iostat, iomsg)
      if (iostat /= 0_I4P) return
   enddo
   endsubroutine read_imagedata

   subroutine read_rectilineargrid(vtk, file, mesh, mtime, miter, ghosts, null_axis, iostat, iomsg)
   !< Load a RectilinearGrid dataset into `mesh` as rectilinear blocks.
   type(vtk_file),                intent(inout)        :: vtk          !< Open reader.
   character(len=*),              intent(in)           :: file         !< File path.
   type(mesh_object),             intent(inout)        :: mesh         !< Output mesh.
   real(R8P),                     intent(in)           :: mtime        !< Time.
   integer(I8P),                  intent(in)           :: miter        !< Iteration.
   integer(I4P),                  intent(in), optional :: ghosts(2,3)  !< Optional ghosts.
   logical,                       intent(in), optional :: null_axis(3) !< Optional null_axis.
   integer(I4P),                  intent(out)          :: iostat       !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg        !< Error message.
   integer(I4P)                                        :: ext(6), np, p, err, nn(3), stored(3) !< Extents, nodes.
   real(R8P),                     allocatable          :: rx(:), ry(:), rz(:) !< Read coordinates.
   real(R8P),                     allocatable          :: fx(:), fy(:), fz(:) !< Validated faces.
   integer(I4P)                                        :: g(2,3)       !< Ghosts.
   logical                                             :: nax(3)       !< Null axes.
   character(len=MESH_NAME_LEN),  allocatable          :: fnames(:)    !< Scalar field names.
   logical                                             :: use_point    !< Fallback to point data.
   character(len=32)                                   :: bname        !< Block name.

   iostat = 0_I4P
   iomsg = ''
   err = vtk%xml_reader%get_info(npieces=np, nx1=ext(1), nx2=ext(2), ny1=ext(3), ny2=ext(4), nz1=ext(5), nz2=ext(6))
   if (err /= 0_I4P) then
      call fail(file//': cannot read RectilinearGrid header', iostat, iomsg)
      return
   endif
   np = max(np, 1_I4P)
   g = 0_I4P
   if (present(ghosts)) g = ghosts
   nax = [ext(2) == ext(1), ext(4) == ext(3), ext(6) == ext(5)]
   if (present(null_axis)) nax = null_axis

   call discover_fields(vtk, 1_I4P, fnames, use_point)
   call mesh%init(np, fnames, null_axis=nax, time=mtime, iteration=miter)
   do p = 1_I4P, np
      err = vtk%xml_reader%read_geo(x=rx, y=ry, z=rz, piece=p)
      if (err /= 0_I4P) then
         call fail(file//': cannot read RectilinearGrid coordinates', iostat, iomsg)
         return
      endif
      nn = [size(rx, kind=I4P), size(ry, kind=I4P), size(rz, kind=I4P)]
      call pad_degenerate_axis(rx, fx)
      call pad_degenerate_axis(ry, fy)
      call pad_degenerate_axis(rz, fz)
      stored = [size(fx, kind=I4P) - 1_I4P, size(fy, kind=I4P) - 1_I4P, size(fz, kind=I4P) - 1_I4P]
      write(bname, '(A,I0)') 'block_', p
      call mesh%set_rectilinear(p, trim(bname), fx, fy, fz, g, level=0_I4P, iostat=iostat, iomsg=iomsg)
      if (iostat /= 0_I4P) return
      call load_piece_fields(vtk, mesh, p, p, nn, stored, use_point, iostat, iomsg)
      if (iostat /= 0_I4P) return
   enddo
   endsubroutine read_rectilineargrid

   subroutine read_structuredgrid(vtk, file, mesh, mtime, miter, ghosts, null_axis, iostat, iomsg)
   !< Load a StructuredGrid dataset into `mesh` as curvilinear blocks with node coordinates `xyz(3, nx, ny, nz)`.
   type(vtk_file),                intent(inout)        :: vtk          !< Open reader.
   character(len=*),              intent(in)           :: file         !< File path.
   type(mesh_object),             intent(inout)        :: mesh         !< Output mesh.
   real(R8P),                     intent(in)           :: mtime        !< Time.
   integer(I8P),                  intent(in)           :: miter        !< Iteration.
   integer(I4P),                  intent(in), optional :: ghosts(2,3)  !< Optional ghosts.
   logical,                       intent(in), optional :: null_axis(3) !< Optional null_axis.
   integer(I4P),                  intent(out)          :: iostat       !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg        !< Error message.
   integer(I4P)                                        :: ext(6), pext(6), np, p, err !< Extents.
   integer(I4P)                                        :: nn(3), out_n(3), stored(3), cells(3), g(2,3) !< Counts.
   logical                                             :: nax(3)       !< Null axes.
   real(R8P),                     allocatable          :: rx(:), ry(:), rz(:) !< Flat node arrays.
   real(R8P),                     allocatable          :: xyz(:,:,:,:) !< 4D node coordinates.
   character(len=MESH_NAME_LEN),  allocatable          :: fnames(:)    !< Scalar field names.
   logical                                             :: use_point    !< Fallback to point data.
   character(len=32)                                   :: bname        !< Block name.
   integer(I4P)                                        :: i, j, k, idx !< Counters.

   iostat = 0_I4P
   iomsg = ''
   err = vtk%xml_reader%get_info(npieces=np, nx1=ext(1), nx2=ext(2), ny1=ext(3), ny2=ext(4), nz1=ext(5), nz2=ext(6))
   if (err /= 0_I4P) then
      call fail(file//': cannot read StructuredGrid header', iostat, iomsg)
      return
   endif
   np = max(np, 1_I4P)
   g = 0_I4P
   if (present(ghosts)) g = ghosts
   nax = [ext(2) == ext(1), ext(4) == ext(3), ext(6) == ext(5)]
   if (present(null_axis)) nax = null_axis

   call discover_fields(vtk, 1_I4P, fnames, use_point)
   call mesh%init(np, fnames, null_axis=nax, time=mtime, iteration=miter)
   do p = 1_I4P, np
      pext = ext
      if (np > 1_I4P) then
         err = vtk%xml_reader%read_piece(piece=p, nx1=pext(1), nx2=pext(2), ny1=pext(3), ny2=pext(4), &
                                         nz1=pext(5), nz2=pext(6))
         if (err /= 0_I4P) pext = ext
      endif
      nn = [pext(2) - pext(1) + 1_I4P, pext(4) - pext(3) + 1_I4P, pext(6) - pext(5) + 1_I4P]
      err = vtk%xml_reader%read_geo(x=rx, y=ry, z=rz, piece=p)
      if (err /= 0_I4P) then
         call fail(file//': cannot read StructuredGrid points', iostat, iomsg)
         return
      endif
      if (size(rx) /= product(nn)) then
         call fail(file//': StructuredGrid point count does not match extent', iostat, iomsg)
         return
      endif
      out_n = max(nn, 2_I4P)
      stored = out_n - 1_I4P
      cells = stored - g(1, :) - g(2, :)
      if (allocated(xyz)) deallocate(xyz)
      allocate(xyz(3, out_n(1), out_n(2), out_n(3)))
      idx = 0_I4P
      do k = 1_I4P, nn(3)
         do j = 1_I4P, nn(2)
            do i = 1_I4P, nn(1)
               idx = idx + 1_I4P
               xyz(1, i, j, k) = rx(idx)
               xyz(2, i, j, k) = ry(idx)
               xyz(3, i, j, k) = rz(idx)
            enddo
         enddo
      enddo
      ! Extrude any 1-node (2D) axis by +/-0.5 so every cell is a non-degenerate hexahedron
      if (nn(1) == 1_I4P) then
         xyz(:, 2, 1:nn(2), 1:nn(3)) = xyz(:, 1, 1:nn(2), 1:nn(3))
         xyz(1, 1, 1:nn(2), 1:nn(3)) = xyz(1, 1, 1:nn(2), 1:nn(3)) - 0.5_R8P
         xyz(1, 2, 1:nn(2), 1:nn(3)) = xyz(1, 2, 1:nn(2), 1:nn(3)) + 0.5_R8P
      endif
      if (nn(2) == 1_I4P) then
         xyz(:, :, 2, 1:nn(3)) = xyz(:, :, 1, 1:nn(3))
         xyz(2, :, 1, 1:nn(3)) = xyz(2, :, 1, 1:nn(3)) - 0.5_R8P
         xyz(2, :, 2, 1:nn(3)) = xyz(2, :, 2, 1:nn(3)) + 0.5_R8P
      endif
      if (nn(3) == 1_I4P) then
         xyz(:, :, :, 2) = xyz(:, :, :, 1)
         xyz(3, :, :, 1) = xyz(3, :, :, 1) - 0.5_R8P
         xyz(3, :, :, 2) = xyz(3, :, :, 2) + 0.5_R8P
      endif
      write(bname, '(A,I0)') 'block_', p
      call mesh%set_curvilinear(p, trim(bname), cells, xyz, g, level=0_I4P, iostat=iostat, iomsg=iomsg)
      if (iostat /= 0_I4P) return
      call load_piece_fields(vtk, mesh, p, p, nn, stored, use_point, iostat, iomsg)
      if (iostat /= 0_I4P) return
   enddo
   endsubroutine read_structuredgrid

   subroutine read_overlapping_amr(vtk, file, mesh, mtime, miter, null_axis, iostat, iomsg)
   !< Load a VTKHDF `OverlappingAMR` dataset into `mesh` (blocks ordered coarse-to-fine by level).
   type(vtk_file),                intent(inout)        :: vtk          !< Open reader.
   character(len=*),              intent(in)           :: file         !< File path.
   type(mesh_object),             intent(inout)        :: mesh         !< Output mesh.
   real(R8P),                     intent(in)           :: mtime        !< Time.
   integer(I8P),                  intent(in)           :: miter        !< Iteration.
   logical,                       intent(in), optional :: null_axis(3) !< Optional null_axis.
   integer(I4P),                  intent(out)          :: iostat       !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg        !< Error message.
   integer(I4P)                                        :: nlevels, lv, np, p, total, b, err !< Counters.
   integer(I4P)                                        :: ext(6), cells(3), nn(3) !< Box extents.
   real(R8P)                                           :: origin(3), spacing(3), blo(3) !< Geometry.
   logical                                             :: nax(3), use_point !< Null axes, data location.
   character(len=MESH_NAME_LEN),  allocatable          :: fnames(:)    !< Scalar field names.
   character(len=48)                                   :: bname        !< Block name.

   iostat = 0_I4P
   iomsg = ''
   err = vtk%xml_reader%get_levels(nlevels)
   if (err /= 0_I4P .or. nlevels < 1_I4P) then
      call fail(file//': OverlappingAMR has no levels', iostat, iomsg)
      return
   endif
   total = 0_I4P
   do lv = 0_I4P, nlevels - 1_I4P
      err = vtk%xml_reader%set_level(lv)
      if (err /= 0_I4P) then
         call fail(file//': cannot select AMR level '//int_str(int(lv, I8P)), iostat, iomsg)
         return
      endif
      err = vtk%xml_reader%get_info(npieces=np)
      if (err == 0_I4P) total = total + max(np, 0_I4P)
   enddo
   if (total < 1_I4P) then
      call fail(file//': OverlappingAMR has no boxes', iostat, iomsg)
      return
   endif
   err = vtk%xml_reader%set_level(0_I4P)
   call discover_fields(vtk, 1_I4P, fnames, use_point)
   nax = .false.
   if (present(null_axis)) nax = null_axis
   call mesh%init(total, fnames, null_axis=nax, time=mtime, iteration=miter)

   b = 0_I4P
   do lv = 0_I4P, nlevels - 1_I4P
      err = vtk%xml_reader%set_level(lv)
      if (err /= 0_I4P) then
         call fail(file//': cannot select AMR level '//int_str(int(lv, I8P)), iostat, iomsg)
         return
      endif
      err = vtk%xml_reader%get_info(npieces=np, origin=origin, spacing=spacing)
      if (err /= 0_I4P) then
         call fail(file//': cannot query AMR level '//int_str(int(lv, I8P)), iostat, iomsg)
         return
      endif
      do p = 1_I4P, np
         b = b + 1_I4P
         err = vtk%xml_reader%read_piece(piece=p, nx1=ext(1), nx2=ext(2), ny1=ext(3), ny2=ext(4), &
                                         nz1=ext(5), nz2=ext(6))
         if (err /= 0_I4P) then
            call fail(file//': cannot read AMR box '//int_str(int(p, I8P))//' of level '//int_str(int(lv, I8P)), &
                      iostat, iomsg)
            return
         endif
         nn = [ext(2) - ext(1) + 1_I4P, ext(4) - ext(3) + 1_I4P, ext(6) - ext(5) + 1_I4P]
         cells = max(nn - 1_I4P, 1_I4P)
         blo = origin + real([ext(1), ext(3), ext(5)], R8P) * spacing
         write(bname, '(A,I0,A,I0)') 'L', lv, '_B', p
         call mesh%set_block(b, trim(bname), blo, spacing, cells, level=lv, iostat=iostat, iomsg=iomsg)
         if (iostat /= 0_I4P) return
         call load_piece_fields(vtk, mesh, b, p, nn, cells, use_point, iostat, iomsg)
         if (iostat /= 0_I4P) return
      enddo
   enddo
   endsubroutine read_overlapping_amr

   subroutine read_hypertreegrid(vtk, file, mesh, mtime, miter, null_axis, iostat, iomsg)
   !< Load a VTKHDF/XML `HyperTreeGrid` by expanding every unmasked leaf cell into a uniform 1x1x1 block in `mesh`.
   type(vtk_file),                intent(inout)        :: vtk          !< Open reader.
   character(len=*),              intent(in)           :: file         !< File path.
   type(mesh_object),             intent(inout)        :: mesh         !< Output mesh.
   real(R8P),                     intent(in)           :: mtime        !< Time.
   integer(I8P),                  intent(in)           :: miter        !< Iteration.
   logical,                       intent(in), optional :: null_axis(3) !< Optional null_axis.
   integer(I4P),                  intent(out)          :: iostat       !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg        !< Error message.
   integer(I4P)                                        :: ext(6), bf, err, ndim, nch !< Grid info, branch factor.
   integer(I8P),                  allocatable          :: tids(:)      !< Tree ids.
   real(R8P),                     allocatable          :: gx(:), gy(:), gz(:) !< Root grid coordinates.
   real(R8P),                     allocatable          :: fx(:), fy(:), fz(:) !< Non-degenerate root faces.
   logical                                             :: active(3), nax(3) !< Active and null axes.
   integer(I4P)                                        :: rcells(3)    !< Root grid cell counts.
   integer(I4P)                                        :: t, nleaves, cap, offset !< Tree walk state.
   real(R8P),                     allocatable          :: l_lo(:,:), l_sp(:,:) !< Leaf corners & spacings.
   integer(I4P),                  allocatable          :: l_lv(:), l_cid(:) !< Leaf level & flat cell index.
   logical,                       allocatable          :: desc(:), mask(:) !< Tree descriptor & mask.
   character(len=:),              allocatable          :: raw_names(:) !< Raw cell array names.
   character(len=MESH_NAME_LEN),  allocatable          :: fnames(:)    !< Mesh field names.
   real(R8P),                     allocatable          :: fvals(:,:)   !< Loaded scalar cell arrays (n_cells, n_fields).
   real(R8P),                     allocatable          :: v1d(:), v2d(:,:) !< Temp array buffers.
   integer(I4P)                                        :: nf, k, nc, c, col, b, ix, iy, iz !< Counters.
   integer(I8P)                                        :: nt, tid      !< Tuple count, tree id.
   real(R8P)                                           :: cell_v(1,1,1) !< Single-cell value.
   character(len=32)                                   :: bname        !< Block name.

   iostat = 0_I4P
   iomsg = ''
   err = vtk%xml_reader%get_info(nx1=ext(1), nx2=ext(2), ny1=ext(3), ny2=ext(4), nz1=ext(5), nz2=ext(6))
   if (err /= 0_I4P) then
      call fail(file//': cannot read HyperTreeGrid header', iostat, iomsg)
      return
   endif
   err = vtk%xml_reader%read_geo(x=gx, y=gy, z=gz)
   if (err /= 0_I4P) then
      call fail(file//': cannot read HyperTreeGrid root coordinates', iostat, iomsg)
      return
   endif
   err = vtk%xml_reader%get_trees(tree_ids=tids, branch_factor=bf)
   if (err /= 0_I4P .or. .not. allocated(tids)) then
      call fail(file//': cannot read HyperTreeGrid trees', iostat, iomsg)
      return
   endif
   active = [size(gx) > 1, size(gy) > 1, size(gz) > 1]
   nax = .not. active
   if (present(null_axis)) nax = null_axis
   ndim = count(active)
   nch = bf**ndim
   call pad_degenerate_axis(gx, fx)
   call pad_degenerate_axis(gy, fy)
   call pad_degenerate_axis(gz, fz)
   rcells = [size(fx, kind=I4P) - 1_I4P, size(fy, kind=I4P) - 1_I4P, size(fz, kind=I4P) - 1_I4P]

   cap = 64_I4P
   nleaves = 0_I4P
   allocate(l_lo(3, cap), l_sp(3, cap), l_lv(cap), l_cid(cap))
   offset = 0_I4P
   do t = 1_I4P, size(tids, kind=I4P)
      tid = tids(t)
      err = vtk%xml_reader%read_tree(tree_id=tid, descriptor=desc, mask=mask)
      if (err /= 0_I4P) then
         call fail(file//': cannot read HyperTreeGrid tree '//int_str(tid), iostat, iomsg)
         return
      endif
      ix = int(mod(tid, int(rcells(1), I8P)), I4P) + 1_I4P
      iy = int(mod(tid / int(rcells(1), I8P), int(rcells(2), I8P)), I4P) + 1_I4P
      iz = int(tid / int(rcells(1) * rcells(2), I8P), I4P) + 1_I4P
      call walk_htg_tree([fx(ix), fy(iy), fz(iz)], [fx(ix + 1_I4P) - fx(ix), fy(iy + 1_I4P) - fy(iy), &
                                                     fz(iz + 1_I4P) - fz(iz)], &
                         active, bf, nch, desc, mask, offset, l_lo, l_sp, l_lv, l_cid, nleaves, cap)
   enddo
   if (nleaves < 1_I4P) then
      call fail(file//': HyperTreeGrid has no unmasked leaf cells', iostat, iomsg)
      return
   endif

   ! Discover and load all cell data arrays
   err = vtk%xml_reader%get_dataarray_names(location='cell', names=raw_names)
   nf = 0_I4P
   if (err == 0_I4P .and. allocated(raw_names)) then
      do k = 1_I4P, size(raw_names, kind=I4P)
         err = vtk%xml_reader%get_dataarray_info(location='cell', data_name=trim(raw_names(k)), n_components=nc, n_tuples=nt)
         if (err == 0_I4P .and. nc >= 1_I4P) nf = nf + nc
      enddo
   endif
   allocate(fnames(nf))
   allocate(fvals(max(offset, 1_I4P), max(nf, 1_I4P)))
   fvals = 0.0_R8P
   col = 0_I4P
   if (nf > 0_I4P .and. allocated(raw_names)) then
      do k = 1_I4P, size(raw_names, kind=I4P)
         err = vtk%xml_reader%get_dataarray_info(location='cell', data_name=trim(raw_names(k)), n_components=nc, n_tuples=nt)
         if (err /= 0_I4P .or. nc < 1_I4P) cycle
         if (nc == 1_I4P) then
            col = col + 1_I4P
            fnames(col) = trim(raw_names(k))
            err = vtk%xml_reader%read_dataarray(location='cell', data_name=trim(raw_names(k)), x=v1d)
            if (err == 0_I4P .and. allocated(v1d)) fvals(1:min(size(v1d), offset), col) = v1d(1:min(size(v1d), offset))
         else
            err = vtk%xml_reader%read_dataarray(location='cell', data_name=trim(raw_names(k)), x=v2d)
            do c = 1_I4P, nc
               col = col + 1_I4P
               fnames(col) = trim(raw_names(k))//'_'//int_str(int(c, I8P))
               if (err == 0_I4P .and. allocated(v2d)) then
                  fvals(1:min(size(v2d, 2), offset), col) = v2d(c, 1:min(size(v2d, 2), offset))
               endif
            enddo
         endif
      enddo
   endif

   call mesh%init(nleaves, fnames, null_axis=nax, time=mtime, iteration=miter)
   do b = 1_I4P, nleaves
      write(bname, '(A,I0)') 'leaf_', b
      call mesh%set_block(b, trim(bname), l_lo(:, b), l_sp(:, b), [1_I4P, 1_I4P, 1_I4P], level=l_lv(b), &
                          iostat=iostat, iomsg=iomsg)
      if (iostat /= 0_I4P) return
      do k = 1_I4P, nf
         cell_v(1, 1, 1) = fvals(l_cid(b), k)
         call mesh%set_field(b, trim(fnames(k)), cell_v, iostat, iomsg)
         if (iostat /= 0_I4P) return
      enddo
   enddo
   endsubroutine read_hypertreegrid

   subroutine walk_htg_tree(root_lo, root_sp, active, bf, nch, desc, mask, offset, l_lo, l_sp, l_lv, l_cid, nleaves, cap)
   !< Breadth-first traversal of one HyperTreeGrid tree, recording every unmasked leaf cell and advancing `offset`.
   real(R8P),                 intent(in)    :: root_lo(3), root_sp(3) !< Root cell corner & size.
   logical,                   intent(in)    :: active(3)              !< Active axes.
   integer(I4P),              intent(in)    :: bf, nch                !< Branch factor, children per refined cell.
   logical,                   intent(in)    :: desc(:), mask(:)       !< BFS refinement descriptor and cell mask.
   integer(I4P),              intent(inout) :: offset                 !< Running flat cell counter across trees.
   real(R8P),    allocatable, intent(inout) :: l_lo(:,:), l_sp(:,:)   !< Leaf corners & spacings.
   integer(I4P), allocatable, intent(inout) :: l_lv(:), l_cid(:)      !< Leaf levels & flat cell indices.
   integer(I4P),              intent(inout) :: nleaves, cap           !< Count & capacity.
   real(R8P),    allocatable                :: q_lo(:,:), q_sp(:,:)   !< BFS queue corners & spacings.
   integer(I4P), allocatable                :: q_lv(:)                !< BFS queue depths.
   integer(I4P)                             :: qhead, qtail, qcap     !< Queue pointers.
   integer(I4P)                             :: ndesc, nmask, cidx     !< Sizes, local cell index.
   logical                                  :: is_ref, is_masked      !< Cell flags.
   integer(I4P)                             :: ch, rem, ci(3), a      !< Child loop.
   real(R8P)                                :: clo(3), csp(3)         !< Child geometry.

   ndesc = size(desc, kind=I4P)
   nmask = size(mask, kind=I4P)
   qcap = max(16_I4P, nch * (ndesc + 1_I4P) + 4_I4P)
   allocate(q_lo(3, qcap), q_sp(3, qcap), q_lv(qcap))
   qhead = 1_I4P
   qtail = 1_I4P
   q_lo(:, 1) = root_lo
   q_sp(:, 1) = root_sp
   q_lv(1) = 0_I4P
   cidx = 0_I4P

   do while (qhead <= qtail)
      cidx = cidx + 1_I4P
      offset = offset + 1_I4P
      is_ref = .false.
      if (cidx <= ndesc) is_ref = desc(cidx)
      is_masked = .false.
      if (cidx <= nmask) is_masked = mask(cidx)
      if (is_ref) then
         csp = q_sp(:, qhead)
         do a = 1_I4P, 3_I4P
            if (active(a)) csp(a) = csp(a) / real(bf, R8P)
         enddo
         do ch = 0_I4P, nch - 1_I4P
            rem = ch
            ci = 0_I4P
            do a = 1_I4P, 3_I4P
               if (active(a)) then
                  ci(a) = mod(rem, bf)
                  rem = rem / bf
               endif
            enddo
            clo = q_lo(:, qhead) + real(ci, R8P) * csp
            qtail = qtail + 1_I4P
            q_lo(:, qtail) = clo
            q_sp(:, qtail) = csp
            q_lv(qtail) = q_lv(qhead) + 1_I4P
         enddo
      elseif (.not. is_masked) then
         call push_leaf(l_lo, l_sp, l_lv, l_cid, nleaves, cap, q_lo(:, qhead), q_sp(:, qhead), q_lv(qhead), offset)
      endif
      qhead = qhead + 1_I4P
   enddo
   endsubroutine walk_htg_tree

   subroutine push_leaf(l_lo, l_sp, l_lv, l_cid, n, cap, lo, sp, lv, cid)
   !< Append one HyperTreeGrid leaf cell with geometric doubling.
   real(R8P),    allocatable, intent(inout) :: l_lo(:,:), l_sp(:,:) !< Arrays.
   integer(I4P), allocatable, intent(inout) :: l_lv(:), l_cid(:)    !< Arrays.
   integer(I4P),              intent(inout) :: n, cap               !< Count, capacity.
   real(R8P),                 intent(in)    :: lo(3), sp(3)         !< Geometry.
   integer(I4P),              intent(in)    :: lv, cid              !< Level, flat cell id.
   real(R8P),    allocatable                :: glo(:,:), gsp(:,:)   !< Grown buffers.
   integer(I4P), allocatable                :: glv(:), gcid(:)      !< Grown buffers.

   if (n >= cap) then
      cap = max(64_I4P, 2_I4P * cap)
      allocate(glo(3, cap), gsp(3, cap), glv(cap), gcid(cap))
      if (n > 0_I4P) then
         glo(:, 1:n) = l_lo(:, 1:n)
         gsp(:, 1:n) = l_sp(:, 1:n)
         glv(1:n) = l_lv(1:n)
         gcid(1:n) = l_cid(1:n)
      endif
      call move_alloc(glo, l_lo)
      call move_alloc(gsp, l_sp)
      call move_alloc(glv, l_lv)
      call move_alloc(gcid, l_cid)
   endif
   n = n + 1_I4P
   l_lo(:, n) = lo
   l_sp(:, n) = sp
   l_lv(n) = lv
   l_cid(n) = cid
   endsubroutine push_leaf

   !--- Field reading helpers -------------------------------------------------------------------------------------------

   subroutine discover_fields(vtk, piece, fnames, use_point)
   !< Inspect cell data (or point data fallback) on `piece` and return scalar field names for `mesh%init`.
   type(vtk_file),                           intent(inout) :: vtk       !< Open reader.
   integer(I4P),                             intent(in)    :: piece     !< Piece index.
   character(len=MESH_NAME_LEN), allocatable, intent(out)  :: fnames(:) !< Expanded scalar field names.
   logical,                                  intent(out)   :: use_point !< True if reading point data.
   character(len=:),             allocatable               :: raw(:)    !< Array names.
   character(len=4)                                        :: loc       !< 'cell' or 'node'.
   integer(I4P)                                            :: err, k, c, nc, nf, col !< Counters.
   integer(I8P)                                            :: nt        !< Tuple count.

   use_point = .false.
   loc = 'cell'
   err = vtk%xml_reader%get_dataarray_names(location='cell', names=raw, piece=piece)
   if (err /= 0_I4P .or. .not. allocated(raw)) then
      use_point = .true.
      loc = 'node'
      err = vtk%xml_reader%get_dataarray_names(location='node', names=raw, piece=piece)
   elseif (size(raw) == 0) then
      use_point = .true.
      loc = 'node'
      err = vtk%xml_reader%get_dataarray_names(location='node', names=raw, piece=piece)
   endif
   if (err /= 0_I4P .or. .not. allocated(raw)) then
      allocate(fnames(0))
      return
   endif
   nf = 0_I4P
   do k = 1_I4P, size(raw, kind=I4P)
      err = vtk%xml_reader%get_dataarray_info(location=loc, data_name=trim(raw(k)), n_components=nc, n_tuples=nt, piece=piece)
      if (err == 0_I4P .and. nc >= 1_I4P) nf = nf + nc
   enddo
   allocate(fnames(nf))
   col = 0_I4P
   do k = 1_I4P, size(raw, kind=I4P)
      err = vtk%xml_reader%get_dataarray_info(location=loc, data_name=trim(raw(k)), n_components=nc, n_tuples=nt, piece=piece)
      if (err /= 0_I4P .or. nc < 1_I4P) cycle
      if (nc == 1_I4P) then
         col = col + 1_I4P
         fnames(col) = trim(raw(k))
      else
         do c = 1_I4P, nc
            col = col + 1_I4P
            fnames(col) = trim(raw(k))//'_'//int_str(int(c, I8P))
         enddo
      endif
   enddo
   endsubroutine discover_fields

   subroutine load_piece_fields(vtk, mesh, b, piece, nn, stored, use_point, iostat, iomsg)
   !< Read all cell (or averaged point) data arrays of `piece` into `mesh%blocks(b)`.
   type(vtk_file),                intent(inout) :: vtk       !< Open reader.
   type(mesh_object),             intent(inout) :: mesh      !< Mesh.
   integer(I4P),                  intent(in)    :: b         !< Target block index.
   integer(I4P),                  intent(in)    :: piece     !< VTK piece index.
   integer(I4P),                  intent(in)    :: nn(3)     !< Node counts of the piece.
   integer(I4P),                  intent(in)    :: stored(3) !< Stored cell counts of the block.
   logical,                       intent(in)    :: use_point !< Read PointData and average to cells.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   character(len=:), allocatable                :: raw(:)    !< Raw array names.
   character(len=4)                             :: loc       !< 'cell' or 'node'.
   real(R8P),        allocatable                :: v1d(:), v2d(:,:), v3d(:,:,:) !< Buffers.
   integer(I4P)                                 :: err, k, c, nc !< Counters.
   integer(I8P)                                 :: nt        !< Tuples.
   character(len=MESH_NAME_LEN)                 :: fname     !< Target scalar field name.

   iostat = 0_I4P
   iomsg = ''
   if (size(mesh%field_names) == 0) return
   loc = merge('node', 'cell', use_point)
   err = vtk%xml_reader%get_dataarray_names(location=loc, names=raw, piece=piece)
   if (err /= 0_I4P .or. .not. allocated(raw)) return

   allocate(v3d(stored(1), stored(2), stored(3)))
   do k = 1_I4P, size(raw, kind=I4P)
      err = vtk%xml_reader%get_dataarray_info(location=loc, data_name=trim(raw(k)), n_components=nc, n_tuples=nt, piece=piece)
      if (err /= 0_I4P .or. nc < 1_I4P) cycle
      if (nc == 1_I4P) then
         err = vtk%xml_reader%read_dataarray(location=loc, data_name=trim(raw(k)), x=v1d, piece=piece)
         if (err /= 0_I4P .or. .not. allocated(v1d)) then
            call fail('VTK: cannot read array "'//trim(raw(k))//'"', iostat, iomsg)
            return
         endif
         call unpack_to_cells(v1d, nn, stored, use_point, v3d)
         if (mesh%field_index(trim(raw(k))) > 0_I4P) then
            call mesh%set_field(b, trim(raw(k)), v3d, iostat, iomsg)
            if (iostat /= 0_I4P) return
         endif
      else
         err = vtk%xml_reader%read_dataarray(location=loc, data_name=trim(raw(k)), x=v2d, piece=piece)
         if (err /= 0_I4P .or. .not. allocated(v2d)) then
            call fail('VTK: cannot read multi-component array "'//trim(raw(k))//'"', iostat, iomsg)
            return
         endif
         do c = 1_I4P, nc
            fname = trim(raw(k))//'_'//int_str(int(c, I8P))
            if (mesh%field_index(trim(fname)) > 0_I4P) then
               call unpack_to_cells(v2d(c, :), nn, stored, use_point, v3d)
               call mesh%set_field(b, trim(fname), v3d, iostat, iomsg)
               if (iostat /= 0_I4P) return
            endif
         enddo
      endif
   enddo
   endsubroutine load_piece_fields

   pure subroutine unpack_to_cells(flat, nn, stored, use_point, v3d)
   !< Unpack a flat VTK array (x fastest) into `v3d(stored(1), stored(2), stored(3))`, averaging corners if point-centered.
   real(R8P),    intent(in)  :: flat(:)      !< Flat values.
   integer(I4P), intent(in)  :: nn(3)        !< Node counts.
   integer(I4P), intent(in)  :: stored(3)    !< Cell counts.
   logical,      intent(in)  :: use_point    !< True for point-centered data.
   real(R8P),    intent(out) :: v3d(:,:,:)   !< Cell values.
   integer(I4P)              :: i, j, k, di, dj, dk, ii, jj, kk, cnt !< Indices.
   integer(I4P)              :: idx, nx, ny, nz !< Dimensions.
   real(R8P)                 :: acc          !< Accumulator.

   if (.not. use_point) then
      idx = 0_I4P
      do k = 1_I4P, stored(3)
         do j = 1_I4P, stored(2)
            do i = 1_I4P, stored(1)
               idx = idx + 1_I4P
               v3d(i, j, k) = flat(min(idx, size(flat, kind=I4P)))
            enddo
         enddo
      enddo
   else
      nx = nn(1) ; ny = nn(2) ; nz = nn(3)
      do k = 1_I4P, stored(3)
         do j = 1_I4P, stored(2)
            do i = 1_I4P, stored(1)
               acc = 0.0_R8P
               cnt = 0_I4P
               do dk = 0_I4P, merge(1_I4P, 0_I4P, nz > 1_I4P)
                  kk = min(k + dk, nz)
                  do dj = 0_I4P, merge(1_I4P, 0_I4P, ny > 1_I4P)
                     jj = min(j + dj, ny)
                     do di = 0_I4P, merge(1_I4P, 0_I4P, nx > 1_I4P)
                        ii = min(i + di, nx)
                        idx = ii + (jj - 1_I4P) * nx + (kk - 1_I4P) * nx * ny
                        acc = acc + flat(min(idx, size(flat, kind=I4P)))
                        cnt = cnt + 1_I4P
                     enddo
                  enddo
               enddo
               v3d(i, j, k) = acc / real(max(cnt, 1_I4P), R8P)
            enddo
         enddo
      enddo
   endif
   endsubroutine unpack_to_cells

   !--- Writers ---------------------------------------------------------------------------------------------------------

   subroutine write_single_block_file(file, mesh, b, fmt, iostat, iomsg)
   !< Write block `b` of `mesh` to a single-block VTK XML (`.vti`/`.vtr`/`.vts`) or `.vtkhdf` file.
   character(len=*),              intent(in)  :: file   !< Output path.
   type(mesh_object),             intent(in)  :: mesh   !< Mesh.
   integer(I4P),                  intent(in)  :: b      !< Block index.
   character(len=*),              intent(in)  :: fmt    !< Format ('binary', 'ascii', 'raw', 'vtkhdf').
   integer(I4P),                  intent(out) :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg  !< Error message.
   type(vtk_file)                             :: vtk    !< Writer.
   integer(I4P)                               :: err, n(3), lo_i(3), hi_i(3), f, i, j, k, idx !< Counters.
   real(R8P),        allocatable              :: gx(:), gy(:), gz(:) !< Coordinates.
   real(R8P),        allocatable              :: flat(:) !< Flat cell field.
   character(len=:), allocatable              :: topo   !< Topology.
   real(R8P)                                  :: orig(3), sp(3) !< Uniform origin & spacing.

   iostat = 0_I4P
   iomsg = ''
   associate(blk => mesh%blocks(b))
      lo_i = blk%ghosts(1, :) + 1_I4P
      hi_i = blk%ghosts(1, :) + blk%cells
      n = blk%cells
      select case (blk%kind)
      case (BLOCK_UNIFORM)
         topo = 'ImageData'
         orig = blk%lo
         sp = blk%spacing
         err = vtk%initialize(format=fmt, filename=file, mesh_topology=topo, &
                              nx1=0_I4P, nx2=n(1), ny1=0_I4P, ny2=n(2), nz1=0_I4P, nz2=n(3), &
                              origin=orig, spacing=sp)
      case (BLOCK_RECTILINEAR)
         topo = 'RectilinearGrid'
         err = vtk%initialize(format=fmt, filename=file, mesh_topology=topo, &
                              nx1=0_I4P, nx2=n(1), ny1=0_I4P, ny2=n(2), nz1=0_I4P, nz2=n(3))
      case (BLOCK_CURVILINEAR)
         if (.not. allocated(blk%xyz)) then
            call fail(file//': curvilinear block "'//trim(blk%name)//'" has no node coordinates', iostat, iomsg)
            return
         endif
         topo = 'StructuredGrid'
         err = vtk%initialize(format=fmt, filename=file, mesh_topology=topo, &
                              nx1=0_I4P, nx2=n(1), ny1=0_I4P, ny2=n(2), nz1=0_I4P, nz2=n(3))
      case default
         call fail(file//': unsupported block kind', iostat, iomsg)
         return
      endselect
      if (err /= 0_I4P) then
         call fail(file//': VTK writer initialize failed (error '//int_str(int(err, I8P))//')', iostat, iomsg)
         return
      endif

      if (.not. ieee_is_nan(mesh%time)) then
         err = vtk%xml_writer%write_fielddata(action='open')
         if (err == 0_I4P) err = vtk%xml_writer%write_fielddata(data_name='TimeValue', x=mesh%time)
         if (err == 0_I4P) err = vtk%xml_writer%write_fielddata(action='close')
      endif

      err = vtk%xml_writer%write_piece(nx1=0_I4P, nx2=n(1), ny1=0_I4P, ny2=n(2), nz1=0_I4P, nz2=n(3))
      if (err /= 0_I4P) then
         err = vtk%finalize()
         call fail(file//': VTK write_piece failed', iostat, iomsg)
         return
      endif

      select case (blk%kind)
      case (BLOCK_RECTILINEAR)
         gx = blk%nodes(lo_i(1):hi_i(1) + 1_I4P, 1)
         gy = blk%nodes(lo_i(2):hi_i(2) + 1_I4P, 2)
         gz = blk%nodes(lo_i(3):hi_i(3) + 1_I4P, 3)
         err = vtk%xml_writer%write_geo(x=gx, y=gy, z=gz)
      case (BLOCK_CURVILINEAR)
         allocate(gx((n(1) + 1_I4P) * (n(2) + 1_I4P) * (n(3) + 1_I4P)))
         allocate(gy(size(gx)), gz(size(gx)))
         idx = 0_I4P
         do k = lo_i(3), hi_i(3) + 1_I4P
            do j = lo_i(2), hi_i(2) + 1_I4P
               do i = lo_i(1), hi_i(1) + 1_I4P
                  idx = idx + 1_I4P
                  gx(idx) = blk%xyz(1, i, j, k)
                  gy(idx) = blk%xyz(2, i, j, k)
                  gz(idx) = blk%xyz(3, i, j, k)
               enddo
            enddo
         enddo
         err = vtk%xml_writer%write_geo(n=size(gx, kind=I4P), x=gx, y=gy, z=gz)
      endselect
      if (err /= 0_I4P) then
         err = vtk%finalize()
         call fail(file//': VTK write_geo failed', iostat, iomsg)
         return
      endif

      if (allocated(mesh%field_names)) then
         if (size(mesh%field_names) > 0) then
            err = vtk%xml_writer%write_dataarray(location='cell', action='open')
            allocate(flat(n(1) * n(2) * n(3)))
            do f = 1_I4P, size(mesh%field_names, kind=I4P)
               if (.not. allocated(blk%fields(f)%v)) cycle
               idx = 0_I4P
               do k = lo_i(3), hi_i(3)
                  do j = lo_i(2), hi_i(2)
                     do i = lo_i(1), hi_i(1)
                        idx = idx + 1_I4P
                        flat(idx) = blk%fields(f)%v(i, j, k)
                     enddo
                  enddo
               enddo
               err = vtk%xml_writer%write_dataarray(data_name=trim(mesh%field_names(f)), x=flat)
               if (err /= 0_I4P) then
                  err = vtk%finalize()
                  call fail(file//': VTK write_dataarray failed for "'//trim(mesh%field_names(f))//'"', iostat, iomsg)
                  return
               endif
            enddo
            err = vtk%xml_writer%write_dataarray(location='cell', action='close')
         endif
      endif

      err = vtk%xml_writer%write_piece()
      if (err == 0_I4P) err = vtk%finalize()
      if (err /= 0_I4P) call fail(file//': VTK finalize failed', iostat, iomsg)
   endassociate
   endsubroutine write_single_block_file

   subroutine write_vtm_mesh(file, mesh, fmt, iostat, iomsg)
   !< Write a multi-block `mesh` as a `.vtm` index referencing per-block `.vti`/`.vtr`/`.vts` files in the same folder.
   character(len=*),              intent(in)  :: file   !< Output `.vtm` path.
   type(mesh_object),             intent(in)  :: mesh   !< Mesh.
   character(len=*),              intent(in)  :: fmt    !< XML encoding.
   integer(I4P),                  intent(out) :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg  !< Error message.
   type(vtm_file)                             :: vtm    !< VTM writer.
   integer(I4P)                               :: nb, b, err, k !< Counters.
   character(len=:), allocatable              :: stem, dir, base, subext, rel_name, full_name !< Paths.
   character(len=16)                          :: suffix !< Block suffix.

   iostat = 0_I4P
   iomsg = ''
   nb = size(mesh%blocks, kind=I4P)
   k = index(file, '.', back=.true.)
   if (k > 1_I4P) then
      stem = file(1:k - 1)
   else
      stem = file
   endif
   k = max(index(stem, '/', back=.true.), index(stem, '\', back=.true.))
   if (k > 0_I4P) then
      dir = stem(1:k)
      base = stem(k + 1:)
   else
      dir = ''
      base = stem
   endif

   err = vtm%initialize(filename=file)
   if (err /= 0_I4P) then
      call fail(file//': cannot create VTM file', iostat, iomsg)
      return
   endif
   do b = 1_I4P, nb
      select case (mesh%blocks(b)%kind)
      case (BLOCK_UNIFORM)
         subext = '.vti'
      case (BLOCK_RECTILINEAR)
         subext = '.vtr'
      case (BLOCK_CURVILINEAR)
         subext = '.vts'
      case default
         err = vtm%finalize()
         call fail(file//': unsupported block kind in VTM export', iostat, iomsg)
         return
      endselect
      write(suffix, '(A,I4.4)') '_b', b
      rel_name = base//trim(suffix)//subext
      full_name = dir//rel_name
      call write_single_block_file(full_name, mesh, b, fmt, iostat, iomsg)
      if (iostat /= 0_I4P) then
         err = vtm%finalize()
         return
      endif
      err = vtm%write_block(filenames=rel_name, names=trim(mesh%blocks(b)%name), name=trim(mesh%blocks(b)%name))
      if (err /= 0_I4P) then
         err = vtm%finalize()
         call fail(file//': VTM write_block failed', iostat, iomsg)
         return
      endif
   enddo
   err = vtm%finalize()
   if (err /= 0_I4P) call fail(file//': VTM finalize failed', iostat, iomsg)
   endsubroutine write_vtm_mesh

   subroutine write_vtkhdf_mesh(file, mesh, iostat, iomsg)
   !< Write `mesh` as a `.vtkhdf` file: single grid, OverlappingAMR (uniform multi-level), or MultiBlockDataSet.
   character(len=*),              intent(in)  :: file   !< Output `.vtkhdf` path.
   type(mesh_object),             intent(in)  :: mesh   !< Mesh.
   integer(I4P),                  intent(out) :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg  !< Error message.
   integer(I4P)                               :: nb     !< Block count.

   iostat = 0_I4P
   iomsg = ''
   nb = size(mesh%blocks, kind=I4P)
   if (nb == 1_I4P) then
      call write_single_block_file(file, mesh, 1_I4P, 'vtkhdf', iostat, iomsg)
      return
   endif
   if (can_write_overlapping_amr(mesh)) then
      call write_vtkhdf_amr(file, mesh, iostat, iomsg)
   else
      call write_vtkhdf_multiblock(file, mesh, iostat, iomsg)
   endif
   endsubroutine write_vtkhdf_mesh

   pure function can_write_overlapping_amr(mesh) result(yes)
   !< Check whether `mesh` satisfies VTKHDF OverlappingAMR requirements (all uniform, non-negative contiguous levels 0..L,
   !< uniform spacing per level, and integer box offsets from global origin).
   type(mesh_object), intent(in) :: mesh       !< Mesh.
   logical                       :: yes        !< Valid OverlappingAMR.
   integer(I4P)                  :: nb, b, lv, max_lv !< Counters.
   real(R8P)                     :: orig(3), hi(3), sp(3), idx(3) !< Geometry.
   logical                       :: seen       !< Level seen.

   yes = .false.
   nb = size(mesh%blocks, kind=I4P)
   if (nb < 1_I4P) return
   max_lv = -1_I4P
   do b = 1_I4P, nb
      if (mesh%blocks(b)%kind /= BLOCK_UNIFORM) return
      if (mesh%blocks(b)%level < 0_I4P) return
      max_lv = max(max_lv, mesh%blocks(b)%level)
   enddo
   call mesh%bounds(orig, hi)
   do lv = 0_I4P, max_lv
      seen = .false.
      do b = 1_I4P, nb
         if (mesh%blocks(b)%level /= lv) cycle
         if (.not. seen) then
            sp = mesh%blocks(b)%spacing
            seen = .true.
         elseif (any(abs(mesh%blocks(b)%spacing - sp) > 1.0e-10_R8P * sp)) then
            return
         endif
         idx = (mesh%blocks(b)%lo - orig) / sp
         if (any(abs(idx - anint(idx)) > 1.0e-6_R8P)) return
         if (any(anint(idx) < -0.5_R8P)) return
      enddo
      if (.not. seen) return
   enddo
   yes = .true.
   endfunction can_write_overlapping_amr

   subroutine write_vtkhdf_amr(file, mesh, iostat, iomsg)
   !< Write a multi-level uniform `mesh` as a VTKHDF 2.0 `OverlappingAMR` file directly via pure-Fortran `HDFor`.
   character(len=*),              intent(in)  :: file   !< Output `.vtkhdf` path.
   type(mesh_object),             intent(in)  :: mesh   !< Mesh.
   integer(I4P),                  intent(out) :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg  !< Error message.
   type(hdf5_file)                            :: h5     !< HDF5 writer.
   type(hdf5_error)                           :: err    !< HDFor error.
   real(R8P)                                  :: orig(3), hi(3), sp(3) !< Domain origin & level spacing.
   integer(I4P)                               :: nb, b, lv, max_lv, f, i, j, k, idx !< Counters.
   integer(I4P)                               :: nboxes, bx, ncells_lv, pos !< Per-level counts.
   integer(I4P)                               :: i0(3), lo_i(3), hi_i(3), n(3) !< Box extents.
   integer(I4P),     allocatable              :: amrbox(:,:) !< Level AMRBox (6, nboxes).
   real(R8P),        allocatable              :: flat(:) !< Flat level cell data.
   character(len=32)                          :: lvgrp   !< Level group path.

   iostat = 0_I4P
   iomsg = ''
   nb = size(mesh%blocks, kind=I4P)
   max_lv = maxval(mesh%blocks%level)
   call mesh%bounds(orig, hi)
   call h5%create(file, err)
   if (err%failed()) then
      call fail(file//': cannot create VTKHDF OverlappingAMR file', iostat, iomsg)
      return
   endif
   call h5%create_group('/VTKHDF', err, track_order=.true.)
   call h5%write('/VTKHDF', 'OverlappingAMR', err, attribute='Type')
   call h5%write('/VTKHDF', [2_I8P, 0_I8P], err, attribute='Version')
   call h5%write('/VTKHDF', orig, err, attribute='Origin')
   call h5%write('/VTKHDF', 'XYZ', err, attribute='GridDescription')
   if (err%failed()) then
      call h5%close(err)
      call fail(file//': VTKHDF OverlappingAMR header write failed', iostat, iomsg)
      return
   endif

   do lv = 0_I4P, max_lv
      sp = 0.0_R8P
      nboxes = 0_I4P
      ncells_lv = 0_I4P
      do b = 1_I4P, nb
         if (mesh%blocks(b)%level /= lv) cycle
         if (nboxes == 0_I4P) sp = mesh%blocks(b)%spacing
         nboxes = nboxes + 1_I4P
         ncells_lv = ncells_lv + product(mesh%blocks(b)%cells)
      enddo
      write(lvgrp, '(A,I0)') '/VTKHDF/Level', lv
      call h5%create_group(trim(lvgrp), err, track_order=.true.)
      call h5%write(trim(lvgrp), sp, err, attribute='Spacing')
      if (allocated(amrbox)) deallocate(amrbox)
      allocate(amrbox(6, nboxes))
      bx = 0_I4P
      do b = 1_I4P, nb
         if (mesh%blocks(b)%level /= lv) cycle
         bx = bx + 1_I4P
         i0 = nint((mesh%blocks(b)%lo - orig) / sp, I4P)
         n = mesh%blocks(b)%cells
         amrbox(:, bx) = [i0(1), i0(1) + n(1) - 1_I4P, i0(2), i0(2) + n(2) - 1_I4P, i0(3), i0(3) + n(3) - 1_I4P]
      enddo
      call h5%write(trim(lvgrp)//'/AMRBox', amrbox, err)
      if (err%failed()) then
         call h5%close(err)
         call fail(file//': VTKHDF OverlappingAMR AMRBox write failed', iostat, iomsg)
         return
      endif

      if (allocated(mesh%field_names)) then
         if (size(mesh%field_names) > 0) then
            call h5%create_group(trim(lvgrp)//'/CellData', err, track_order=.true.)
            if (allocated(flat)) deallocate(flat)
            allocate(flat(ncells_lv))
            do f = 1_I4P, size(mesh%field_names, kind=I4P)
               pos = 0_I4P
               do b = 1_I4P, nb
                  if (mesh%blocks(b)%level /= lv) cycle
                  associate(blk => mesh%blocks(b))
                     lo_i = blk%ghosts(1, :) + 1_I4P
                     hi_i = blk%ghosts(1, :) + blk%cells
                     if (allocated(blk%fields(f)%v)) then
                        do k = lo_i(3), hi_i(3)
                           do j = lo_i(2), hi_i(2)
                              do i = lo_i(1), hi_i(1)
                                 pos = pos + 1_I4P
                                 flat(pos) = blk%fields(f)%v(i, j, k)
                              enddo
                           enddo
                        enddo
                     else
                        idx = product(blk%cells)
                        flat(pos + 1_I4P:pos + idx) = 0.0_R8P
                        pos = pos + idx
                     endif
                  endassociate
               enddo
               call h5%write(trim(lvgrp)//'/CellData/'//trim(mesh%field_names(f)), flat, err)
               if (err%failed()) then
                  call h5%close(err)
                  call fail(file//': VTKHDF OverlappingAMR CellData write failed', iostat, iomsg)
                  return
               endif
            enddo
         endif
      endif
   enddo
   call h5%close(err)
   if (err%failed()) call fail(file//': VTKHDF OverlappingAMR close failed', iostat, iomsg)
   endsubroutine write_vtkhdf_amr

   subroutine write_vtkhdf_multiblock(file, mesh, iostat, iomsg)
   !< Write a heterogeneous multi-block `mesh` as a single VTKHDF `MultiBlockDataSet` file.
   character(len=*),              intent(in)  :: file   !< Output `.vtkhdf` path.
   type(mesh_object),             intent(in)  :: mesh   !< Mesh.
   integer(I4P),                  intent(out) :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg  !< Error message.
   type(vtm_file)                             :: vtm    !< VTKHDF composite writer.
   integer(I4P)                               :: nb, b, err, unit, ios !< Counters.
   character(len=:), allocatable              :: tmp    !< Temporary block `.vtkhdf`.
   character(len=24)                          :: btag   !< Safe VTKHDF dataset name.

   iostat = 0_I4P
   iomsg = ''
   nb = size(mesh%blocks, kind=I4P)
   err = vtm%initialize(filename=file, format='vtkhdf')
   if (err /= 0_I4P) then
      call fail(file//': cannot create VTKHDF MultiBlockDataSet', iostat, iomsg)
      return
   endif
   do b = 1_I4P, nb
      write(btag, '(A,I0)') 'block_', b
      tmp = file//'.'//trim(btag)//'.tmp.vtkhdf'
      call write_single_block_file(tmp, mesh, b, 'vtkhdf', iostat, iomsg)
      if (iostat /= 0_I4P) then
         err = vtm%finalize()
         return
      endif
      err = vtm%write_block(filenames=tmp, names=sanitize_vtkhdf_name(trim(mesh%blocks(b)%name), trim(btag)), &
                            name=sanitize_vtkhdf_name(trim(mesh%blocks(b)%name), trim(btag)))
      open(newunit=unit, file=tmp, status='old', iostat=ios)
      if (ios == 0_I4P) close(unit, status='delete')
      if (err /= 0_I4P) then
         err = vtm%finalize()
         call fail(file//': VTKHDF MultiBlockDataSet write_block failed', iostat, iomsg)
         return
      endif
   enddo
   err = vtm%finalize()
   if (err /= 0_I4P) call fail(file//': VTKHDF MultiBlockDataSet finalize failed', iostat, iomsg)
   endsubroutine write_vtkhdf_multiblock

   !--- Utility helpers -------------------------------------------------------------------------------------------------

   subroutine merge_meshes(parts, mesh, iostat, iomsg)
   !< Concatenate blocks and common fields of `parts(:)` into a single `mesh_object`.
   type(mesh_object),             intent(in)    :: parts(:) !< Sub-meshes.
   type(mesh_object),             intent(inout) :: mesh     !< Combined mesh.
   integer(I4P),                  intent(out)   :: iostat   !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg    !< Error message.
   integer(I4P)                                 :: np, total, p, b, out_b, f, pf !< Counters.
   character(len=MESH_NAME_LEN),  allocatable   :: fnames(:) !< Field names.
   logical                                      :: nax(3)   !< Null axes.
   real(R8P)                                    :: mtime    !< Time.
   integer(I8P)                                 :: miter    !< Iteration.
   character(len=MESH_NAME_LEN)                 :: bname    !< Unique block name.

   iostat = 0_I4P
   iomsg = ''
   np = size(parts, kind=I4P)
   total = 0_I4P
   do p = 1_I4P, np
      if (allocated(parts(p)%blocks)) total = total + size(parts(p)%blocks, kind=I4P)
   enddo
   if (total < 1_I4P) then
      call fail('VTK composite: no blocks loaded', iostat, iomsg)
      return
   endif
   if (allocated(parts(1)%field_names)) then
      fnames = parts(1)%field_names
   else
      allocate(fnames(0))
   endif
   nax = parts(1)%null_axis
   mtime = parts(1)%time
   miter = parts(1)%iteration
   call mesh%init(total, fnames, null_axis=nax, time=mtime, iteration=miter)

   out_b = 0_I4P
   do p = 1_I4P, np
      if (.not. allocated(parts(p)%blocks)) cycle
      do b = 1_I4P, size(parts(p)%blocks, kind=I4P)
         out_b = out_b + 1_I4P
         mesh%blocks(out_b) = parts(p)%blocks(b)
         ! Ensure block names are unique across merged parts
         if (np > 1_I4P) then
            write(bname, '(A,I0,A,A)') 'p', p, '_', trim(parts(p)%blocks(b)%name)
            mesh%blocks(out_b)%name = bname
         endif
         if (allocated(mesh%blocks(out_b)%fields)) deallocate(mesh%blocks(out_b)%fields)
         allocate(mesh%blocks(out_b)%fields(size(fnames)))
         do f = 1_I4P, size(fnames, kind=I4P)
            pf = parts(p)%field_index(trim(fnames(f)))
            if (pf > 0_I4P) then
               if (allocated(parts(p)%blocks(b)%fields(pf)%v)) then
                  mesh%blocks(out_b)%fields(f)%v = parts(p)%blocks(b)%fields(pf)%v
               endif
            endif
         enddo
      enddo
   enddo
   endsubroutine merge_meshes

   pure subroutine pad_degenerate_axis(coords, faces)
   !< Convert a 1-node VTK axis `[c]` into 2 cell faces `[c - 0.5, c + 0.5]`; pass multi-node axes through unchanged.
   real(R8P),              intent(in)  :: coords(:) !< VTK axis coordinates.
   real(R8P), allocatable, intent(out) :: faces(:)  !< Cell face coordinates (>= 2).

   if (size(coords) == 1) then
      allocate(faces(2))
      faces(1) = coords(1) - 0.5_R8P
      faces(2) = coords(1) + 0.5_R8P
   else
      allocate(faces(size(coords)))
      faces = coords
   endif
   endsubroutine pad_degenerate_axis

   pure function resolve_relative(parent, child) result(path)
   !< Resolve `child` relative to the directory of `parent` unless `child` is already absolute.
   character(len=*), intent(in)  :: parent !< Parent file path.
   character(len=*), intent(in)  :: child  !< Child relative or absolute path.
   character(len=:), allocatable :: path   !< Resolved path.
   integer(I4P)                  :: k      !< Last separator.

   if (len(child) > 0) then
      if (child(1:1) == '/' .or. child(1:1) == '\') then
         path = child
         return
      endif
   endif
   k = max(index(parent, '/', back=.true.), index(parent, '\', back=.true.))
   if (k > 0_I4P) then
      path = parent(1:k)//child
   else
      path = child
   endif
   endfunction resolve_relative

   pure function lower_ext(file) result(ext)
   !< Return the lower-case extension (including leading `.`) of `file`, or `''` if none.
   character(len=*), intent(in)  :: file !< File path.
   character(len=:), allocatable :: ext  !< Lower-case extension.
   integer(I4P)                  :: dot, slash, i, ic !< Positions, ASCII code.
   character(len=:), allocatable :: trimmed !< Trimmed path.

   trimmed = trim(file)
   dot = index(trimmed, '.', back=.true.)
   slash = max(index(trimmed, '/', back=.true.), index(trimmed, '\', back=.true.))
   if (dot <= slash .or. dot == 0_I4P) then
      ext = ''
      return
   endif
   ext = trimmed(dot:)
   do i = 1_I4P, len(ext, kind=I4P)
      ic = iachar(ext(i:i))
      if (ic >= iachar('A') .and. ic <= iachar('Z')) ext(i:i) = achar(ic + 32_I4P)
   enddo
   endfunction lower_ext

   pure function sanitize_vtkhdf_name(name, fallback) result(clean)
   !< Make a VTKHDF-safe name (no `/`, `.`, or empty).
   character(len=*), intent(in)  :: name     !< Candidate name.
   character(len=*), intent(in)  :: fallback !< Fallback if empty.
   character(len=:), allocatable :: clean    !< Sanitized name.
   integer(I4P)                  :: i        !< Counter.

   clean = trim(adjustl(name))
   if (len(clean) == 0) clean = trim(adjustl(fallback))
   do i = 1_I4P, len(clean, kind=I4P)
      if (clean(i:i) == '/' .or. clean(i:i) == '.' .or. clean(i:i) == ' ') clean(i:i) = '_'
   enddo
   endfunction sanitize_vtkhdf_name

   pure subroutine fail(message, iostat, iomsg)
   !< Set an error.
   character(len=*),              intent(in)  :: message !< Message.
   integer(I4P),                  intent(out) :: iostat  !< 1.
   character(len=:), allocatable, intent(out) :: iomsg   !< Message.

   iostat = 1_I4P
   iomsg = message
   endsubroutine fail

   !--- UnstructuredGrid VTK XML (.vtu/.pvtu/.vtm/.pvd) & VTKHDF readers and writers ------------------------------------

   recursive subroutine read_vtk_unstructured(file, mesh, iostat, iomsg, step, dataset)
   !< Read a `.vtu`, `.pvtu`, `.vtkhdf` (`UnstructuredGrid`), `.vtm`, or `.pvd`/`.series` dataset into
   !< `unstructured_mesh_object` using pure-Fortran VTKFortran (FoXy + HDFor, zero C `libhdf5`/`libz`).
   character(len=*),              intent(in)           :: file    !< Input file path.
   type(unstructured_mesh_object), intent(inout)       :: mesh    !< Output unstructured mesh.
   integer(I4P),                  intent(out)          :: iostat  !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg   !< Error message.
   integer(I4P),                  intent(in), optional :: step    !< 1-based time step (<=0 or absent: last).
   character(len=*),              intent(in), optional :: dataset !< Dataset path inside VTKHDF composite.
   character(len=:), allocatable                       :: ext     !< Lower-case extension.
   logical                                             :: exists  !< File exists.

   iostat = 0_I4P
   iomsg = ''
   inquire(file=trim(file), exist=exists)
   if (.not. exists) then
      call fail(trim(file)//': no such file', iostat, iomsg)
      return
   endif
   ext = lower_ext(file)
   select case (ext)
   case ('.pvd', '.series')
      call read_pvd_unstructured(trim(file), mesh, iostat, iomsg, step=step)
   case ('.vtm')
      call read_vtm_unstructured(trim(file), mesh, iostat, iomsg, step=step)
   case ('.pvtu')
      call read_pvtu_pieces(trim(file), mesh, iostat, iomsg)
   case ('.vtu', '.vtkhdf')
      call read_single_unstructured(trim(file), mesh, iostat, iomsg, step=step, dataset=dataset)
   case default
      call fail(trim(file)//': unsupported unstructured VTK extension "'//ext//'"', iostat, iomsg)
   endselect
   endsubroutine read_vtk_unstructured

   recursive subroutine read_pvd_unstructured(file, mesh, iostat, iomsg, step)
   !< Read one time step of an unstructured `.pvd` / `.series` collection.
   character(len=*),               intent(in)           :: file   !< Collection path.
   type(unstructured_mesh_object), intent(inout)        :: mesh   !< Output mesh.
   integer(I4P),                   intent(out)          :: iostat !< 0 on success.
   character(len=:), allocatable,  intent(out)          :: iomsg  !< Error message.
   integer(I4P),                   intent(in), optional :: step   !< 1-based time step.
   type(pvd_file)                                       :: pvd    !< PVD reader.
   real(R8P),                      allocatable          :: times(:)  !< Timesteps.
   character(len=:),               allocatable          :: dfiles(:) !< Dataset paths.
   integer(I4P)                                         :: err, idx, n !< Status, index, count.
   character(len=:),               allocatable          :: target !< Resolved path.

   iostat = 0_I4P
   iomsg = ''
   err = pvd%initialize(filename=file, action='read')
   if (err /= 0_I4P) then
      call fail(file//': cannot read VTK collection', iostat, iomsg)
      return
   endif
   err = pvd%get_datasets(timestep=times, file=dfiles)
   if (err /= 0_I4P .or. .not. allocated(dfiles)) then
      err = pvd%finalize()
      call fail(file//': collection has no datasets', iostat, iomsg)
      return
   endif
   n = size(dfiles, kind=I4P)
   if (n < 1_I4P) then
      err = pvd%finalize()
      call fail(file//': collection is empty', iostat, iomsg)
      return
   endif
   idx = n
   if (present(step)) then
      if (step > 0_I4P) idx = step
   endif
   if (idx < 1_I4P .or. idx > n) then
      err = pvd%finalize()
      call fail(file//': step '//int_str(int(idx, I8P))//' out of range 1..'//int_str(int(n, I8P)), iostat, iomsg)
      return
   endif
   target = resolve_relative(file, trim(dfiles(idx)))
   err = pvd%finalize()
   call read_vtk_unstructured(target, mesh, iostat, iomsg)
   if (iostat /= 0_I4P) return
   mesh%time = times(idx)
   mesh%iteration = int(idx, I8P)
   endsubroutine read_pvd_unstructured

   recursive subroutine read_vtm_unstructured(file, mesh, iostat, iomsg, step)
   !< Read a `.vtm` or VTKHDF `MultiBlockDataSet` containing unstructured grids and merge into `mesh`.
   character(len=*),               intent(in)           :: file   !< Composite path.
   type(unstructured_mesh_object), intent(inout)        :: mesh   !< Output mesh.
   integer(I4P),                   intent(out)          :: iostat !< 0 on success.
   character(len=:), allocatable,  intent(out)          :: iomsg  !< Error message.
   integer(I4P),                   intent(in), optional :: step   !< 1-based step.
   type(vtm_file)                                       :: vtm    !< Composite reader.
   character(len=:),               allocatable          :: kinds(:), names(:), efiles(:) !< Entries.
   type(unstructured_mesh_object), allocatable          :: parts(:) !< Sub-meshes.
   integer(I4P)                                         :: err, ne, np, k !< Counters.
   logical                                              :: is_hdf !< VTKHDF composite flag.

   iostat = 0_I4P
   iomsg = ''
   is_hdf = lower_ext(file) == '.vtkhdf'
   err = vtm%initialize(filename=file, action='read')
   if (err /= 0_I4P) then
      call fail(file//': cannot read VTK composite file', iostat, iomsg)
      return
   endif
   err = vtm%get_entries(kind=kinds, name=names, file=efiles)
   if (err /= 0_I4P .or. .not. allocated(kinds)) then
      err = vtm%finalize()
      call fail(file//': composite has no entries', iostat, iomsg)
      return
   endif
   ne = size(kinds, kind=I4P)
   np = 0_I4P
   do k = 1_I4P, ne
      if (trim(kinds(k)) == 'dataset' .and. len_trim(efiles(k)) > 0) np = np + 1_I4P
   enddo
   if (np == 0_I4P) then
      err = vtm%finalize()
      call fail(file//': composite has no dataset files', iostat, iomsg)
      return
   endif
   allocate(parts(np))
   np = 0_I4P
   do k = 1_I4P, ne
      if (trim(kinds(k)) /= 'dataset' .or. len_trim(efiles(k)) == 0) cycle
      np = np + 1_I4P
      if (is_hdf) then
         call read_single_unstructured(file, parts(np), iostat, iomsg, step=step, dataset=trim(efiles(k)))
      else
         call read_vtk_unstructured(resolve_relative(file, trim(efiles(k))), parts(np), iostat, iomsg, step=step)
      endif
      if (iostat /= 0_I4P) then
         err = vtm%finalize()
         return
      endif
   enddo
   err = vtm%finalize()
   call merge_unstructured_meshes(parts, mesh, iostat, iomsg)
   endsubroutine read_vtm_unstructured

   recursive subroutine read_pvtu_pieces(file, mesh, iostat, iomsg)
   !< Read a parallel `.pvtu` file by loading each referenced `.vtu` piece and merging into `mesh`.
   character(len=*),               intent(in)    :: file   !< `.pvtu` path.
   type(unstructured_mesh_object), intent(inout) :: mesh   !< Output mesh.
   integer(I4P),                   intent(out)   :: iostat !< 0 on success.
   character(len=:), allocatable,  intent(out)   :: iomsg  !< Error message.
   type(pvtk_file)                               :: pvtk   !< Parallel VTK reader.
   character(len=:),               allocatable   :: sources(:) !< Piece paths.
   type(unstructured_mesh_object), allocatable   :: parts(:)   !< Piece meshes.
   integer(I4P)                                  :: err, np, k !< Counters.

   iostat = 0_I4P
   iomsg = ''
   err = pvtk%initialize(filename=file, action='read')
   if (err /= 0_I4P) then
      call fail(file//': cannot read .pvtu file', iostat, iomsg)
      return
   endif
   err = pvtk%xml_reader%get_sources(sources)
   if (err /= 0_I4P .or. .not. allocated(sources)) then
      err = pvtk%finalize()
      call fail(file//': .pvtu lists no piece sources', iostat, iomsg)
      return
   endif
   np = size(sources, kind=I4P)
   if (np < 1_I4P) then
      err = pvtk%finalize()
      call fail(file//': .pvtu has no pieces', iostat, iomsg)
      return
   endif
   allocate(parts(np))
   do k = 1_I4P, np
      call read_vtk_unstructured(resolve_relative(file, trim(sources(k))), parts(k), iostat, iomsg)
      if (iostat /= 0_I4P) then
         err = pvtk%finalize()
         return
      endif
   enddo
   err = pvtk%finalize()
   call merge_unstructured_meshes(parts, mesh, iostat, iomsg)
   endsubroutine read_pvtu_pieces

   recursive subroutine read_single_unstructured(file, mesh, iostat, iomsg, step, dataset)
   !< Read a single `.vtu` or `.vtkhdf` (`UnstructuredGrid`, single- or multi-partition, static or time series).
   character(len=*),               intent(in)           :: file    !< File path.
   type(unstructured_mesh_object), intent(inout)        :: mesh    !< Output mesh.
   integer(I4P),                   intent(out)          :: iostat  !< 0 on success.
   character(len=:), allocatable,  intent(out)          :: iomsg   !< Error message.
   integer(I4P),                   intent(in), optional :: step    !< 1-based time step.
   character(len=*),               intent(in), optional :: dataset !< Dataset inside VTKHDF composite.
   type(vtk_file)                                       :: vtk     !< Reader.
   character(len=:),               allocatable          :: topology !< Topology string.
   real(R8P),                      allocatable          :: times(:), fd_t(:) !< Time arrays.
   type(unstructured_mesh_object), allocatable          :: parts(:) !< Multi-piece meshes.
   integer(I4P)                                         :: err, sidx, nsteps, np, p !< Counters.
   real(R8P)                                            :: mtime   !< Physical time.
   integer(I8P)                                         :: miter   !< Iteration.

   iostat = 0_I4P
   iomsg = ''
   if (present(dataset)) then
      err = vtk%initialize(filename=file, action='read', dataset=dataset)
   else
      err = vtk%initialize(filename=file, action='read')
   endif
   if (err /= 0_I4P) then
      if (lower_ext(file) == '.vtkhdf' .and. .not. present(dataset)) then
         call read_vtm_unstructured(file, mesh, iostat, iomsg, step=step)
         return
      endif
      call fail(file//': cannot read VTK unstructured file (error '//int_str(int(err, I8P))//')', iostat, iomsg)
      return
   endif

   mtime = ieee_value(1.0_R8P, ieee_quiet_nan)
   miter = -1_I8P
   err = vtk%xml_reader%get_steps(times=times)
   if (err == 0_I4P .and. allocated(times)) then
      nsteps = size(times, kind=I4P)
      if (nsteps > 0_I4P) then
         sidx = nsteps
         if (present(step)) then
            if (step > 0_I4P) sidx = step
         endif
         if (sidx < 1_I4P .or. sidx > nsteps) then
            err = vtk%finalize()
            call fail(file//': step '//int_str(int(sidx, I8P))//' out of range 1..'//int_str(int(nsteps, I8P)), &
                      iostat, iomsg)
            return
         endif
         err = vtk%xml_reader%set_step(step=sidx)
         if (err /= 0_I4P) then
            err = vtk%finalize()
            call fail(file//': cannot select time step '//int_str(int(sidx, I8P)), iostat, iomsg)
            return
         endif
         mtime = times(sidx)
         miter = int(sidx, I8P)
      endif
   endif

   err = vtk%xml_reader%get_info(mesh_topology=topology, npieces=np)
   if (err /= 0_I4P .or. .not. allocated(topology)) then
      err = vtk%finalize()
      call fail(file//': cannot query VTK topology', iostat, iomsg)
      return
   endif
   if (trim(topology) /= 'UnstructuredGrid') then
      err = vtk%finalize()
      call fail(file//': expected UnstructuredGrid topology, got "'//trim(topology)//'"', iostat, iomsg)
      return
   endif

   if (ieee_is_nan(mtime)) then
      err = vtk%xml_reader%read_dataarray(location='field', data_name='TimeValue', x=fd_t)
      if (err == 0_I4P .and. allocated(fd_t)) then
         if (size(fd_t) >= 1) mtime = fd_t(1)
      endif
   endif

   np = max(np, 1_I4P)
   if (np == 1_I4P) then
      call read_unstructured_piece(vtk, file, 1_I4P, mtime, miter, mesh, iostat, iomsg)
   else
      allocate(parts(np))
      do p = 1_I4P, np
         call read_unstructured_piece(vtk, file, p, mtime, miter, parts(p), iostat, iomsg)
         if (iostat /= 0_I4P) then
            err = vtk%finalize()
            return
         endif
      enddo
      call merge_unstructured_meshes(parts, mesh, iostat, iomsg)
   endif
   err = vtk%finalize()
   endsubroutine read_single_unstructured

   subroutine read_unstructured_piece(vtk, file, piece, mtime, miter, mesh, iostat, iomsg)
   !< Load piece `piece` of an open `UnstructuredGrid` reader into `mesh` (points, connectivity, PointData, CellData).
   type(vtk_file),                 intent(inout) :: vtk    !< Open reader.
   character(len=*),               intent(in)    :: file   !< File path for diagnostics.
   integer(I4P),                   intent(in)    :: piece  !< 1-based piece/partition index.
   real(R8P),                      intent(in)    :: mtime  !< Time.
   integer(I8P),                   intent(in)    :: miter  !< Iteration.
   type(unstructured_mesh_object), intent(inout) :: mesh   !< Output mesh.
   integer(I4P),                   intent(out)   :: iostat !< 0 on success.
   character(len=:), allocatable,  intent(out)   :: iomsg  !< Error message.
   real(R8P),        allocatable                 :: rx(:), ry(:), rz(:), xyz(:,:) !< Coordinates.
   integer(I4P),     allocatable                 :: conn0(:), off0(:), ctypes(:)  !< Connectivity.
   integer(I1P),     allocatable                 :: ct1(:)  !< 1-byte VTK cell types.
   integer(I4P)                                  :: err, npts, i !< Counters.

   iostat = 0_I4P
   iomsg = ''
   err = vtk%xml_reader%read_geo(x=rx, y=ry, z=rz, piece=piece)
   if (err /= 0_I4P .or. .not. allocated(rx)) then
      call fail(file//': cannot read UnstructuredGrid points for piece '//int_str(int(piece, I8P)), iostat, iomsg)
      return
   endif
   npts = size(rx, kind=I4P)
   allocate(xyz(3, npts))
   do i = 1_I4P, npts
      xyz(1, i) = rx(i)
      xyz(2, i) = ry(i)
      xyz(3, i) = rz(i)
   enddo
   err = vtk%xml_reader%read_connectivity(connectivity=conn0, offset=off0, cell_type=ct1, piece=piece)
   if (err /= 0_I4P .or. .not. allocated(conn0) .or. .not. allocated(off0) .or. .not. allocated(ct1)) then
      call fail(file//': cannot read UnstructuredGrid connectivity for piece '//int_str(int(piece, I8P)), iostat, iomsg)
      return
   endif
   allocate(ctypes(size(ct1)))
   do i = 1_I4P, size(ct1, kind=I4P)
      ctypes(i) = int(ct1(i), I4P)
      if (ctypes(i) < 0_I4P) ctypes(i) = ctypes(i) + 256_I4P
   enddo
   call mesh%init_vtk(xyz=xyz, conn0=conn0, offsets0=off0, cell_types=ctypes, &
                      time=mtime, iteration=miter, iostat=iostat, iomsg=iomsg)
   if (iostat /= 0_I4P) return

   call load_unstructured_arrays(vtk, mesh, piece, 'node', iostat, iomsg)
   if (iostat /= 0_I4P) return
   call load_unstructured_arrays(vtk, mesh, piece, 'cell', iostat, iomsg)
   endsubroutine read_unstructured_piece

   subroutine load_unstructured_arrays(vtk, mesh, piece, loc, iostat, iomsg)
   !< Load all scalar and multi-component arrays at `loc` ('node' or 'cell') into `mesh`.
   type(vtk_file),                 intent(inout) :: vtk    !< Open reader.
   type(unstructured_mesh_object), intent(inout) :: mesh   !< Target mesh.
   integer(I4P),                   intent(in)    :: piece  !< Piece index.
   character(len=*),               intent(in)    :: loc    !< 'node' or 'cell'.
   integer(I4P),                   intent(out)   :: iostat !< 0 on success.
   character(len=:), allocatable,  intent(out)   :: iomsg  !< Error message.
   character(len=:), allocatable                 :: raw(:) !< Array names.
   real(R8P),        allocatable                 :: v1d(:), v2d(:,:) !< Read buffers.
   integer(I4P)                                  :: err, k, c, nc !< Counters.
   integer(I8P)                                  :: nt     !< Tuple count.
   character(len=MESH_NAME_LEN)                  :: fname  !< Scalar name.

   iostat = 0_I4P
   iomsg = ''
   err = vtk%xml_reader%get_dataarray_names(location=loc, names=raw, piece=piece)
   if (err /= 0_I4P .or. .not. allocated(raw)) return
   do k = 1_I4P, size(raw, kind=I4P)
      err = vtk%xml_reader%get_dataarray_info(location=loc, data_name=trim(raw(k)), n_components=nc, n_tuples=nt, &
                                              piece=piece)
      if (err /= 0_I4P .or. nc < 1_I4P) cycle
      if (nc == 1_I4P) then
         err = vtk%xml_reader%read_dataarray(location=loc, data_name=trim(raw(k)), x=v1d, piece=piece)
         if (err /= 0_I4P .or. .not. allocated(v1d)) then
            call fail('VTK unstructured: cannot read array "'//trim(raw(k))//'"', iostat, iomsg)
            return
         endif
         if (loc == 'node') then
            call mesh%set_point_field(trim(raw(k)), v1d, iostat=iostat, iomsg=iomsg)
         else
            call mesh%set_cell_field(trim(raw(k)), v1d, iostat=iostat, iomsg=iomsg)
         endif
         if (iostat /= 0_I4P) return
      else
         err = vtk%xml_reader%read_dataarray(location=loc, data_name=trim(raw(k)), x=v2d, piece=piece)
         if (err /= 0_I4P .or. .not. allocated(v2d)) then
            call fail('VTK unstructured: cannot read vector array "'//trim(raw(k))//'"', iostat, iomsg)
            return
         endif
         do c = 1_I4P, nc
            fname = trim(raw(k))//'_'//int_str(int(c, I8P))
            if (loc == 'node') then
               call mesh%set_point_field(trim(fname), v2d(c, :), iostat=iostat, iomsg=iomsg)
            else
               call mesh%set_cell_field(trim(fname), v2d(c, :), iostat=iostat, iomsg=iomsg)
            endif
            if (iostat /= 0_I4P) return
         enddo
      endif
   enddo
   endsubroutine load_unstructured_arrays

   subroutine merge_unstructured_meshes(parts, mesh, iostat, iomsg)
   !< Concatenate multiple `unstructured_mesh_object` pieces into a single mesh preserving exact counts and fields.
   type(unstructured_mesh_object), intent(in)    :: parts(:) !< Input pieces.
   type(unstructured_mesh_object), intent(inout) :: mesh     !< Merged mesh.
   integer(I4P),                   intent(out)   :: iostat   !< 0 on success.
   character(len=:), allocatable,  intent(out)   :: iomsg    !< Error message.
   integer(I4P)                                  :: np_pieces, p, tot_pts, tot_cells, tot_conn !< Totals.
   integer(I4P)                                  :: pt_off, cell_off, conn_off, f, idx, c, k !< Offsets.
   real(R8P),        allocatable                 :: xyz(:,:), pvals(:), cvals(:) !< Combined arrays.
   integer(I4P),     allocatable                 :: conn(:), cstart(:), ctypes(:) !< Combined topology.

   iostat = 0_I4P
   iomsg = ''
   np_pieces = size(parts, kind=I4P)
   if (np_pieces < 1_I4P) then
      call fail('VTK unstructured merge: no pieces provided', iostat, iomsg)
      return
   endif
   if (np_pieces == 1_I4P) then
      mesh = parts(1)
      return
   endif

   tot_pts   = 0_I4P
   tot_cells = 0_I4P
   tot_conn  = 0_I4P
   do p = 1_I4P, np_pieces
      tot_pts   = tot_pts   + parts(p)%n_points
      tot_cells = tot_cells + parts(p)%n_cells
      if (allocated(parts(p)%conn)) tot_conn = tot_conn + size(parts(p)%conn, kind=I4P)
   enddo
   if (tot_pts < 3_I4P .or. tot_cells < 1_I4P) then
      call fail('VTK unstructured merge: empty pieces', iostat, iomsg)
      return
   endif

   allocate(xyz(3, tot_pts), conn(tot_conn), cstart(tot_cells + 1_I4P), ctypes(tot_cells))
   pt_off   = 0_I4P
   cell_off = 0_I4P
   conn_off = 0_I4P
   do p = 1_I4P, np_pieces
      if (parts(p)%n_points > 0_I4P) then
         xyz(:, pt_off + 1_I4P:pt_off + parts(p)%n_points) = parts(p)%xyz
      endif
      do c = 1_I4P, parts(p)%n_cells
         ctypes(cell_off + c) = parts(p)%cell_types(c)
         cstart(cell_off + c) = conn_off + parts(p)%cell_start(c)
      enddo
      if (allocated(parts(p)%conn)) then
         do k = 1_I4P, size(parts(p)%conn, kind=I4P)
            conn(conn_off + k) = parts(p)%conn(k) + pt_off
         enddo
         conn_off = conn_off + size(parts(p)%conn, kind=I4P)
      endif
      pt_off   = pt_off   + parts(p)%n_points
      cell_off = cell_off + parts(p)%n_cells
   enddo
   cstart(tot_cells + 1_I4P) = conn_off + 1_I4P

   call mesh%init(xyz=xyz, conn=conn, cell_start=cstart, cell_types=ctypes, &
                  time=parts(1)%time, iteration=parts(1)%iteration, iostat=iostat, iomsg=iomsg)
   if (iostat /= 0_I4P) return

   if (allocated(parts(1)%point_field_names)) then
      allocate(pvals(tot_pts))
      do f = 1_I4P, size(parts(1)%point_field_names, kind=I4P)
         pvals = 0.0_R8P
         pt_off = 0_I4P
         do p = 1_I4P, np_pieces
            idx = parts(p)%point_field_index(parts(1)%point_field_names(f))
            if (idx > 0_I4P) pvals(pt_off + 1_I4P:pt_off + parts(p)%n_points) = parts(p)%point_fields(idx)%v
            pt_off = pt_off + parts(p)%n_points
         enddo
         call mesh%set_point_field(trim(parts(1)%point_field_names(f)), pvals, &
                                   units=trim(parts(1)%point_field_units(f)), iostat=iostat, iomsg=iomsg)
         if (iostat /= 0_I4P) return
      enddo
   endif

   if (allocated(parts(1)%cell_field_names)) then
      allocate(cvals(tot_cells))
      do f = 1_I4P, size(parts(1)%cell_field_names, kind=I4P)
         cvals = 0.0_R8P
         cell_off = 0_I4P
         do p = 1_I4P, np_pieces
            idx = parts(p)%cell_field_index(parts(1)%cell_field_names(f))
            if (idx > 0_I4P) cvals(cell_off + 1_I4P:cell_off + parts(p)%n_cells) = parts(p)%cell_fields(idx)%v
            cell_off = cell_off + parts(p)%n_cells
         enddo
         call mesh%set_cell_field(trim(parts(1)%cell_field_names(f)), cvals, &
                                  units=trim(parts(1)%cell_field_units(f)), iostat=iostat, iomsg=iomsg)
         if (iostat /= 0_I4P) return
      enddo
   endif
   endsubroutine merge_unstructured_meshes

   subroutine write_vtk_unstructured(file, mesh, iostat, iomsg, format, compressor)
   !< Write `unstructured_mesh_object` to a `.vtu`, `.pvtu`, or `.vtkhdf` (`UnstructuredGrid`) file.
   character(len=*),               intent(in)           :: file       !< Output file path.
   type(unstructured_mesh_object), intent(in)           :: mesh       !< Unstructured mesh.
   integer(I4P),                   intent(out)          :: iostat     !< 0 on success.
   character(len=:), allocatable,  intent(out)          :: iomsg      !< Error message.
   character(len=*),               intent(in), optional :: format     !< XML format ('binary', 'ascii', 'raw').
   character(len=*),               intent(in), optional :: compressor !< Optional compressor ('zlib').
   character(len=:), allocatable                        :: ext, fmt   !< Extension, format.
   type(unstructured_mesh_object)                       :: single(1)  !< Single-piece wrapper for `.pvtu`.

   iostat = 0_I4P
   iomsg = ''
   if (mesh%n_points < 3_I4P .or. mesh%n_cells < 1_I4P) then
      call fail('write_vtk_unstructured: mesh is empty', iostat, iomsg)
      return
   endif
   fmt = 'binary'
   if (present(format)) then
      if (len_trim(format) > 0) fmt = trim(adjustl(format))
   endif
   ext = lower_ext(file)
   select case (ext)
   case ('.vtu')
      call write_single_unstructured_file(trim(file), mesh, fmt, iostat, iomsg, compressor=compressor)
   case ('.vtkhdf')
      single(1) = mesh
      call write_vtkhdf_unstructured_hdfor(trim(file), single, [mesh%time], .false., iostat, iomsg, compressor=compressor)
   case ('.pvtu')
      single(1) = mesh
      call write_pvtu_unstructured(trim(file), single, iostat, iomsg, format=fmt, compressor=compressor)
   case default
      call fail(trim(file)//': unsupported unstructured VTK output extension "'//ext//'"', iostat, iomsg)
   endselect
   endsubroutine write_vtk_unstructured

   subroutine write_pvtu_unstructured(file, pieces, iostat, iomsg, format, compressor)
   !< Write a parallel `.pvtu` header and one `.vtu` file per piece beside it.
   character(len=*),               intent(in)           :: file       !< Output `.pvtu` path.
   type(unstructured_mesh_object), intent(in)           :: pieces(:)  !< Unstructured mesh pieces.
   integer(I4P),                   intent(out)          :: iostat     !< 0 on success.
   character(len=:), allocatable,  intent(out)          :: iomsg      !< Error message.
   character(len=*),               intent(in), optional :: format     !< Piece XML format ('binary', 'ascii', 'raw').
   character(len=*),               intent(in), optional :: compressor !< Optional compressor ('zlib').
   type(pvtk_file)                                      :: pvtk       !< Parallel VTK writer.
   character(len=:), allocatable                        :: fmt, stem, dir, base, rel_name, full_name !< Paths.
   character(len=16)                                    :: suffix     !< Piece suffix.
   integer(I4P)                                         :: np, p, k, err !< Counters.

   iostat = 0_I4P
   iomsg = ''
   np = size(pieces, kind=I4P)
   if (np < 1_I4P) then
      call fail('write_pvtu_unstructured: no pieces to write', iostat, iomsg)
      return
   endif
   fmt = 'binary'
   if (present(format)) then
      if (len_trim(format) > 0) fmt = trim(adjustl(format))
   endif
   k = index(file, '.', back=.true.)
   if (k > 1_I4P) then
      stem = file(1:k - 1)
   else
      stem = file
   endif
   k = max(index(stem, '/', back=.true.), index(stem, '\', back=.true.))
   if (k > 0_I4P) then
      dir  = stem(1:k)
      base = stem(k + 1:)
   else
      dir  = ''
      base = stem
   endif

   err = pvtk%initialize(filename=trim(file), mesh_topology='PUnstructuredGrid', mesh_kind='Float64')
   if (err /= 0_I4P) then
      call fail(trim(file)//': cannot create .pvtu file', iostat, iomsg)
      return
   endif
   do p = 1_I4P, np
      write(suffix, '(A,I4.4)') '_p', p
      rel_name  = base//trim(suffix)//'.vtu'
      full_name = dir//rel_name
      call write_single_unstructured_file(full_name, pieces(p), fmt, iostat, iomsg, compressor=compressor)
      if (iostat /= 0_I4P) then
         err = pvtk%finalize()
         return
      endif
      err = pvtk%xml_writer%write_parallel_geo(source=rel_name)
      if (err /= 0_I4P) then
         err = pvtk%finalize()
         call fail(trim(file)//': .pvtu write_parallel_geo failed', iostat, iomsg)
         return
      endif
   enddo
   err = pvtk%finalize()
   if (err /= 0_I4P) call fail(trim(file)//': .pvtu finalize failed', iostat, iomsg)
   endsubroutine write_pvtu_unstructured

   subroutine write_vtk_unstructured_series(file, meshes, times, iostat, iomsg, compressor)
   !< Write a multi-step VTKHDF `UnstructuredGrid` time series (`Steps`) via pure-Fortran `HDFor`.
   character(len=*),               intent(in)           :: file       !< Output `.vtkhdf` path.
   type(unstructured_mesh_object), intent(in)           :: meshes(:)  !< Mesh per step.
   real(R8P),                      intent(in)           :: times(:)   !< Increasing time per step.
   integer(I4P),                   intent(out)          :: iostat     !< 0 on success.
   character(len=:), allocatable,  intent(out)          :: iomsg      !< Error message.
   character(len=*),               intent(in), optional :: compressor !< Optional compressor ('zlib').
   integer(I4P)                                         :: nsteps     !< Number of steps.

   iostat = 0_I4P
   iomsg = ''
   nsteps = size(meshes, kind=I4P)
   if (nsteps < 1_I4P .or. size(times, kind=I4P) /= nsteps) then
      call fail('write_vtk_unstructured_series: meshes and times must have the same positive length', iostat, iomsg)
      return
   endif
   call write_vtkhdf_unstructured_hdfor(trim(file), meshes, times, .true., iostat, iomsg, compressor=compressor)
   endsubroutine write_vtk_unstructured_series

   subroutine write_vtkhdf_unstructured_hdfor(file, meshes, times, has_steps, iostat, iomsg, compressor)
   !< Write a static or multi-step VTKHDF 2.0 `UnstructuredGrid` file directly via pure-Fortran `HDFor`
   !< (avoids Intel ifx 2026.2 optional array-valued function descriptor bug in VTKFortran's `chunk_rows`).
   character(len=*),               intent(in)           :: file       !< Output `.vtkhdf` path.
   type(unstructured_mesh_object), intent(in)           :: meshes(:)  !< One mesh (static) or per-step meshes.
   real(R8P),                      intent(in)           :: times(:)   !< Physical time per step.
   logical,                        intent(in)           :: has_steps  !< Write `/VTKHDF/Steps` time series.
   integer(I4P),                   intent(out)          :: iostat     !< 0 on success.
   character(len=:), allocatable,  intent(out)          :: iomsg      !< Error message.
   character(len=*),               intent(in), optional :: compressor !< Optional `'zlib'` compression.
   type(hdf5_file)                                      :: h5         !< HDFor writer.
   type(hdf5_error)                                     :: err        !< HDFor error.
   integer(I4P)                                         :: nsteps, s, f, c, idx, deflate !< Counters & compression.
   integer(I8P)                                         :: tot_pts, tot_cells, tot_conn, tot_offs !< Total sizes.
   integer(I8P)                                         :: pt_pos, cell_pos, conn_pos, off_pos !< Cursors.
   integer(I8P),     allocatable                        :: npts(:), ncells(:), nconns(:) !< Per-step counts.
   integer(I8P),     allocatable                        :: part_off(:), nparts(:), pt_off(:), cell_off(:), conn_off(:)
   real(R8P),        allocatable                        :: pts(:,:), vals(:) !< Concatenated points & fields.
   integer(I8P),     allocatable                        :: conn(:), offs(:) !< Concatenated connectivity & offsets.
   integer(I1P),     allocatable                        :: ctypes(:)        !< Concatenated VTK cell types.

   iostat = 0_I4P
   iomsg = ''
   nsteps = size(meshes, kind=I4P)
   deflate = 0_I4P
   if (present(compressor)) then
      if (trim(adjustl(compressor)) == 'zlib' .or. trim(adjustl(compressor)) == 'ZLIB') deflate = 6_I4P
   endif

   allocate(npts(nsteps), ncells(nsteps), nconns(nsteps))
   allocate(part_off(nsteps), nparts(nsteps), pt_off(nsteps), cell_off(nsteps), conn_off(nsteps))
   tot_pts = 0_I8P ; tot_cells = 0_I8P ; tot_conn = 0_I8P ; tot_offs = 0_I8P
   do s = 1_I4P, nsteps
      npts(s)     = int(meshes(s)%n_points, I8P)
      ncells(s)   = int(meshes(s)%n_cells, I8P)
      nconns(s)   = int(size(meshes(s)%conn, kind=I4P), I8P)
      part_off(s) = int(s - 1_I4P, I8P)
      nparts(s)   = 1_I8P
      pt_off(s)   = tot_pts
      cell_off(s) = tot_cells
      conn_off(s) = tot_conn
      tot_pts     = tot_pts   + npts(s)
      tot_cells   = tot_cells + ncells(s)
      tot_conn    = tot_conn  + nconns(s)
      tot_offs    = tot_offs  + ncells(s) + 1_I8P
   enddo

   allocate(pts(3, tot_pts), conn(tot_conn), offs(tot_offs), ctypes(tot_cells))
   pt_pos = 0_I8P ; cell_pos = 0_I8P ; conn_pos = 0_I8P ; off_pos = 0_I8P
   do s = 1_I4P, nsteps
      pts(:, pt_pos + 1_I8P:pt_pos + npts(s)) = meshes(s)%xyz(:, 1:meshes(s)%n_points)
      conn(conn_pos + 1_I8P:conn_pos + nconns(s)) = int(meshes(s)%conn - 1_I4P, I8P)
      offs(off_pos + 1_I8P) = 0_I8P
      do c = 1_I4P, meshes(s)%n_cells
         offs(off_pos + 1_I8P + int(c, I8P)) = int(meshes(s)%cell_start(c + 1_I4P) - 1_I4P, I8P)
         ctypes(cell_pos + int(c, I8P)) = int(meshes(s)%cell_types(c), I1P)
      enddo
      pt_pos   = pt_pos   + npts(s)
      cell_pos = cell_pos + ncells(s)
      conn_pos = conn_pos + nconns(s)
      off_pos  = off_pos  + ncells(s) + 1_I8P
   enddo

   call h5%create(file, err)
   if (err%failed()) then
      call fail(file//': cannot create VTKHDF UnstructuredGrid file', iostat, iomsg)
      return
   endif
   call h5%create_group('/VTKHDF', err, track_order=.true.)
   call h5%write('/VTKHDF', 'UnstructuredGrid', err, attribute='Type')
   call h5%write('/VTKHDF', [2_I8P, 0_I8P], err, attribute='Version')
   call h5%write('/VTKHDF/NumberOfPoints', npts, err)
   call h5%write('/VTKHDF/NumberOfCells', ncells, err)
   call h5%write('/VTKHDF/NumberOfConnectivityIds', nconns, err)
   if (deflate > 0_I4P) then
      call h5%write('/VTKHDF/Points', pts, err, compression=deflate)
      call h5%write('/VTKHDF/Connectivity', conn, err, compression=deflate)
      call h5%write('/VTKHDF/Offsets', offs, err, compression=deflate)
      call h5%write('/VTKHDF/Types', ctypes, err, unsigned=.true., compression=deflate)
   else
      call h5%write('/VTKHDF/Points', pts, err)
      call h5%write('/VTKHDF/Connectivity', conn, err)
      call h5%write('/VTKHDF/Offsets', offs, err)
      call h5%write('/VTKHDF/Types', ctypes, err, unsigned=.true.)
   endif
   if (err%failed()) then
      call h5%close(err)
      call fail(file//': VTKHDF UnstructuredGrid geometry write failed', iostat, iomsg)
      return
   endif

   if (.not. has_steps .and. .not. ieee_is_nan(times(1))) then
      call h5%create_group('/VTKHDF/FieldData', err, track_order=.true.)
      call h5%write('/VTKHDF/FieldData/TimeValue', [times(1)], err)
   endif

   if (allocated(meshes(1)%point_field_names)) then
      if (size(meshes(1)%point_field_names) > 0) then
         call h5%create_group('/VTKHDF/PointData', err, track_order=.true.)
         allocate(vals(tot_pts))
         do f = 1_I4P, size(meshes(1)%point_field_names, kind=I4P)
            vals = 0.0_R8P
            pt_pos = 0_I8P
            do s = 1_I4P, nsteps
               idx = meshes(s)%point_field_index(meshes(1)%point_field_names(f))
               if (idx > 0_I4P) vals(pt_pos + 1_I8P:pt_pos + npts(s)) = meshes(s)%point_fields(idx)%v
               pt_pos = pt_pos + npts(s)
            enddo
            if (deflate > 0_I4P) then
               call h5%write('/VTKHDF/PointData/'//trim(meshes(1)%point_field_names(f)), vals, err, compression=deflate)
            else
               call h5%write('/VTKHDF/PointData/'//trim(meshes(1)%point_field_names(f)), vals, err)
            endif
         enddo
         deallocate(vals)
      endif
   endif

   if (allocated(meshes(1)%cell_field_names)) then
      if (size(meshes(1)%cell_field_names) > 0) then
         call h5%create_group('/VTKHDF/CellData', err, track_order=.true.)
         allocate(vals(tot_cells))
         do f = 1_I4P, size(meshes(1)%cell_field_names, kind=I4P)
            vals = 0.0_R8P
            cell_pos = 0_I8P
            do s = 1_I4P, nsteps
               idx = meshes(s)%cell_field_index(meshes(1)%cell_field_names(f))
               if (idx > 0_I4P) vals(cell_pos + 1_I8P:cell_pos + ncells(s)) = meshes(s)%cell_fields(idx)%v
               cell_pos = cell_pos + ncells(s)
            enddo
            if (deflate > 0_I4P) then
               call h5%write('/VTKHDF/CellData/'//trim(meshes(1)%cell_field_names(f)), vals, err, compression=deflate)
            else
               call h5%write('/VTKHDF/CellData/'//trim(meshes(1)%cell_field_names(f)), vals, err)
            endif
         enddo
         deallocate(vals)
      endif
   endif

   if (has_steps) then
      call h5%create_group('/VTKHDF/Steps', err, track_order=.true.)
      call h5%write('/VTKHDF/Steps', [int(nsteps, I8P)], err, attribute='NSteps')
      call h5%write('/VTKHDF/Steps/Values', times, err)
      call h5%write('/VTKHDF/Steps/PartOffsets', part_off, err)
      call h5%write('/VTKHDF/Steps/NumberOfParts', nparts, err)
      call h5%write('/VTKHDF/Steps/PointOffsets', pt_off, err)
      call h5%write('/VTKHDF/Steps/CellOffsets', cell_off, err)
      call h5%write('/VTKHDF/Steps/ConnectivityIdOffsets', conn_off, err)
      if (allocated(meshes(1)%point_field_names)) then
         if (size(meshes(1)%point_field_names) > 0) then
            call h5%create_group('/VTKHDF/Steps/PointDataOffsets', err, track_order=.true.)
            do f = 1_I4P, size(meshes(1)%point_field_names, kind=I4P)
               call h5%write('/VTKHDF/Steps/PointDataOffsets/'//trim(meshes(1)%point_field_names(f)), pt_off, err)
            enddo
         endif
      endif
      if (allocated(meshes(1)%cell_field_names)) then
         if (size(meshes(1)%cell_field_names) > 0) then
            call h5%create_group('/VTKHDF/Steps/CellDataOffsets', err, track_order=.true.)
            do f = 1_I4P, size(meshes(1)%cell_field_names, kind=I4P)
               call h5%write('/VTKHDF/Steps/CellDataOffsets/'//trim(meshes(1)%cell_field_names(f)), cell_off, err)
            enddo
         endif
      endif
   endif

   if (err%failed()) then
      call h5%close(err)
      call fail(file//': VTKHDF UnstructuredGrid data/steps write failed', iostat, iomsg)
      return
   endif
   call h5%close(err)
   if (err%failed()) call fail(file//': VTKHDF UnstructuredGrid close failed', iostat, iomsg)
   endsubroutine write_vtkhdf_unstructured_hdfor

   subroutine write_single_unstructured_file(file, mesh, fmt, iostat, iomsg, compressor)
   !< Write one `.vtu` or `.vtkhdf` UnstructuredGrid file.
   character(len=*),               intent(in)           :: file       !< Output path.
   type(unstructured_mesh_object), intent(in)           :: mesh       !< Mesh.
   character(len=*),               intent(in)           :: fmt        !< Format ('binary', 'ascii', 'raw', 'vtkhdf').
   integer(I4P),                   intent(out)          :: iostat     !< 0 on success.
   character(len=:), allocatable,  intent(out)          :: iomsg      !< Error message.
   character(len=*),               intent(in), optional :: compressor !< Optional compressor ('zlib').
   type(vtk_file)                                       :: vtk        !< Writer.
   integer(I4P)                                         :: err        !< Status.

   iostat = 0_I4P
   iomsg = ''
   if (present(compressor)) then
      err = vtk%initialize(format=fmt, filename=file, mesh_topology='UnstructuredGrid', compressor=compressor)
   else
      err = vtk%initialize(format=fmt, filename=file, mesh_topology='UnstructuredGrid')
   endif
   if (err /= 0_I4P) then
      call fail(file//': VTK unstructured writer initialize failed (error '//int_str(int(err, I8P))//')', iostat, iomsg)
      return
   endif
   if (.not. ieee_is_nan(mesh%time)) then
      err = vtk%xml_writer%write_fielddata(action='open')
      if (err == 0_I4P) err = vtk%xml_writer%write_fielddata(data_name='TimeValue', x=mesh%time)
      if (err == 0_I4P) err = vtk%xml_writer%write_fielddata(action='close')
   endif
   call write_unstructured_piece(vtk, file, mesh, iostat, iomsg)
   if (iostat /= 0_I4P) then
      err = vtk%finalize()
      return
   endif
   err = vtk%finalize()
   if (err /= 0_I4P) call fail(file//': VTK unstructured finalize failed', iostat, iomsg)
   endsubroutine write_single_unstructured_file

   subroutine write_unstructured_piece(vtk, file, mesh, iostat, iomsg)
   !< Write points, connectivity, PointData, and CellData of `mesh` as one piece into an open `vtk_file`.
   type(vtk_file),                 intent(inout) :: vtk    !< Open writer.
   character(len=*),               intent(in)    :: file   !< Path for error messages.
   type(unstructured_mesh_object), intent(in)    :: mesh   !< Mesh.
   integer(I4P),                   intent(out)   :: iostat !< 0 on success.
   character(len=:), allocatable,  intent(out)   :: iomsg  !< Error message.
   integer(I4P), allocatable                     :: conn0(:), off0(:) !< 0-based VTK connectivity & end offsets.
   integer(I1P), allocatable                     :: ct1(:)            !< 1-byte VTK cell types.
   integer(I4P)                                  :: err, f, c         !< Counters.

   iostat = 0_I4P
   iomsg = ''
   err = vtk%xml_writer%write_piece(np=mesh%n_points, nc=mesh%n_cells)
   if (err /= 0_I4P) then
      call fail(file//': VTK unstructured write_piece start failed', iostat, iomsg)
      return
   endif
   err = vtk%xml_writer%write_geo(np=mesh%n_points, nc=mesh%n_cells, xyz=mesh%xyz)
   if (err /= 0_I4P) then
      call fail(file//': VTK unstructured write_geo failed', iostat, iomsg)
      return
   endif
   allocate(conn0(size(mesh%conn)), off0(mesh%n_cells), ct1(mesh%n_cells))
   conn0 = mesh%conn - 1_I4P
   do c = 1_I4P, mesh%n_cells
      off0(c) = mesh%cell_start(c + 1_I4P) - 1_I4P
      ct1(c)  = int(mesh%cell_types(c), I1P)
   enddo
   err = vtk%xml_writer%write_connectivity(nc=mesh%n_cells, connectivity=conn0, offset=off0, cell_type=ct1)
   if (err /= 0_I4P) then
      call fail(file//': VTK unstructured write_connectivity failed', iostat, iomsg)
      return
   endif

   if (allocated(mesh%point_field_names)) then
      if (size(mesh%point_field_names) > 0) then
         err = vtk%xml_writer%write_dataarray(location='node', action='open')
         do f = 1_I4P, size(mesh%point_field_names, kind=I4P)
            if (.not. allocated(mesh%point_fields(f)%v)) cycle
            err = vtk%xml_writer%write_dataarray(data_name=trim(mesh%point_field_names(f)), x=mesh%point_fields(f)%v)
            if (err /= 0_I4P) then
               call fail(file//': VTK write_dataarray failed for point field "'//trim(mesh%point_field_names(f))//'"', &
                         iostat, iomsg)
               return
            endif
         enddo
         err = vtk%xml_writer%write_dataarray(location='node', action='close')
      endif
   endif

   if (allocated(mesh%cell_field_names)) then
      if (size(mesh%cell_field_names) > 0) then
         err = vtk%xml_writer%write_dataarray(location='cell', action='open')
         do f = 1_I4P, size(mesh%cell_field_names, kind=I4P)
            if (.not. allocated(mesh%cell_fields(f)%v)) cycle
            err = vtk%xml_writer%write_dataarray(data_name=trim(mesh%cell_field_names(f)), x=mesh%cell_fields(f)%v)
            if (err /= 0_I4P) then
               call fail(file//': VTK write_dataarray failed for cell field "'//trim(mesh%cell_field_names(f))//'"', &
                         iostat, iomsg)
               return
            endif
         enddo
         err = vtk%xml_writer%write_dataarray(location='cell', action='close')
      endif
   endif

   err = vtk%xml_writer%write_piece()
   if (err /= 0_I4P) call fail(file//': VTK unstructured write_piece close failed', iostat, iomsg)
   endsubroutine write_unstructured_piece
endmodule foresight_io_vtk
