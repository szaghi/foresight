!< foresight_mesh_xh5f, the XH5F files of MOTIOn (HDF5 v0 and v1) read into a mesh via pure-Fortran HDFor.
module foresight_mesh_xh5f
!< foresight_mesh_xh5f, the XH5F files of MOTIOn (HDF5 v0 and v1) read into a mesh via pure-Fortran HDFor.
!<
!< MOTIOn (szaghi/MOTIOn) writes a checkpoint as one HDF5 file per MPI rank, `<run>-<iteration>-proc<rank>.h5` (or a
!< single shared file in XH5F v1), and optionally an XDMF file `<run>-<iteration>.xdmf`.
!<
!< - **XH5F v1** carries a `/xh5f` header group (`/xh5f/version` == 1, `time`, `time_iteration`, `rank`, `ranks`,
!<   `null_axes`, `blocks`, `fields`, `constants`), so `ghosts`, `null_axis`, `time`, `iteration`, `level`,
!<   `units`, `constants`, and field aliases are read directly from HDF5 without an XDMF file.
!< - **XH5F v0** (no `/xh5f` group) stores flat root datasets (`<block>-origin`, `<block>-dxdydz` or
!<   `<block>-x/y/z`, `<block>-<field>`, `<block>-time_iteration`): the caller supplies `ghosts` and `null_axis`.
!<
!< `open` reads the block geometry in a single pass per rank file; `load` reads the requested 3D fields directly into
!< each block's array via pure-Fortran `HDFor` (no C `libhdf5` or `libz`). `find_step` scans the checkpoint directory
!< natively via `list_directory` (no shell `ls -1`).
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_is_nan, ieee_quiet_nan, ieee_value
use foresight_format, only : int_str
use foresight_mesh, only : BLOCK_CURVILINEAR, BLOCK_RECTILINEAR, BLOCK_UNIFORM, MESH_NAME_LEN, mesh_block, mesh_object
use foresight_sys, only : list_directory
use hdfor, only : hdf5_error, hdf5_file, hdf5_info, is_hdf5
use penf, only : I1P, I4P, I8P, R8P

implicit none
private
public :: FILE_NAME_LEN
public :: find_step
public :: rank_file
public :: STEP_LAST
public :: xh5f_object
public :: xh5f_swmr_probe
public :: xh5f_swmr_watcher
public :: XH5F_NEEDS_HDF5

integer(I4P),     parameter :: FILE_NAME_LEN = 1024_I4P !< Length of a file name.
character(len=*), parameter :: XH5F_NEEDS_HDF5 = 'HDF5 is built in via HDFor' !< Kept for API compatibility.
integer(I8P),     parameter :: STEP_LAST = -1_I8P       !< The newest complete checkpoint, as an iteration.
character(len=*), parameter :: RANK_MARK = '-proc'      !< What precedes the rank in a file name.
character(len=1), parameter :: AXIS_NAME(3) = ['x', 'y', 'z'] !< Axis names, for error messages.

type :: xh5f_object
   !< A checkpoint: its files and any XH5F v1 dataset aliases.
   character(len=FILE_NAME_LEN), allocatable :: files(:)         !< Files, one per rank (or one shared file).
   character(len=MESH_NAME_LEN), allocatable :: alias_block(:)   !< Aliased block names (XH5F v1).
   character(len=MESH_NAME_LEN), allocatable :: alias_field(:)   !< Aliased field names (XH5F v1).
   character(len=MESH_NAME_LEN), allocatable :: alias_dataset(:) !< Aliased dataset paths (XH5F v1).
   contains
      procedure, pass(self) :: open => open_checkpoint !< Read the blocks of a checkpoint.
      procedure, pass(self) :: load                    !< Read fields of blocks.
endtype xh5f_object

type :: xh5f_swmr_watcher
   !< Live HDFor SWMR (Single-Writer Multiple-Reader) watcher for an open HDF5/XH5F file.
   !<
   !< Holds an open `hdf5_file` handle and polls updates via `h5%refresh(err)` (superblock v3),
   !< never exposing partial/truncated writes.
   type(hdf5_file)               :: h5
   character(len=:), allocatable :: filename
   logical                       :: is_open = .false.
   logical                       :: swmr_v3 = .false.
   integer(I8P)                  :: last_iter = -1_I8P
   integer(I8P)                  :: last_size = -1_I8P
   integer(I8P)                  :: last_nkeys = -1_I8P
   real(R8P)                     :: last_time = 0.0_R8P
   contains
      procedure, pass(self) :: open  => swmr_open  !< Attach to an existing HDF5/SWMR file.
      procedure, pass(self) :: poll  => swmr_poll  !< Call `h5%refresh` and detect a complete flushed update.
      procedure, pass(self) :: close => swmr_close !< Release the open `hdf5_file` handle.
endtype xh5f_swmr_watcher

contains
   subroutine open_checkpoint(self, file, mesh, ghosts, null_axis, iostat, iomsg)
   !< Read the blocks of the checkpoint `file`, one of its rank files (the others are found by their names) or a single
   !< file, into `mesh`, without the values of its fields (`load`). Each rank file is opened once.
   class(xh5f_object),            intent(inout)        :: self         !< Checkpoint.
   character(len=*),              intent(in)           :: file         !< A file of it.
   type(mesh_object),             intent(inout)        :: mesh         !< Mesh.
   integer(I4P),                  intent(in), optional :: ghosts(2,3)  !< Ghost layers stored (optional for XH5F v1).
   logical,                       intent(in), optional :: null_axis(3) !< Axes the run does not vary along.
   integer(I4P),                  intent(out)          :: iostat       !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg        !< Error message.
   type(hdf5_file)                                     :: h5           !< Open HDF5 file.
   type(hdf5_error)                                    :: err          !< HDFor error.
   type(hdf5_error)                                    :: cerr         !< Close error.
   type(mesh_block),             allocatable           :: blocks(:)    !< Accumulated blocks (grows geometrically).
   character(len=MESH_NAME_LEN), allocatable           :: fields(:)    !< Field names.
   character(len=MESH_NAME_LEN), allocatable           :: units(:)     !< Field units.
   character(len=MESH_NAME_LEN), allocatable           :: cnames(:)    !< Constant names.
   real(R8P),                    allocatable           :: cvals(:)     !< Constant values.
   integer(I4P)                                        :: nb           !< Blocks accumulated.
   integer(I4P)                                        :: nf           !< Fields found.
   integer(I4P)                                        :: na           !< Aliases accumulated.
   integer(I4P)                                        :: f, k         !< Counters.
   integer(I8P)                                        :: iteration    !< Iteration.
   real(R8P)                                           :: time         !< Time.
   logical                                             :: have_null    !< Header gave null_axes.
   logical                                             :: hdr_null(3)  !< Header null_axes.
   logical                                             :: has_v1       !< File has /xh5f/version.
   integer(I4P)                                        :: v1_ranks     !< Ranks reported by XH5F v1 header.

   iostat = 0_I4P
   iomsg = ''
   if (allocated(self%alias_block)) deallocate(self%alias_block)
   if (allocated(self%alias_field)) deallocate(self%alias_field)
   if (allocated(self%alias_dataset)) deallocate(self%alias_dataset)
   allocate(self%alias_block(0), self%alias_field(0), self%alias_dataset(0))
   na = 0_I4P
   if (present(ghosts)) then
      if (any(ghosts < 0_I4P)) then
         call fail(trim(file)//': negative ghost layers', iostat, iomsg)
         return
      endif
   endif
   ! Quick probe of the given file for XH5F v1 ranks (allows finding rank files without XDMF)
   v1_ranks = 0_I4P
   call probe_v1_ranks(trim(file), v1_ranks)
   call find_files(file, self%files, iostat, iomsg, v1_ranks=v1_ranks)
   if (iostat /= 0_I4P) return

   allocate(blocks(16))
   nb = 0_I4P
   nf = 0_I4P
   allocate(fields(0), units(0), cnames(0), cvals(0))
   iteration = -1_I8P
   time = ieee_value(1.0_R8P, ieee_quiet_nan)
   have_null = .false.
   hdr_null = .false.

   do f = 1_I4P, size(self%files, kind=I4P)
      if (.not. is_hdf5(trim(self%files(f)))) then
         call fail(trim(self%files(f))//': not an HDF5 file, or incomplete', iostat, iomsg)
         return
      endif
      call h5%open(trim(self%files(f)), err)
      if (err%failed()) then
         call fail(trim(self%files(f))//': not an HDF5 file, or incomplete', iostat, iomsg)
         return
      endif
      has_v1 = h5%has('/xh5f/version')
      if (has_v1) then
         call read_v1_file(h5, trim(self%files(f)), f, ghosts, blocks, nb, fields, units, nf, &
                           cnames, cvals, self%alias_block, self%alias_field, self%alias_dataset, na, &
                           time, iteration, have_null, hdr_null, iostat, iomsg)
      else
         if (.not. present(ghosts)) then
            call fail(trim(file)//': the file does not say how many ghost layers it holds: give them (`ghosts 0` for none)', &
                      iostat, iomsg)
         else
            call read_v0_file(h5, trim(self%files(f)), f, ghosts, blocks, nb, fields, units, nf, &
                              iteration, iostat, iomsg)
         endif
      endif
      call h5%close(cerr)
      if (cerr%failed() .and. iostat == 0_I4P) call fail(trim(self%files(f))//': cannot be closed', iostat, iomsg)
      if (iostat /= 0_I4P) return
   enddo

   if (nb == 0_I4P) then
      call fail(trim(file)//': no blocks in it (no dataset `<block>-origin` or `<block>-x`)', iostat, iomsg)
      return
   endif
   if (nf == 0_I4P) then
      call fail(trim(file)//': no fields on the block '//trim(blocks(1)%name), iostat, iomsg)
      return
   endif

   call mesh%init(nb, fields(1:nf), units=units(1:nf), iteration=iteration)
   do k = 1_I4P, nb
      mesh%blocks(k) = blocks(k)
      if (allocated(mesh%blocks(k)%fields)) deallocate(mesh%blocks(k)%fields)
      allocate(mesh%blocks(k)%fields(nf))
   enddo
   do k = 1_I4P, size(cnames, kind=I4P)
      call mesh%set_constant(trim(cnames(k)), cvals(k))
   enddo
   call trim_aliases(self%alias_block, self%alias_field, self%alias_dataset, na)

   if (present(null_axis)) then
      mesh%null_axis = null_axis
   elseif (have_null) then
      mesh%null_axis = hdr_null
   else
      call axes_known(mesh, file, iostat, iomsg)
      if (iostat /= 0_I4P) return
   endif
   call mesh%check(iostat, iomsg)
   if (iostat /= 0_I4P) then
      iomsg = trim(file)//': '//iomsg//' (more ghost layers than given?)'
      return
   endif
   if (nb > 1_I4P) then
      if (.not. any_touch(mesh)) then
         call fail(trim(file)//': no two blocks touch (fewer ghost layers than given?)', iostat, iomsg)
         return
      endif
   endif
   if (ieee_is_nan(time)) then
      mesh%time = xdmf_time(xdmf_of(trim(self%files(1))))
   else
      mesh%time = time
   endif
   endsubroutine open_checkpoint

   subroutine load(self, mesh, fields, blocks, iostat, iomsg)
   !< Read the values of the fields `fields` (indexes in the mesh) on the blocks `blocks`, where not read yet, directly
   !< into each block's 3D array via HDFor.
   class(xh5f_object),            intent(in)    :: self      !< Checkpoint.
   type(mesh_object),             intent(inout) :: mesh      !< Mesh.
   integer(I4P),                  intent(in)    :: fields(:) !< Fields.
   logical,                       intent(in)    :: blocks(:) !< Blocks wanted.
   integer(I4P),                  intent(out)   :: iostat    !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg     !< Error message.
   type(hdf5_file)                              :: h5        !< Open HDF5 file.
   type(hdf5_error)                             :: err       !< HDFor error.
   type(hdf5_error)                             :: cerr      !< Close error.
   integer(I8P), allocatable                    :: dims(:)   !< Dataset dimensions.
   character(len=:), allocatable                :: name      !< Dataset name.
   integer(I4P)                                 :: n(3)      !< Cells stored.
   logical                                      :: opened    !< File is open.
   integer(I4P)                                 :: b, f, k   !< Counters.

   iostat = 0_I4P
   iomsg = ''
   do f = 1_I4P, size(self%files, kind=I4P)
      opened = .false.
      do b = 1_I4P, size(mesh%blocks, kind=I4P)
         if (mesh%blocks(b)%file /= f .or. .not. blocks(b)) cycle
         n = mesh%blocks(b)%stored()
         do k = 1_I4P, size(fields, kind=I4P)
            if (allocated(mesh%blocks(b)%fields(fields(k))%v)) cycle
            if (.not. opened) then
               call h5%open(trim(self%files(f)), err)
               if (err%failed()) then
                  call fail(trim(self%files(f))//': not an HDF5 file, or incomplete', iostat, iomsg)
                  return
               endif
               opened = .true.
            endif
            name = dataset_name(self, trim(mesh%blocks(b)%name), trim(mesh%field_names(fields(k))))
            call h5%dims('/'//name, dims, err)
            if (err%failed()) then
               call fail(trim(self%files(f))//': the dataset '//name//' cannot be read', iostat, iomsg)
            elseif (size(dims) /= 3) then
               call fail(trim(self%files(f))//': the dataset '//name//' has not the shape of its block', iostat, iomsg)
            elseif (any(int(dims, I4P) /= n)) then
               call fail(trim(self%files(f))//': the dataset '//name//' has not the shape of its block', iostat, iomsg)
            else
               allocate(mesh%blocks(b)%fields(fields(k))%v(n(1), n(2), n(3)))
               call h5%read('/'//name, mesh%blocks(b)%fields(fields(k))%v, err, convert=.true.)
               if (err%failed()) then
                  deallocate(mesh%blocks(b)%fields(fields(k))%v)
                  call fail(trim(self%files(f))//': the dataset '//name//' cannot be read', iostat, iomsg)
               endif
            endif
            if (iostat /= 0_I4P) then
               call h5%close(cerr)
               return
            endif
         enddo
      enddo
      if (opened) then
         call h5%close(cerr)
         if (cerr%failed()) then
            call fail(trim(self%files(f))//': cannot be closed', iostat, iomsg)
            return
         endif
      endif
   enddo
   endsubroutine load

   subroutine find_step(run, step, file, found, iostat, iomsg, known)
   !< The checkpoint of the iteration `step` of `run`, or its newest complete one (STEP_LAST): `file`, that of its first
   !< rank, and `found`, its iteration. `run` is what the names of its files start with, `out/wedge` of
   !< `out/wedge-000006553-proc000000.h5`, or one of them. Only checkpoints after the iteration `known` are looked at for
   !< the newest: if none is complete `file` is empty and `found` is `known`, no error.
   character(len=*),              intent(in)           :: run    !< Run.
   integer(I8P),                  intent(in)           :: step   !< Iteration, or STEP_LAST.
   character(len=:), allocatable, intent(out)          :: file   !< File of the first rank.
   integer(I8P),                  intent(out)          :: found  !< Iteration.
   integer(I4P),                  intent(out)          :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg  !< Error message.
   integer(I8P),                  intent(in), optional :: known  !< Iteration known already.
   character(len=:), allocatable                       :: base   !< Start of the file names.
   character(len=:), allocatable                       :: folder !< Directory, with its trailing slash.
   character(len=:), allocatable                       :: dir    !< Directory passed to list_directory.
   character(len=:), allocatable                       :: list   !< Directory entries, NUL-delimited.
   character(len=FILE_NAME_LEN), allocatable           :: names(:) !< First rank's file of each iteration.
   integer(I8P), allocatable                           :: steps(:) !< Iterations.
   integer(I4P), allocatable                           :: ranks(:) !< Files of each.
   integer(I8P)                                        :: after  !< Iterations looked at are above.
   integer(I8P)                                        :: it     !< An iteration.
   integer(I4P)                                        :: status !< Directory open status.
   integer(I4P)                                        :: n      !< Iterations.
   integer(I4P)                                        :: p, q, k, j !< Counters.

   iostat = 0_I4P
   iomsg = ''
   file = ''
   after = -1_I8P
   if (present(known)) after = known
   found = after
   base = run_of(trim(run))
   k = max(index(base, '/', back=.true.), index(base, '\', back=.true.))
   folder = base(1:k)
   base = base(k + 1:)
   if (len(folder) == 0) then
      dir = '.'
   elseif (len(folder) > 1 .and. (folder(len(folder):len(folder)) == '/' .or. folder(len(folder):len(folder)) == '\')) then
      dir = folder(1:len(folder) - 1)
   else
      dir = folder
   endif
   call list_directory(dir, list, status)
   if (status /= 0_I4P) then
      call fail(folder//base//': cannot open directory "'//dir//'"', iostat, iomsg)
      return
   endif
   ! count NUL-delimited entries
   n = 0_I4P
   p = 1_I4P
   do while (next_name(list, p, q))
      n = n + 1_I4P
      p = q + 2_I4P
   enddo
   allocate(names(n), steps(n), ranks(n))
   ranks = 0_I4P
   n = 0_I4P
   p = 1_I4P
   do while (next_name(list, p, q))
      call step_of(list(p:q), base, it)
      if (it >= 0_I8P) then
         k = 0_I4P
         do j = 1_I4P, n
            if (steps(j) == it) k = j
         enddo
         if (k == 0_I4P) then
            n = n + 1_I4P
            k = n
            steps(n) = it
            names(n) = folder//rank_file(list(p:q), 0_I4P)
         endif
         ranks(k) = ranks(k) + 1_I4P
      endif
      p = q + 2_I4P
   enddo
   if (step /= STEP_LAST) then
      do j = 1_I4P, n
         if (steps(j) /= step) cycle
         file = trim(names(j))
         found = step
         return
      enddo
      call fail(folder//base//': no checkpoint of the iteration '//int_str(step), iostat, iomsg)
      return
   endif
   ! newest first
   do
      k = 0_I4P
      do j = 1_I4P, n
         if (steps(j) <= after) cycle
         if (k == 0_I4P) then
            k = j
         elseif (steps(j) > steps(k)) then
            k = j
         endif
      enddo
      if (k == 0_I4P) exit
      if (is_complete(trim(names(k)), ranks(k), maxval(ranks(1:n)), n == 1_I4P, any_xdmf(names(1:n)))) then
         file = trim(names(k))
         found = steps(k)
         return
      endif
      steps(k) = -1_I8P
   enddo
   if (.not. present(known)) call fail(folder//base//': no complete checkpoint (files '//base// &
                                       '-<iteration>-proc<rank>.h5)', iostat, iomsg)
   endsubroutine find_step

   subroutine probe_v1_ranks(file, v1_ranks)
   !< Inspect `file` if it exists and is XH5F v1: return `v1_ranks` (-1 for single shared file, >0 for per-rank count, 0
   !< if absent or not XH5F v1).
   character(len=*), intent(in)  :: file     !< File path.
   integer(I4P),     intent(out) :: v1_ranks !< Ranks reported by /xh5f, or 0.
   type(hdf5_file)               :: h5       !< File.
   type(hdf5_error)              :: err      !< Error.
   integer(I4P)                  :: ver, rk, nr !< Version, rank, ranks.
   logical                       :: exists   !< File exists.

   v1_ranks = 0_I4P
   inquire(file=file, exist=exists)
   if (.not. exists) return
   if (.not. is_hdf5(file)) return
   call h5%open(file, err)
   if (err%failed()) return
   if (h5%has('/xh5f/version')) then
      call h5%read('/xh5f/version', ver, err, convert=.true.)
      if (.not. err%failed() .and. ver == 1_I4P) then
         rk = 0_I4P
         nr = 0_I4P
         if (h5%has('/xh5f/rank')) call h5%read('/xh5f/rank', rk, err, convert=.true.)
         if (h5%has('/xh5f/ranks')) call h5%read('/xh5f/ranks', nr, err, convert=.true.)
         if (.not. err%failed()) then
            if (rk == -1_I4P) then
               v1_ranks = -1_I4P
            elseif (nr > 0_I4P) then
               v1_ranks = nr
            endif
         endif
      endif
   endif
   call h5%close(err)
   endsubroutine probe_v1_ranks

   subroutine read_v1_file(h5, file, fnum, ghosts_arg, blocks, nb, fields, units, nf, cnames, cvals, &
                           ablock, afield, adset, na, time, iteration, have_null, hdr_null, iostat, iomsg)
   !< Read one HDF5 file in XH5F v1 layout (with `/xh5f` header group).
   type(hdf5_file),                           intent(inout)        :: h5            !< Open file.
   character(len=*),                          intent(in)           :: file          !< File path.
   integer(I4P),                              intent(in)           :: fnum          !< File number (1-based).
   integer(I4P),                              intent(in), optional :: ghosts_arg(2,3) !< Caller ghosts override.
   type(mesh_block),             allocatable, intent(inout)        :: blocks(:)     !< Accumulated blocks.
   integer(I4P),                              intent(inout)        :: nb            !< Block count.
   character(len=MESH_NAME_LEN), allocatable, intent(inout)        :: fields(:)     !< Field names.
   character(len=MESH_NAME_LEN), allocatable, intent(inout)        :: units(:)      !< Field units.
   integer(I4P),                              intent(inout)        :: nf            !< Field count.
   character(len=MESH_NAME_LEN), allocatable, intent(inout)        :: cnames(:)     !< Constant names.
   real(R8P),                    allocatable, intent(inout)        :: cvals(:)      !< Constant values.
   character(len=MESH_NAME_LEN), allocatable, intent(inout)        :: ablock(:)     !< Alias block names.
   character(len=MESH_NAME_LEN), allocatable, intent(inout)        :: afield(:)     !< Alias field names.
   character(len=MESH_NAME_LEN), allocatable, intent(inout)        :: adset(:)      !< Alias dataset names.
   integer(I4P),                              intent(inout)        :: na            !< Alias count.
   real(R8P),                                 intent(inout)        :: time          !< Checkpoint time.
   integer(I8P),                              intent(inout)        :: iteration     !< Iteration.
   logical,                                   intent(inout)        :: have_null     !< Header gave null_axes.
   logical,                                   intent(inout)        :: hdr_null(3)   !< Header null_axes.
   integer(I4P),                              intent(out)          :: iostat        !< 0 on success.
   character(len=:),             allocatable, intent(out)          :: iomsg         !< Error message.
   type(hdf5_error)                                                :: err           !< HDFor error.
   integer(I4P)                                                    :: ver           !< XH5F version.
   real(R8P)                                                       :: tval          !< File time.
   integer(I8P)                                                    :: itval         !< File iteration.
   integer(I4P)                                                    :: nax(3)        !< Header null_axes.
   character(len=:),             allocatable                       :: bnames(:)     !< Block names.
   integer(I4P),                 allocatable                       :: bkinds(:)     !< Block kinds.
   integer(I4P),                 allocatable                       :: blevels(:)    !< Block levels.
   integer(I8P),                 allocatable                       :: bcells(:,:)   !< Stored cells (3, n).
   integer(I4P),                 allocatable                       :: bghosts(:,:,:) !< Ghosts (2, 3, n).
   real(R8P),                    allocatable                       :: borig(:,:)    !< Origins (3, n).
   real(R8P),                    allocatable                       :: bspac(:,:)    !< Spacings (3, n).
   character(len=:),             allocatable                       :: fnames(:)     !< Header field names.
   character(len=:),             allocatable                       :: fcenters(:)   !< Header field centers.
   integer(I4P),                 allocatable                       :: fcomps(:)     !< Header field components.
   character(len=:),             allocatable                       :: funits(:)     !< Header field units.
   character(len=:),             allocatable                       :: ab(:), af(:), ad(:) !< Alias tables.
   character(len=:),             allocatable                       :: cn(:)         !< Constant names.
   real(R8P),                    allocatable                       :: cv(:)         !< Constant values.
   real(R8P),                    allocatable                       :: x(:), y(:), z(:) !< Rectilinear faces.
   integer(I4P)                                                    :: g(2, 3)       !< Block ghosts.
   integer(I4P)                                                    :: cells(3)      !< Block stored cells.
   integer(I4P)                                                    :: nloc, nfloc, naloc, k, a, j !< Counters.
   type(mesh_block)                                                :: blk           !< Built block.
   character(len=:),             allocatable                       :: problem       !< Block build error.

   iostat = 0_I4P
   iomsg = ''
   call h5%read('/xh5f/version', ver, err, convert=.true.)
   if (err%failed() .or. ver /= 1_I4P) then
      call fail(file//': unsupported XH5F header version', iostat, iomsg)
      return
   endif
   if (ieee_is_nan(time) .and. h5%has('/xh5f/time')) then
      call h5%read('/xh5f/time', tval, err, convert=.true.)
      if (.not. err%failed() .and. .not. ieee_is_nan(tval)) time = tval
   endif
   if (iteration < 0_I8P .and. h5%has('/xh5f/time_iteration')) then
      call h5%read('/xh5f/time_iteration', itval, err, convert=.true.)
      if (.not. err%failed() .and. itval >= 0_I8P) iteration = itval
   endif
   if (.not. have_null .and. h5%has('/xh5f/null_axes')) then
      call h5%read('/xh5f/null_axes', nax, err, convert=.true.)
      if (.not. err%failed() .and. all(nax >= 0_I4P)) then
         have_null = .true.
         hdr_null = nax == 1_I4P
      endif
   endif
   ! Constants (read once from first file that holds them)
   if (size(cnames) == 0 .and. h5%has('/xh5f/constants/name') .and. h5%has('/xh5f/constants/value')) then
      call h5%read_allocatable('/xh5f/constants/name', cn, err)
      if (.not. err%failed() .and. size(cn) > 0) then
         call h5%read_allocatable('/xh5f/constants/value', cv, err, convert=.true.)
         if (.not. err%failed() .and. size(cv) == size(cn)) then
            deallocate(cnames, cvals)
            allocate(cnames(size(cn)), cvals(size(cv)))
            do k = 1_I4P, size(cn, kind=I4P)
               cnames(k) = trim(adjustl(cn(k)))
            enddo
            cvals = cv
         endif
      endif
   endif
   ! Fields (cell-centered scalars)
   if (nf == 0_I4P .and. h5%has('/xh5f/fields/name')) then
      call h5%read_allocatable('/xh5f/fields/name', fnames, err)
      if (.not. err%failed() .and. size(fnames) > 0) then
         nfloc = size(fnames, kind=I4P)
         if (h5%has('/xh5f/fields/center')) call h5%read_allocatable('/xh5f/fields/center', fcenters, err)
         if (h5%has('/xh5f/fields/components')) call h5%read_allocatable('/xh5f/fields/components', fcomps, err, convert=.true.)
         if (h5%has('/xh5f/fields/unit')) call h5%read_allocatable('/xh5f/fields/unit', funits, err)
         deallocate(fields, units)
         allocate(fields(nfloc), units(nfloc))
         fields = ''
         units = ''
         do k = 1_I4P, nfloc
            if (allocated(fcenters)) then
               if (k <= size(fcenters)) then
                  if (trim(adjustl(fcenters(k))) /= 'Cell' .and. len_trim(fcenters(k)) > 0) cycle
               endif
            endif
            if (allocated(fcomps)) then
               if (k <= size(fcomps)) then
                  if (fcomps(k) /= 0_I4P .and. fcomps(k) /= 1_I4P) cycle
               endif
            endif
            ! Avoid duplicates
            block
               logical :: dup
               dup = .false.
               do j = 1_I4P, nf
                  if (trim(fields(j)) == trim(adjustl(fnames(k)))) dup = .true.
               enddo
               if (.not. dup .and. len_trim(fnames(k)) > 0) then
                  nf = nf + 1_I4P
                  fields(nf) = trim(adjustl(fnames(k)))
                  if (allocated(funits)) then
                     if (k <= size(funits)) units(nf) = trim(adjustl(funits(k)))
                  endif
               endif
            endblock
         enddo
      endif
   endif
   ! Field aliases
   if (h5%has('/xh5f/fields/alias/block') .and. h5%has('/xh5f/fields/alias/field') .and. &
       h5%has('/xh5f/fields/alias/dataset')) then
      call h5%read_allocatable('/xh5f/fields/alias/block', ab, err)
      if (.not. err%failed() .and. size(ab) > 0) then
         call h5%read_allocatable('/xh5f/fields/alias/field', af, err)
         call h5%read_allocatable('/xh5f/fields/alias/dataset', ad, err)
         if (.not. err%failed()) then
            naloc = min(size(ab, kind=I4P), size(af, kind=I4P), size(ad, kind=I4P))
            do k = 1_I4P, naloc
               call push_alias(ablock, afield, adset, na, trim(adjustl(ab(k))), trim(adjustl(af(k))), trim(adjustl(ad(k))))
            enddo
         endif
      endif
   endif
   ! Blocks of this file
   if (.not. h5%has('/xh5f/blocks/name')) return
   call h5%read_allocatable('/xh5f/blocks/name', bnames, err)
   if (err%failed()) then
      call fail(file//': /xh5f/blocks/name cannot be read', iostat, iomsg)
      return
   endif
   nloc = size(bnames, kind=I4P)
   if (nloc == 0_I4P) return
   call h5%read_allocatable('/xh5f/blocks/kind', bkinds, err, convert=.true.)
   if (.not. err%failed()) call h5%read_allocatable('/xh5f/blocks/level', blevels, err, convert=.true.)
   if (.not. err%failed()) call h5%read_allocatable('/xh5f/blocks/cells', bcells, err, convert=.true.)
   if (.not. err%failed()) call h5%read_allocatable('/xh5f/blocks/ghosts', bghosts, err, convert=.true.)
   if (.not. err%failed()) call h5%read_allocatable('/xh5f/blocks/origin', borig, err, convert=.true.)
   if (.not. err%failed()) call h5%read_allocatable('/xh5f/blocks/spacing', bspac, err, convert=.true.)
   if (err%failed()) then
      call fail(file//': /xh5f/blocks table cannot be read', iostat, iomsg)
      return
   endif
   do k = 1_I4P, nloc
      cells = int(bcells(:, k), I4P)
      if (present(ghosts_arg)) then
         g = ghosts_arg
      else
         g = bghosts(:, :, k)
         if (any(g < 0_I4P)) then
            call fail(file//': the file does not say how many ghost layers it holds: give them (`ghosts 0` for none)', &
                      iostat, iomsg)
            return
         endif
      endif
      do a = 1_I4P, 3_I4P
         if (cells(a) - sum(g(:, a)) < 1_I4P) then
            call fail(file//': the block '//trim(bnames(k))//' has '//int_str(int(cells(a), I8P))//' cells along '// &
                      AXIS_NAME(a)//', no interior with '//int_str(int(sum(g(:, a)), I8P))//' ghost layers', iostat, iomsg)
            return
         endif
      enddo
      blk = mesh_block()
      select case (bkinds(k))
      case (BLOCK_UNIFORM)
         call build_uniform(blk, trim(bnames(k)), borig(:, k) + real(g(1, :), R8P) * bspac(:, k), bspac(:, k), &
                            cells - g(1, :) - g(2, :), g, blevels(k), fnum, iostat, problem)
      case (BLOCK_RECTILINEAR)
         call h5%read_allocatable('/'//trim(bnames(k))//'-x', x, err, convert=.true.)
         if (.not. err%failed()) call h5%read_allocatable('/'//trim(bnames(k))//'-y', y, err, convert=.true.)
         if (.not. err%failed()) call h5%read_allocatable('/'//trim(bnames(k))//'-z', z, err, convert=.true.)
         if (err%failed()) then
            call fail(file//': the faces of the block '//trim(bnames(k))//' cannot be read', iostat, iomsg)
            return
         endif
         if (size(x) /= cells(1) + 1 .or. size(y) /= cells(2) + 1 .or. size(z) /= cells(3) + 1) then
            call fail(file//': the faces of the block '//trim(bnames(k))//' do not match its cells', iostat, iomsg)
            return
         endif
         call build_rectilinear(blk, trim(bnames(k)), x, y, z, g, blevels(k), fnum, iostat, problem)
      case (BLOCK_CURVILINEAR)
         call build_curvilinear(blk, trim(bnames(k)), cells - g(1, :) - g(2, :), g, blevels(k), fnum, iostat, problem)
      case default
         call fail(file//': unsupported block kind on block '//trim(bnames(k)), iostat, iomsg)
         return
      endselect
      if (iostat /= 0_I4P) then
         iomsg = file//': '//problem
         return
      endif
      call push_block(blocks, nb, blk)
   enddo
   endsubroutine read_v1_file

   subroutine read_v0_file(h5, file, fnum, ghosts, blocks, nb, fields, units, nf, iteration, iostat, iomsg)
   !< Read one HDF5 file in flat XH5F v0 layout in a single pass using sorted root names ($O(M \log M)$).
   type(hdf5_file),                           intent(inout) :: h5          !< Open file.
   character(len=*),                          intent(in)    :: file        !< File path.
   integer(I4P),                              intent(in)    :: fnum        !< File number (1-based).
   integer(I4P),                              intent(in)    :: ghosts(2,3) !< Ghost layers.
   type(mesh_block),             allocatable, intent(inout) :: blocks(:)   !< Accumulated blocks.
   integer(I4P),                              intent(inout) :: nb          !< Block count.
   character(len=MESH_NAME_LEN), allocatable, intent(inout) :: fields(:)   !< Field names.
   character(len=MESH_NAME_LEN), allocatable, intent(inout) :: units(:)    !< Field units.
   integer(I4P),                              intent(inout) :: nf          !< Field count.
   integer(I8P),                              intent(inout) :: iteration   !< Iteration.
   integer(I4P),                              intent(out)   :: iostat      !< 0 on success.
   character(len=:),             allocatable, intent(out)   :: iomsg       !< Error message.
   type(hdf5_error)                                         :: err         !< HDFor error.
   character(len=:),             allocatable                :: raw(:)      !< Root dataset names.
   integer(I4P),                 allocatable                :: order(:)    !< Sorted index of `raw`.
   character(len=:),             allocatable                :: bname       !< Block name.
   character(len=:),             allocatable                :: first_blk   !< First block name (for field discovery).
   character(len=:),             allocatable                :: fname       !< Candidate field name.
   character(len=:),             allocatable                :: problem     !< Block error.
   real(R8P),                    allocatable                :: o(:), d(:), x(:), y(:), z(:) !< Geometry arrays.
   integer(I8P),                 allocatable                :: it(:)       !< Time iteration dataset.
   integer(I8P),                 allocatable                :: dims(:)     !< Field shape.
   integer(I4P)                                             :: cells(3)    !< Stored cells.
   type(mesh_block)                                         :: blk         !< Built block.
   integer(I4P)                                             :: m, i, k, a, here !< Counters.
   logical                                                  :: uniform     !< Uniform block.

   iostat = 0_I4P
   iomsg = ''
   call h5%names('/', raw, err)
   if (err%failed()) then
      call fail(file//': its datasets cannot be listed', iostat, iomsg)
      return
   endif
   m = size(raw, kind=I4P)
   allocate(order(m))
   call sort_names(raw, order)

   ! Discover first block & fields if not yet known (first file)
   if (nf == 0_I4P) then
      first_blk = ''
      here = 0_I4P
      do i = 1_I4P, m
         bname = block_of_sorted(trim(raw(order(i))), raw, order)
         if (len(bname) > 0) then
            here = here + 1_I4P
            if (here == 1_I4P) first_blk = bname
         endif
      enddo
      if (here == 0_I4P) then
         call fail(file//': no blocks in it (no dataset `<block>-origin` or `<block>-x`)', iostat, iomsg)
         return
      endif
      deallocate(fields, units)
      allocate(fields(m), units(m))
      fields = ''
      units = ''
      do i = 1_I4P, m
         fname = field_of_sorted(trim(raw(i)), first_blk, raw, order)
         if (len(fname) > 0) then
            nf = nf + 1_I4P
            fields(nf) = fname
         endif
      enddo
      if (nf == 0_I4P) then
         call fail(file//': no fields on the block '//first_blk, iostat, iomsg)
         return
      endif
   endif

   ! Read every block in this file in the same single pass
   do i = 1_I4P, m
      bname = block_of_sorted(trim(raw(i)), raw, order)
      if (len(bname) == 0) cycle
      uniform = ends_with(trim(raw(i)), '-origin')
      cells = 0_I4P
      do k = 1_I4P, nf
         call h5%dims('/'//bname//'-'//trim(fields(k)), dims, err)
         if (err%failed()) then
            call fail(file//': the block '//bname//' has no field '//trim(fields(k))//' (an incomplete file?)', &
                      iostat, iomsg)
            return
         endif
         if (size(dims) /= 3) then
            call fail(file//': the field '//trim(fields(k))//' of the block '//bname// &
                      ' has not three dimensions: one value per cell is read', iostat, iomsg)
            return
         endif
         if (k == 1_I4P) cells = int(dims, I4P)
         if (any(int(dims, I4P) /= cells)) then
            call fail(file//': the fields of the block '//bname//' have different shapes', iostat, iomsg)
            return
         endif
      enddo
      do a = 1_I4P, 3_I4P
         if (cells(a) - sum(ghosts(:, a)) < 1_I4P) then
            call fail(file//': the block '//bname//' has '//int_str(int(cells(a), I8P))//' cells along '// &
                      AXIS_NAME(a)//', no interior with '//int_str(int(sum(ghosts(:, a)), I8P))//' ghost layers', &
                      iostat, iomsg)
            return
         endif
      enddo
      blk = mesh_block()
      if (uniform) then
         call h5%read_allocatable('/'//bname//'-origin', o, err, convert=.true.)
         if (.not. err%failed()) call h5%read_allocatable('/'//bname//'-dxdydz', d, err, convert=.true.)
         if (err%failed()) then
            call fail(file//': the origin and the spacing of the block '//bname//' cannot be read', iostat, iomsg)
            return
         endif
         if (size(o) /= 3 .or. size(d) /= 3) then
            call fail(file//': the origin and the spacing of the block '//bname//' are not three numbers', iostat, iomsg)
            return
         endif
         ! z, y, x in v0 datasets; corner is first ghost cell
         call build_uniform(blk, bname, [o(3) + ghosts(1, 1) * d(3), o(2) + ghosts(1, 2) * d(2), &
                            o(1) + ghosts(1, 3) * d(1)], [d(3), d(2), d(1)], &
                            cells - ghosts(1, :) - ghosts(2, :), ghosts, -1_I4P, fnum, iostat, problem)
      else
         call h5%read_allocatable('/'//bname//'-x', x, err, convert=.true.)
         if (.not. err%failed()) call h5%read_allocatable('/'//bname//'-y', y, err, convert=.true.)
         if (.not. err%failed()) call h5%read_allocatable('/'//bname//'-z', z, err, convert=.true.)
         if (err%failed()) then
            call fail(file//': the faces of the block '//bname//' cannot be read', iostat, iomsg)
            return
         endif
         if (size(x) /= cells(1) + 1 .or. size(y) /= cells(2) + 1 .or. size(z) /= cells(3) + 1) then
            call fail(file//': the faces of the block '//bname//' do not match its cells', iostat, iomsg)
            return
         endif
         call build_rectilinear(blk, bname, x, y, z, ghosts, -1_I4P, fnum, iostat, problem)
      endif
      if (iostat /= 0_I4P) then
         iomsg = file//': '//problem
         return
      endif
      if (nb == 0_I4P .and. has_sorted(raw, order, bname//'-time_iteration')) then
         call h5%read_allocatable('/'//bname//'-time_iteration', it, err, convert=.true.)
         if (.not. err%failed() .and. size(it) > 0) iteration = it(1)
      endif
      call push_block(blocks, nb, blk)
   enddo
   endsubroutine read_v0_file

   subroutine build_uniform(blk, name, lo, spacing, cells, ghosts, level, fnum, iostat, iomsg)
   !< Populate a uniform `mesh_block` using `mesh_object%set_block` validation rules.
   type(mesh_block),              intent(out) :: blk         !< Block.
   character(len=*),              intent(in)  :: name        !< Block name.
   real(R8P),                     intent(in)  :: lo(3)       !< Low corner of interior.
   real(R8P),                     intent(in)  :: spacing(3)  !< Cell spacing.
   integer(I4P),                  intent(in)  :: cells(3)    !< Interior cells.
   integer(I4P),                  intent(in)  :: ghosts(2,3) !< Ghost layers.
   integer(I4P),                  intent(in)  :: level       !< AMR level (-1 unknown).
   integer(I4P),                  intent(in)  :: fnum        !< File number (1-based).
   integer(I4P),                  intent(out) :: iostat      !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg       !< Error message.
   type(mesh_object)                          :: tmp         !< Single-block validator.

   call tmp%init(1_I4P, ['_'])
   call tmp%set_block(1_I4P, name, lo, spacing, cells, ghosts, level=level, iostat=iostat, iomsg=iomsg)
   if (iostat /= 0_I4P) return
   blk = tmp%blocks(1)
   blk%file = fnum
   blk%rank = fnum - 1_I4P
   endsubroutine build_uniform

   subroutine build_rectilinear(blk, name, x, y, z, ghosts, level, fnum, iostat, iomsg)
   !< Populate a rectilinear `mesh_block` using `mesh_object%set_rectilinear` validation rules.
   type(mesh_block),              intent(out) :: blk         !< Block.
   character(len=*),              intent(in)  :: name        !< Block name.
   real(R8P),                     intent(in)  :: x(:), y(:), z(:) !< Face coordinates.
   integer(I4P),                  intent(in)  :: ghosts(2,3) !< Ghost layers.
   integer(I4P),                  intent(in)  :: level       !< AMR level (-1 unknown).
   integer(I4P),                  intent(in)  :: fnum        !< File number (1-based).
   integer(I4P),                  intent(out) :: iostat      !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg       !< Error message.
   type(mesh_object)                          :: tmp         !< Single-block validator.

   call tmp%init(1_I4P, ['_'])
   call tmp%set_rectilinear(1_I4P, name, x, y, z, ghosts, level=level, iostat=iostat, iomsg=iomsg)
   if (iostat /= 0_I4P) return
   blk = tmp%blocks(1)
   blk%file = fnum
   blk%rank = fnum - 1_I4P
   endsubroutine build_rectilinear

   subroutine build_curvilinear(blk, name, cells, ghosts, level, fnum, iostat, iomsg)
   !< Populate a curvilinear `mesh_block` using `mesh_object%set_curvilinear` validation rules.
   type(mesh_block),              intent(out) :: blk         !< Block.
   character(len=*),              intent(in)  :: name        !< Block name.
   integer(I4P),                  intent(in)  :: cells(3)    !< Interior cells.
   integer(I4P),                  intent(in)  :: ghosts(2,3) !< Ghost layers.
   integer(I4P),                  intent(in)  :: level       !< AMR level (-1 unknown).
   integer(I4P),                  intent(in)  :: fnum        !< File number (1-based).
   integer(I4P),                  intent(out) :: iostat      !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg       !< Error message.
   type(mesh_object)                          :: tmp         !< Single-block validator.

   call tmp%init(1_I4P, ['_'])
   call tmp%set_curvilinear(1_I4P, name, cells, iostat=iostat, iomsg=iomsg)
   if (iostat /= 0_I4P) return
   blk = tmp%blocks(1)
   blk%ghosts = ghosts
   blk%level = level
   blk%file = fnum
   blk%rank = fnum - 1_I4P
   endsubroutine build_curvilinear

   subroutine push_block(blocks, nb, blk)
   !< Append `blk` to `blocks` with geometric doubling.
   type(mesh_block), allocatable, intent(inout) :: blocks(:) !< Block buffer.
   integer(I4P),                  intent(inout) :: nb        !< Used count.
   type(mesh_block),              intent(in)    :: blk       !< Block to append.
   type(mesh_block), allocatable                :: grown(:)  !< Larger buffer.
   integer(I4P)                                 :: cap, k    !< Capacity and counter.

   cap = size(blocks, kind=I4P)
   if (nb >= cap) then
      allocate(grown(max(16_I4P, 2_I4P * cap)))
      do k = 1_I4P, nb
         grown(k) = blocks(k)
      enddo
      call move_alloc(grown, blocks)
   endif
   nb = nb + 1_I4P
   blocks(nb) = blk
   endsubroutine push_block

   subroutine push_alias(ablock, afield, adset, na, b, f, d)
   !< Append an XH5F v1 field alias with geometric doubling.
   character(len=MESH_NAME_LEN), allocatable, intent(inout) :: ablock(:) !< Blocks.
   character(len=MESH_NAME_LEN), allocatable, intent(inout) :: afield(:) !< Fields.
   character(len=MESH_NAME_LEN), allocatable, intent(inout) :: adset(:)  !< Datasets.
   integer(I4P),                              intent(inout) :: na        !< Used count.
   character(len=*),                          intent(in)    :: b, f, d   !< Entry.
   character(len=MESH_NAME_LEN), allocatable                :: gb(:), gf(:), gd(:) !< Grown buffers.
   integer(I4P)                                             :: cap       !< Capacity.

   cap = size(ablock, kind=I4P)
   if (na >= cap) then
      allocate(gb(max(8_I4P, 2_I4P * cap)), gf(max(8_I4P, 2_I4P * cap)), gd(max(8_I4P, 2_I4P * cap)))
      if (na > 0_I4P) then
         gb(1:na) = ablock(1:na)
         gf(1:na) = afield(1:na)
         gd(1:na) = adset(1:na)
      endif
      call move_alloc(gb, ablock)
      call move_alloc(gf, afield)
      call move_alloc(gd, adset)
   endif
   na = na + 1_I4P
   ablock(na) = b
   afield(na) = f
   adset(na) = d
   endsubroutine push_alias

   subroutine trim_aliases(ablock, afield, adset, na)
   !< Shrink alias arrays to exact count `na`.
   character(len=MESH_NAME_LEN), allocatable, intent(inout) :: ablock(:), afield(:), adset(:) !< Alias arrays.
   integer(I4P),                              intent(in)    :: na                             !< Exact count.
   character(len=MESH_NAME_LEN), allocatable                :: tb(:), tf(:), td(:)            !< Trimmed copies.

   if (size(ablock, kind=I4P) == na) return
   allocate(tb(na), tf(na), td(na))
   if (na > 0_I4P) then
      tb = ablock(1:na)
      tf = afield(1:na)
      td = adset(1:na)
   endif
   call move_alloc(tb, ablock)
   call move_alloc(tf, afield)
   call move_alloc(td, adset)
   endsubroutine trim_aliases

   pure function dataset_name(self, block, field) result(name)
   !< Resolve dataset name for `(block, field)`, honoring XH5F v1 aliases.
   class(xh5f_object), intent(in) :: self  !< Checkpoint.
   character(len=*),   intent(in) :: block !< Block name.
   character(len=*),   intent(in) :: field !< Field name.
   character(len=:), allocatable  :: name  !< Dataset name (without leading `/`).
   integer(I4P)                   :: k     !< Counter.

   if (allocated(self%alias_block)) then
      do k = 1_I4P, size(self%alias_block, kind=I4P)
         if (trim(self%alias_block(k)) == block .and. trim(self%alias_field(k)) == field) then
            name = trim(self%alias_dataset(k))
            if (len(name) > 0) then
               if (name(1:1) == '/') name = name(2:)
            endif
            return
         endif
      enddo
   endif
   name = block//'-'//field
   endfunction dataset_name

   pure subroutine sort_names(names, order)
   !< Stable $O(M \log M)$ merge sort returning indices `order` sorting `names` lexicographically.
   character(len=*), intent(in)  :: names(:) !< Names.
   integer(I4P),     intent(out) :: order(:) !< Sorted indices.
   integer(I4P), allocatable     :: work(:)  !< Scratch buffer.
   integer(I4P)                  :: m, width, left, mid, right, i, j, k !< Counters.

   m = size(names, kind=I4P)
   do i = 1_I4P, m
      order(i) = i
   enddo
   if (m <= 1_I4P) return
   allocate(work(m))
   width = 1_I4P
   do while (width < m)
      left = 1_I4P
      do while (left <= m)
         mid = min(left + width - 1_I4P, m)
         right = min(left + 2_I4P * width - 1_I4P, m)
         i = left
         j = mid + 1_I4P
         k = left
         do while (i <= mid .and. j <= right)
            if (trim(names(order(i))) <= trim(names(order(j)))) then
               work(k) = order(i)
               i = i + 1_I4P
            else
               work(k) = order(j)
               j = j + 1_I4P
            endif
            k = k + 1_I4P
         enddo
         do while (i <= mid)
            work(k) = order(i)
            i = i + 1_I4P
            k = k + 1_I4P
         enddo
         do while (j <= right)
            work(k) = order(j)
            j = j + 1_I4P
            k = k + 1_I4P
         enddo
         order(left:right) = work(left:right)
         left = left + 2_I4P * width
      enddo
      width = 2_I4P * width
   enddo
   endsubroutine sort_names

   pure function has_sorted(names, order, key) result(yes)
   !< $O(\log M)$ binary search for `key` in `names(order(:))`.
   character(len=*), intent(in) :: names(:) !< Names.
   integer(I4P),     intent(in) :: order(:) !< Sorted indices.
   character(len=*), intent(in) :: key      !< Key to find.
   logical                      :: yes      !< Found.
   integer(I4P)                 :: lo, hi, mid !< Bounds.

   yes = .false.
   lo = 1_I4P
   hi = size(order, kind=I4P)
   do while (lo <= hi)
      mid = lo + (hi - lo) / 2_I4P
      if (trim(names(order(mid))) == key) then
         yes = .true.
         return
      elseif (trim(names(order(mid))) < key) then
         lo = mid + 1_I4P
      else
         hi = mid - 1_I4P
      endif
   enddo
   endfunction has_sorted

   pure function block_of_sorted(name, names, order) result(block)
   !< The block a v0 dataset name stands for (`<block>-origin`, or `<block>-x` with y and z); empty otherwise.
   character(len=*), intent(in)  :: name     !< Dataset.
   character(len=*), intent(in)  :: names(:) !< Every root dataset name.
   integer(I4P),     intent(in)  :: order(:) !< Sorted indices of `names`.
   character(len=:), allocatable :: block    !< Block.

   block = ''
   if (ends_with(name, '-origin')) then
      block = name(1:len(name) - len('-origin'))
   elseif (ends_with(name, '-x')) then
      if (.not. has_sorted(names, order, name(1:len(name) - 1)//'y')) return
      if (.not. has_sorted(names, order, name(1:len(name) - 1)//'z')) return
      if (has_sorted(names, order, name(1:len(name) - 1)//'origin')) return
      block = name(1:len(name) - len('-x'))
   endif
   endfunction block_of_sorted

   pure function field_of_sorted(name, block, names, order) result(field)
   !< The field of `block` a v0 dataset name stands for, empty for another dataset.
   character(len=*), intent(in)  :: name     !< Dataset.
   character(len=*), intent(in)  :: block    !< Block.
   character(len=*), intent(in)  :: names(:) !< Every root dataset name.
   integer(I4P),     intent(in)  :: order(:) !< Sorted indices of `names`.
   character(len=:), allocatable :: field    !< Field.

   field = ''
   if (len(name) < len(block) + 2) return
   if (name(1:len(block) + 1) /= block//'-') return
   select case (name(len(block) + 2:))
   case ('origin', 'dxdydz', 'time_iteration')
   case ('x', 'y', 'z')
      if (has_sorted(names, order, block//'-origin')) field = name(len(block) + 2:)
   case default
      field = name(len(block) + 2:)
   endselect
   endfunction field_of_sorted

   pure function run_of(name) result(run)
   !< The run a name stands for: a checkpoint's file without its iteration, rank and extension; else the name.
   character(len=*), intent(in)  :: name !< Name.
   character(len=:), allocatable :: run  !< Run.
   integer(I4P)                  :: k    !< Position.

   run = name
   if (index(name, RANK_MARK, back=.true.) == 0) return
   k = index(name, RANK_MARK, back=.true.) - 1_I4P
   do while (k > 0_I4P)
      if (index('0123456789', name(k:k)) == 0) exit
      k = k - 1_I4P
   enddo
   if (k < 1_I4P) return
   if (name(k:k) == '-' .and. k < index(name, RANK_MARK, back=.true.) - 1) run = name(1:k - 1)
   endfunction run_of

   pure subroutine step_of(name, base, step)
   !< The iteration of a rank's file of the run `base`, -1 for another file.
   character(len=*), intent(in)  :: name !< File name.
   character(len=*), intent(in)  :: base !< Run.
   integer(I8P),     intent(out) :: step !< Iteration.
   integer(I4P)                  :: first, last !< Digits.
   integer(I4P)                  :: ios  !< Status.

   step = -1_I8P
   if (len(name) < len(base) + len(RANK_MARK) + 6) return
   if (name(1:len(base) + 1) /= base//'-') return
   first = len(base) + 2_I4P
   last = first - 1_I4P
   do while (last < len(name))
      if (index('0123456789', name(last + 1:last + 1)) == 0) exit
      last = last + 1_I4P
   enddo
   if (last < first .or. last - first > 17_I4P) return
   if (index(name(last + 1:), RANK_MARK) /= 1) return
   if (len(name) < 3) return
   if (name(len(name) - 2:) /= '.h5') return
   if (verify(name(last + 1 + len(RANK_MARK):len(name) - 3), '0123456789') > 0) return
   read(name(first:last), *, iostat=ios) step
   if (ios /= 0_I4P) step = -1_I8P
   endsubroutine step_of

   function any_xdmf(names) result(yes)
   !< Whether the run writes XDMF files: one is beside a checkpoint.
   character(len=*), intent(in) :: names(:) !< First rank's file of each checkpoint.
   logical                      :: yes      !< It does.
   integer(I4P)                 :: k        !< Counter.

   yes = .false.
   do k = 1_I4P, size(names, kind=I4P)
      inquire(file=xdmf_of(trim(names(k))), exist=yes)
      if (yes) return
   enddo
   endfunction any_xdmf

   function is_complete(file, ranks, most, alone, with_xdmf) result(yes)
   !< Whether a checkpoint is complete: XH5F v1 checks `/xh5f/version` on every rank file up to `/xh5f/ranks`; XH5F v0
   !< checks XDMF (if used) and that every rank file opens and holds all expected fields.
   character(len=*), intent(in)  :: file      !< First rank's file.
   integer(I4P),     intent(in)  :: ranks     !< Rank files there are.
   integer(I4P),     intent(in)  :: most      !< Most rank files of a checkpoint of the run.
   logical,          intent(in)  :: alone     !< The only checkpoint of the run.
   logical,          intent(in)  :: with_xdmf !< The run writes XDMF files.
   logical                       :: yes       !< Complete.
   character(len=:), allocatable :: name      !< A rank's file.
   type(hdf5_file)               :: h5        !< Open file.
   type(hdf5_error)              :: err       !< Error.
   type(hdf5_error)              :: cerr      !< Close error.
   character(len=:), allocatable :: raw(:)    !< Root dataset names.
   integer(I4P), allocatable     :: order(:)  !< Sorted indices.
   character(len=MESH_NAME_LEN), allocatable :: fnames(:) !< Field names from rank 0.
   integer(I4P), allocatable     :: count_of(:) !< Blocks per field.
   integer(I4P)                  :: expected  !< Expected ranks.
   integer(I4P)                  :: v1_ranks  !< XH5F v1 ranks.
   integer(I4P)                  :: nblocks, here, nf, r, i, f !< Counters.
   character(len=:), allocatable :: first_blk, bname, fn !< Temp names.
   logical                       :: whole     !< XDMF ends.

   yes = .false.
   v1_ranks = 0_I4P
   call probe_v1_ranks(file, v1_ranks)
   if (v1_ranks == -1_I4P) then
      yes = .true.
      return
   elseif (v1_ranks > 0_I4P) then
      if (ranks < v1_ranks) return
      do r = 0_I4P, v1_ranks - 1_I4P
         name = rank_file(file, r)
         if (.not. is_hdf5(name)) return
         call h5%open(name, err)
         if (err%failed()) return
         whole = h5%has('/xh5f/version')
         call h5%close(cerr)
         if (.not. whole .or. cerr%failed()) return
      enddo
      yes = .true.
      return
   endif

   expected = most
   if (with_xdmf) then
      call xdmf_ranks(xdmf_of(file), expected, whole)
      if (.not. whole) return
      if (expected == 0_I4P) expected = most
   elseif (alone) then
      return
   endif
   if (ranks < expected) return
   nblocks = 0_I4P
   nf = 0_I4P
   allocate(fnames(0))
   do r = 0_I4P, expected - 1_I4P
      name = rank_file(file, r)
      if (.not. is_hdf5(name)) return
      call h5%open(name, err)
      if (err%failed()) return
      call h5%names('/', raw, err)
      call h5%close(cerr)
      if (err%failed() .or. cerr%failed()) return
      allocate(order(size(raw)))
      call sort_names(raw, order)
      here = 0_I4P
      first_blk = ''
      do i = 1_I4P, size(raw, kind=I4P)
         bname = block_of_sorted(trim(raw(order(i))), raw, order)
         if (len(bname) > 0) then
            here = here + 1_I4P
            if (here == 1_I4P) first_blk = bname
         endif
      enddo
      if (r == 0_I4P) then
         if (here == 0_I4P) then
            deallocate(order)
            return
         endif
         deallocate(fnames)
         allocate(fnames(size(raw)))
         fnames = ''
         do i = 1_I4P, size(raw, kind=I4P)
            fn = field_of_sorted(trim(raw(i)), first_blk, raw, order)
            if (len(fn) > 0) then
               nf = nf + 1_I4P
               fnames(nf) = fn
            endif
         enddo
         if (nf == 0_I4P) then
            deallocate(order)
            return
         endif
         allocate(count_of(nf))
      endif
      count_of = 0_I4P
      do i = 1_I4P, size(raw, kind=I4P)
         do f = 1_I4P, nf
            if (ends_with(trim(raw(i)), '-'//trim(fnames(f)))) count_of(f) = count_of(f) + 1_I4P
         enddo
      enddo
      deallocate(order)
      if (any(count_of < here)) return
      nblocks = nblocks + here
   enddo
   yes = nblocks > 0_I4P
   endfunction is_complete

   subroutine xdmf_ranks(file, ranks, whole)
   !< The ranks whose files an XDMF file names, 0 if it names none, and whether it is whole: its last tag is there.
   character(len=*), intent(in)  :: file  !< File.
   integer(I4P),     intent(out) :: ranks !< Ranks.
   logical,          intent(out) :: whole !< It ends.
   character(len=1024)           :: line  !< A line.
   integer(I4P)                  :: unit  !< Unit.
   integer(I4P)                  :: ios   !< Status.
   integer(I4P)                  :: first, last !< Digits.
   integer(I4P)                  :: r     !< A rank.

   ranks = 0_I4P
   whole = .false.
   open(newunit=unit, file=file, status='old', action='read', iostat=ios)
   if (ios /= 0_I4P) return
   do
      read(unit, '(A)', iostat=ios) line
      if (index(line, '</Xdmf>') > 0 .and. ios <= 0_I4P) whole = .true.
      if (ios /= 0_I4P) exit
      if (index(line, '.h5:') == 0) cycle
      call rank_digits(line(1:index(line, '.h5:') - 1), first, last)
      if (first == 0_I4P) cycle
      read(line(first:last), *, iostat=ios) r
      if (ios == 0_I4P) ranks = max(ranks, r + 1_I4P)
   enddo
   close(unit)
   endsubroutine xdmf_ranks

   pure function rank_file(file, rank) result(name)
   !< The file of `rank` beside `file`, `...-proc<rank>.h5` with the digits of `file`'s; empty if its name has no rank.
   character(len=*), intent(in)  :: file !< A rank's file.
   integer(I4P),     intent(in)  :: rank !< Rank.
   character(len=:), allocatable :: name !< Its file.
   integer(I4P)                  :: first, last !< Digits of the rank.
   character(len=:), allocatable :: digits !< Rank, as text.

   name = ''
   call rank_digits(file, first, last)
   if (first == 0_I4P) return
   digits = int_str(int(rank, I8P))
   if (len(digits) < last - first + 1_I4P) digits = repeat('0', last - first + 1_I4P - len(digits))//digits
   name = file(1:first - 1)//digits//file(last + 1:)
   endfunction rank_file

   pure subroutine rank_digits(file, first, last)
   !< Where the rank is in a file name, `first` 0 if it has none.
   character(len=*), intent(in)  :: file  !< File.
   integer(I4P),     intent(out) :: first !< First digit.
   integer(I4P),     intent(out) :: last  !< Last digit.
   integer(I4P)                  :: k     !< Position of the mark.

   first = 0_I4P
   last = 0_I4P
   k = index(file, RANK_MARK, back=.true.)
   if (k == 0_I4P) return
   first = k + len(RANK_MARK)
   last = first - 1_I4P
   do while (last < len_trim(file))
      if (index('0123456789', file(last + 1:last + 1)) == 0) exit
      last = last + 1_I4P
   enddo
   if (last < first) first = 0_I4P
   endsubroutine rank_digits

   subroutine find_files(file, files, iostat, iomsg, v1_ranks)
   !< The files of the checkpoint of `file`: those of all the ranks, or the file alone if it is a single shared file
   !< (`v1_ranks == -1`) or its name has no rank.
   character(len=*),                          intent(in)           :: file     !< A file.
   character(len=FILE_NAME_LEN), allocatable, intent(out)          :: files(:) !< Files.
   integer(I4P),                              intent(out)          :: iostat   !< 0 on success.
   character(len=:), allocatable,             intent(out)          :: iomsg    !< Error message.
   integer(I4P),                              intent(in), optional :: v1_ranks !< Ranks from XH5F v1 header.
   integer(I4P), parameter                                         :: BEYOND = 64_I4P !< Ranks looked for after a gap.
   logical                                                         :: exists   !< The file exists.
   logical                                                         :: whole    !< The XDMF file ends.
   integer(I4P)                                                    :: n        !< Files.
   integer(I4P)                                                    :: named    !< Expected ranks.
   integer(I4P)                                                    :: first, last !< Digits of the rank given.
   integer(I4P)                                                    :: given    !< Rank given.
   integer(I4P)                                                    :: ios      !< Status.
   integer(I4P)                                                    :: k        !< Counter.
   integer(I4P)                                                    :: vr       !< Header ranks.

   iostat = 0_I4P
   iomsg = ''
   allocate(files(0))
   vr = 0_I4P
   if (present(v1_ranks)) vr = v1_ranks
   if (len_trim(file) > FILE_NAME_LEN) then
      call fail('the file name is longer than '//int_str(int(FILE_NAME_LEN, I8P))//' characters', iostat, iomsg)
      return
   endif
   inquire(file=trim(file), exist=exists)
   if (.not. exists) then
      call fail(trim(file)//': no such file', iostat, iomsg)
      return
   endif
   if (vr == -1_I4P) then
      deallocate(files)
      allocate(files(1))
      files(1) = trim(file)
      return
   endif
   n = 0_I4P
   call rank_digits(trim(file), first, last)
   if (first > 0_I4P) then
      given = 0_I4P
      read(file(first:last), *, iostat=ios) given
      if (ios /= 0_I4P) given = 0_I4P
      do
         inquire(file=rank_file(trim(file), n), exist=exists)
         if (.not. exists) exit
         n = n + 1_I4P
      enddo
      if (vr > 0_I4P) then
         exists = n < vr
         n = min(n, vr)
      else
         call xdmf_ranks(xdmf_of(trim(file)), named, whole)
         if (named > 0_I4P .and. whole) then
            exists = n < named
            n = min(n, named)
         else
            exists = given >= n
            do k = n + 1_I4P, n + BEYOND
               if (exists) exit
               inquire(file=rank_file(trim(file), k), exist=exists)
            enddo
         endif
      endif
      if (exists) then
         call fail(rank_file(trim(file), n)//': no such file: the checkpoint is incomplete', iostat, iomsg)
         return
      endif
   endif
   deallocate(files)
   allocate(files(max(n, 1_I4P)))
   files(1) = trim(file)
   do k = 1_I4P, n
      files(k) = rank_file(trim(file), k - 1_I4P)
   enddo
   endsubroutine find_files

   function next_name(names, p, q) result(found)
   !< Whether a name starts at `p` in a list of names each ended by a NUL; `q` its last character.
   character(len=*), intent(in)  :: names !< Names.
   integer(I4P),     intent(in)  :: p     !< First character.
   integer(I4P),     intent(out) :: q     !< Last character.
   logical                       :: found !< A name.

   q = p - 1_I4P
   found = p <= len(names)
   if (found) q = p + index(names(p:), achar(0)) - 2_I4P
   endfunction next_name

   pure function ends_with(text, tail) result(yes)
   !< Whether `text` ends with `tail`, after something.
   character(len=*), intent(in) :: text !< Text.
   character(len=*), intent(in) :: tail !< Tail.
   logical                      :: yes  !< It does.

   yes = .false.
   if (len(text) <= len(tail)) return
   yes = text(len(text) - len(tail) + 1:) == tail
   endfunction ends_with

   subroutine axes_known(mesh, file, iostat, iomsg)
   !< Null axes not given: an error if an axis has one cell on every block, as a 2D run's third one.
   type(mesh_object),             intent(inout) :: mesh   !< Mesh, no null axes if none can be.
   character(len=*),              intent(in)    :: file   !< File.
   integer(I4P),                  intent(out)   :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg  !< Error message.
   logical                                      :: one(3) !< One cell on every block.
   character(len=:), allocatable                :: axes   !< Their names.
   integer(I4P)                                 :: a, b   !< Counters.

   iostat = 0_I4P
   iomsg = ''
   mesh%null_axis = .false.
   one = .true.
   do b = 1_I4P, size(mesh%blocks, kind=I4P)
      one = one .and. mesh%blocks(b)%cells == 1_I4P
   enddo
   if (.not. any(one)) return
   axes = ''
   do a = 1_I4P, 3_I4P
      if (one(a)) axes = axes//AXIS_NAME(a)
   enddo
   call fail(trim(file)//': one cell along '//axes//' on every block, and the file does not say which axes the run does '// &
             'not vary along: give them (`null '//axes//'`)', iostat, iomsg)
   endsubroutine axes_known

   pure function any_touch(mesh) result(yes)
   !< Whether two blocks of the mesh share a part of a face.
   type(mesh_object), intent(in) :: mesh   !< Mesh.
   logical                       :: yes    !< They do.
   real(R8P)                     :: tol(3) !< Round-off.
   real(R8P)                     :: low(3), high(3) !< Common box.
   integer(I4P)                  :: p, q   !< Counters.

   yes = .true.
   do p = 1_I4P, size(mesh%blocks, kind=I4P)
      do q = p + 1_I4P, size(mesh%blocks, kind=I4P)
         tol = 1.0e-3_R8P * min(mesh%blocks(p)%spacing, mesh%blocks(q)%spacing)
         low = max(mesh%blocks(p)%lo, mesh%blocks(q)%lo)
         high = min(mesh%blocks(p)%hi, mesh%blocks(q)%hi)
         if (all(high - low > -tol) .and. count(high - low > tol) == 2) return
      enddo
   enddo
   yes = .false.
   endfunction any_touch

   pure function xdmf_of(file) result(name)
   !< The XDMF file of a checkpoint's file: its name without the rank.
   character(len=*), intent(in)  :: file !< File.
   character(len=:), allocatable :: name !< XDMF file.
   integer(I4P)                  :: k    !< Position.

   k = index(file, RANK_MARK, back=.true.)
   if (k == 0_I4P) k = index(file, '.', back=.true.)
   if (k == 0_I4P) k = len(file) + 1_I4P
   name = file(1:k - 1)//'.xdmf'
   endfunction xdmf_of

   function xdmf_time(file) result(time)
   !< The time of an XDMF file, its first `<Time Value="...">`; NaN if there is none.
   character(len=*), intent(in) :: file !< File.
   real(R8P)                    :: time !< Time.
   character(len=512)           :: line !< A line.
   integer(I4P)                 :: unit !< Unit.
   integer(I4P)                 :: ios  !< Status.
   integer(I4P)                 :: k, q !< Positions.

   time = ieee_value(1.0_R8P, ieee_quiet_nan)
   open(newunit=unit, file=file, status='old', action='read', iostat=ios)
   if (ios /= 0_I4P) return
   do
      read(unit, '(A)', iostat=ios) line
      if (ios /= 0_I4P) exit
      k = index(line, '<Time Value="')
      if (k == 0_I4P) cycle
      k = k + len('<Time Value="')
      q = index(line(k:), '"')
      if (q < 2_I4P) exit
      read(line(k:k + q - 2), *, iostat=ios) time
      if (ios /= 0_I4P) time = ieee_value(1.0_R8P, ieee_quiet_nan)
      exit
   enddo
   close(unit)
   endfunction xdmf_time

   pure subroutine fail(message, iostat, iomsg)
   !< Set an error.
   character(len=*),              intent(in)  :: message !< Message.
   integer(I4P),                  intent(out) :: iostat  !< 1.
   character(len=:), allocatable, intent(out) :: iomsg   !< Message.

   iostat = 1_I4P
   iomsg = message
   endsubroutine fail

   subroutine swmr_open(self, file, iostat, iomsg)
   !< Open an HDF5/XH5F file for live HDFor SWMR watching (`h5%refresh` on subsequent `poll` calls).
   class(xh5f_swmr_watcher),      intent(inout) :: self
   character(len=*),              intent(in)    :: file
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg
   type(hdf5_error)                             :: err
   type(hdf5_info)                              :: about
   logical                                      :: ex

   call self%close()
   iostat = 0_I4P ; iomsg = ''
   inquire(file=trim(file), exist=ex)
   if (.not. ex) then
      call fail(trim(file)//': no such file', iostat, iomsg) ; return
   endif
   if (.not. is_hdf5(trim(file))) then
      call fail(trim(file)//': not an HDF5 file, or incomplete', iostat, iomsg) ; return
   endif
   call self%h5%open(trim(file), err)
   if (err%failed()) then
      call fail(trim(file)//': '//trim(err%message), iostat, iomsg) ; return
   endif
   self%filename = trim(file)
   self%is_open = .true.
   call self%h5%info('/', about, err)
   self%swmr_v3 = (.not. err%failed()) .and. (about%superblock == 3_I8P)
   call swmr_sample_state(self%h5, trim(file), self%last_iter, self%last_time, self%last_size, self%last_nkeys, iostat)
   if (iostat /= 0_I4P) then
      call self%close()
      iomsg = trim(file)//': unreadable HDF5 state'
   endif
   endsubroutine swmr_open

   subroutine swmr_poll(self, changed, iteration, time, iostat, iomsg)
   !< Refresh an open SWMR file via HDFor `h5%refresh`; reports `changed=.true.` only on a complete readable flush.
   class(xh5f_swmr_watcher),      intent(inout) :: self
   logical,                       intent(out)   :: changed
   integer(I8P),                  intent(out)   :: iteration
   real(R8P),                     intent(out)   :: time
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg
   type(hdf5_error)                             :: err
   type(hdf5_info)                              :: about
   integer(I8P)                                 :: it_now, sz_now, nk_now
   real(R8P)                                    :: t_now
   integer(I4P)                                 :: ios

   changed = .false.
   iteration = self%last_iter
   time = self%last_time
   iostat = 0_I4P ; iomsg = ''
   if (.not. self%is_open) then
      call fail('swmr_poll: watcher is not open', iostat, iomsg) ; return
   endif

   call self%h5%refresh(err)
   if (err%failed()) return ! transient partial write: keep previous state, never error out
   call self%h5%info('/', about, err)
   if (err%failed()) return
   self%swmr_v3 = (about%superblock == 3_I8P)
   call swmr_sample_state(self%h5, self%filename, it_now, t_now, sz_now, nk_now, ios)
   if (ios /= 0_I4P) return

   if (it_now /= self%last_iter .or. sz_now /= self%last_size .or. nk_now /= self%last_nkeys .or. &
       t_now /= self%last_time) then
      self%last_iter = it_now
      self%last_time = t_now
      self%last_size = sz_now
      self%last_nkeys = nk_now
      iteration = it_now
      time = t_now
      changed = .true.
   endif
   endsubroutine swmr_poll

   subroutine swmr_close(self)
   !< Close the underlying HDFor SWMR handle if open.
   class(xh5f_swmr_watcher), intent(inout) :: self
   type(hdf5_error)                        :: err

   if (self%is_open) then
      call self%h5%close(err)
      self%is_open = .false.
   endif
   self%swmr_v3 = .false.
   self%last_iter = -1_I8P
   self%last_size = -1_I8P
   self%last_nkeys = -1_I8P
   self%last_time = 0.0_R8P
   if (allocated(self%filename)) deallocate(self%filename)
   endsubroutine swmr_close

   subroutine xh5f_swmr_probe(file, fingerprint, readable)
   !< Probe an HDF5/SWMR file via HDFor `open`+`refresh`; sets `readable=.false.` on partial/truncated writes.
   character(len=*), intent(in)  :: file
   integer(I8P),     intent(out) :: fingerprint(2)
   logical,          intent(out) :: readable
   type(hdf5_file)               :: h5
   type(hdf5_error)              :: err, cerr
   integer(I8P)                  :: it_now, sz_now, nk_now
   real(R8P)                     :: t_now
   integer(I4P)                  :: ios
   logical                       :: ex

   fingerprint = 0_I8P
   readable = .false.
   inquire(file=trim(file), exist=ex)
   if (.not. ex) return
   if (.not. is_hdf5(trim(file))) return
   call h5%open(trim(file), err)
   if (err%failed()) return
   call h5%refresh(err)
   if (.not. err%failed()) then
      call swmr_sample_state(h5, trim(file), it_now, t_now, sz_now, nk_now, ios)
      if (ios == 0_I4P) then
         fingerprint(1) = sz_now
         fingerprint(2) = it_now * 1315423911_I8P + nk_now * 2654435761_I8P + transfer(t_now, 0_I8P)
         readable = .true.
      endif
   endif
   call h5%close(cerr)
   endsubroutine xh5f_swmr_probe

   subroutine swmr_sample_state(h5, file, it_now, t_now, sz_now, nk_now, iostat)
   !< Inspect readable HDF5 state (superblock + `/xh5f` iteration/time + root dataset count + file size).
   type(hdf5_file),  intent(inout) :: h5
   character(len=*), intent(in)    :: file
   integer(I8P),     intent(out)   :: it_now, sz_now, nk_now
   real(R8P),        intent(out)   :: t_now
   integer(I4P),     intent(out)   :: iostat
   type(hdf5_error)                :: err
   type(hdf5_info)                 :: about
   character(len=:), allocatable   :: keys(:)
   integer(I8P),     allocatable   :: ddims(:)
   integer(I8P)                    :: sz
   integer(I4P)                    :: k

   iostat = 0_I4P
   it_now = 0_I8P ; t_now = 0.0_R8P ; sz_now = 0_I8P ; nk_now = 0_I8P
   inquire(file=trim(file), size=sz)
   if (sz <= 0_I8P) then
      iostat = 1_I4P ; return
   endif
   sz_now = sz
   call h5%info('/', about, err)
   if (err%failed()) then
      iostat = 1_I4P ; return
   endif
   call h5%names('/', keys, err)
   if (err%failed()) then
      iostat = 1_I4P ; return
   endif
   if (allocated(keys)) then
      nk_now = size(keys, kind=I8P)
      do k = 1_I4P, size(keys, kind=I4P)
         call h5%dims('/'//trim(keys(k)), ddims, err)
         if (.not. err%failed() .and. allocated(ddims)) nk_now = nk_now + sum(ddims)
      enddo
   endif
   if (h5%has('/xh5f/time_iteration')) then
      call h5%read('/xh5f/time_iteration', it_now, err, convert=.true.)
      if (err%failed()) then
         iostat = 1_I4P ; return
      endif
   endif
   if (h5%has('/xh5f/time')) then
      call h5%read('/xh5f/time', t_now, err)
      if (err%failed()) then
         iostat = 1_I4P ; return
      endif
   endif
   endsubroutine swmr_sample_state
endmodule foresight_mesh_xh5f
