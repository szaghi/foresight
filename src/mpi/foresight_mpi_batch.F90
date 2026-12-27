!< foresight_mpi_batch, optional MPI batch runner for rank-per-frame orbits, transients, and HDFor-MPI shared I/O.
module foresight_mpi_batch
!< foresight_mpi_batch, optional MPI batch runner (Phase 7.3 of szaghi/foresight#16).
!<
!< Excluded from all serial builds (`src/mpi/`); serial `foresight` has zero `use mpi` or `use mpi_f08`.
!< Provides:
!< - `mpi_batch_orbit`: distributes 360-degree camera orbit frames across MPI ranks using `render_orbit` striding;
!<   rank 0 writes the deterministic `frames.txt` manifest after `MPI_Barrier` (byte-identical to serial).
!< - `mpi_batch_transient`: distributes multi-checkpoint transient frames across MPI ranks using
!<   `render_transient_script` striding; rank 0 writes `frames.txt` (byte-identical to serial).
!< - `mpi_load_xh5f_shared`: reads a shared HDF5/XH5F v1 checkpoint collectively via `HDFor`'s `mpi_store(comm)`
!<   (rank 0 reads & broadcasts HDF5 metadata once; each rank reads its own assigned blocks via independent MPI-IO).
use foresight_batch, only : batch_manifest_object, ensure_directory, frame_filename, orbit_spec_object, render_orbit, &
                            render_transient_script
use foresight_mesh, only : mesh_object
use foresight_mesh_xh5f, only : FILE_NAME_LEN
use foresight_render3d, only : scene3d_object
use hdfor, only : hdf5_error, hdf5_file
use hdfor_mpi, only : mpi_store
use mpi_f08
use penf, only : I4P, I8P, R8P

implicit none
private
public :: mpi_batch_orbit
public :: mpi_batch_transient
public :: mpi_load_xh5f_shared

contains
   subroutine mpi_batch_orbit(comm, scene, orbit, out_dir, prefix, manifest, iostat, iomsg)
   !< Render a 360-degree camera orbit across all ranks of `comm` (rank-per-frame, byte-identical to serial).
   type(MPI_Comm),                intent(in)    :: comm
   type(scene3d_object),          intent(inout) :: scene
   type(orbit_spec_object),       intent(in)    :: orbit
   character(len=*),              intent(in)    :: out_dir
   character(len=*),              intent(in)    :: prefix
   type(batch_manifest_object),   intent(out)   :: manifest
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg
   integer                                      :: me, nprocs, mpi_err, lstat, gstat
   integer(I4P)                                 :: k
   real(R8P)                                    :: tfrac, az
   character(len=:), allocatable                :: fname, mpath
   type(batch_manifest_object)                  :: local_man

   iostat = 0_I4P ; iomsg = ''
   call MPI_Comm_rank(comm, me, mpi_err)
   call MPI_Comm_size(comm, nprocs, mpi_err)

   if (me == 0) call ensure_directory(out_dir, iostat, iomsg)
   lstat = int(iostat)
   call MPI_Allreduce(lstat, gstat, 1, MPI_INTEGER, MPI_MAX, comm, mpi_err)
   if (gstat /= 0) then
      iostat = 1_I4P
      if (len(iomsg) == 0) iomsg = 'mpi_batch_orbit: failed to create output directory'
      return
   endif
   call MPI_Barrier(comm, mpi_err)

   call render_orbit(scene, orbit, out_dir, prefix, local_man, iostat, iomsg, &
                     frame_start=int(me + 1, I4P), frame_end=orbit%n_frames, frame_step=int(nprocs, I4P), &
                     write_manifest=.false.)
   lstat = int(iostat)
   call MPI_Allreduce(lstat, gstat, 1, MPI_INTEGER, MPI_MAX, comm, mpi_err)
   if (gstat /= 0) then
      iostat = 1_I4P
      if (len(iomsg) == 0) iomsg = 'mpi_batch_orbit: one or more ranks failed rendering orbit frames'
      return
   endif

   call MPI_Barrier(comm, mpi_err)
   call manifest%init(orbit%n_frames)
   do k = 1_I4P, orbit%n_frames
      az = orbit%azimuth_at(k)
      if (orbit%n_frames > 1_I4P) then
         tfrac = real(k - 1_I4P, R8P) / real(orbit%n_frames, R8P)
      else
         tfrac = 0.0_R8P
      endif
      fname = base_only(frame_filename(out_dir, prefix, k, 'png'))
      call manifest%add(k, fname, time=tfrac, iteration=int(k, I8P), azimuth_deg=az)
   enddo
   if (me == 0) then
      mpath = join_path(out_dir, 'frames.txt')
      call manifest%write(mpath, iostat, iomsg)
   endif
   lstat = int(iostat)
   call MPI_Allreduce(lstat, gstat, 1, MPI_INTEGER, MPI_MAX, comm, mpi_err)
   if (gstat /= 0) iostat = 1_I4P
   call MPI_Barrier(comm, mpi_err)
   endsubroutine mpi_batch_orbit

   subroutine mpi_batch_transient(comm, script_text, out_dir, prefix, files, iterations, times, manifest, iostat, iomsg, &
                                  theme, ext)
   !< Render a multi-checkpoint transient sequence across all ranks of `comm` (rank-per-frame, byte-identical to serial).
   type(MPI_Comm),                intent(in)           :: comm
   character(len=*),              intent(in)           :: script_text
   character(len=*),              intent(in)           :: out_dir
   character(len=*),              intent(in)           :: prefix
   character(len=*),              intent(in)           :: files(:)
   integer(I8P),                  intent(in)           :: iterations(:)
   real(R8P),                     intent(in)           :: times(:)
   type(batch_manifest_object),   intent(out)          :: manifest
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   character(len=*),              intent(in), optional :: theme
   character(len=*),              intent(in), optional :: ext
   integer                                             :: me, nprocs, mpi_err, lstat, gstat
   integer(I4P)                                        :: nf, k
   character(len=:), allocatable                       :: fext, fname, mpath
   type(batch_manifest_object)                         :: local_man

   iostat = 0_I4P ; iomsg = ''
   call MPI_Comm_rank(comm, me, mpi_err)
   call MPI_Comm_size(comm, nprocs, mpi_err)
   nf = size(files, kind=I4P)
   fext = 'png' ; if (present(ext)) fext = trim(adjustl(ext))

   if (me == 0) call ensure_directory(out_dir, iostat, iomsg)
   lstat = int(iostat)
   call MPI_Allreduce(lstat, gstat, 1, MPI_INTEGER, MPI_MAX, comm, mpi_err)
   if (gstat /= 0) then
      iostat = 1_I4P
      if (len(iomsg) == 0) iomsg = 'mpi_batch_transient: failed to create output directory'
      return
   endif
   call MPI_Barrier(comm, mpi_err)

   call render_transient_script(script_text, out_dir, prefix, files, iterations, times, local_man, iostat, iomsg, &
                                theme=theme, ext=fext, frame_start=int(me + 1, I4P), frame_end=nf, &
                                frame_step=int(nprocs, I4P), write_manifest=.false.)
   lstat = int(iostat)
   call MPI_Allreduce(lstat, gstat, 1, MPI_INTEGER, MPI_MAX, comm, mpi_err)
   if (gstat /= 0) then
      iostat = 1_I4P
      if (len(iomsg) == 0) iomsg = 'mpi_batch_transient: one or more ranks failed rendering transient frames'
      return
   endif

   call MPI_Barrier(comm, mpi_err)
   call manifest%init(nf)
   do k = 1_I4P, nf
      fname = base_only(frame_filename(out_dir, prefix, k, fext))
      call manifest%add(k, fname, time=times(k), iteration=iterations(k), azimuth_deg=0.0_R8P)
   enddo
   if (me == 0) then
      mpath = join_path(out_dir, 'frames.txt')
      call manifest%write(mpath, iostat, iomsg)
   endif
   lstat = int(iostat)
   call MPI_Allreduce(lstat, gstat, 1, MPI_INTEGER, MPI_MAX, comm, mpi_err)
   if (gstat /= 0) iostat = 1_I4P
   call MPI_Barrier(comm, mpi_err)
   endsubroutine mpi_batch_transient

   subroutine mpi_load_xh5f_shared(comm, file, field_name, mesh, local_blocks, iostat, iomsg)
   !< Open a shared XH5F v1 HDF5 file collectively via `HDFor` `mpi_store`, reading only this rank's assigned blocks.
   !<
   !< Rank 0 reads HDF5 metadata once and broadcasts it to all ranks inside `HDFor%open(..., store=mpi_store(...))`;
   !< each rank then reads its strided subset of blocks (`mod(b - 1, nprocs) == me`) via independent MPI-IO.
   type(MPI_Comm),                intent(in)  :: comm
   character(len=*),              intent(in)  :: file
   character(len=*),              intent(in)  :: field_name
   type(mesh_object),             intent(out) :: mesh
   integer(I4P), allocatable,     intent(out) :: local_blocks(:) !< Global 1-based block IDs owned by this rank.
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   type(hdf5_file)                            :: h5
   type(hdf5_error)                           :: err, cerr
   integer                                    :: me, nprocs, mpi_err
   integer(I4P)                               :: nb_tot, nb_loc, b, lb, ng(2,3)
   integer(I8P)                               :: iter
   real(R8P)                                  :: tval, lo(3), sp(3)
   integer(I4P)                               :: cells(3)
   real(R8P), allocatable                     :: vals(:,:,:)
   character(len=32)                          :: bname, grp

   iostat = 0_I4P ; iomsg = ''
   allocate(local_blocks(0))
   call MPI_Comm_rank(comm, me, mpi_err)
   call MPI_Comm_size(comm, nprocs, mpi_err)

   call h5%open(trim(file), err, store=mpi_store(comm%MPI_VAL))
   if (err%failed()) then
      iostat = 1_I4P ; iomsg = 'mpi_load_xh5f_shared: '//trim(err%message) ; return
   endif

   nb_tot = 0_I4P ; iter = 0_I8P ; tval = 0.0_R8P ; ng = 0_I4P
   if (h5%has('/xh5f/n_blocks')) call h5%read('/xh5f/n_blocks', nb_tot, err)
   if (h5%has('/xh5f/time_iteration')) call h5%read('/xh5f/time_iteration', iter, err)
   if (h5%has('/xh5f/time')) call h5%read('/xh5f/time', tval, err)
   if (nb_tot < 1_I4P) then
      call h5%close(cerr)
      iostat = 1_I4P ; iomsg = 'mpi_load_xh5f_shared: missing /xh5f/n_blocks in '//trim(file) ; return
   endif

   nb_loc = 0_I4P
   do b = 1_I4P, nb_tot
      if (mod(b - 1_I4P, int(nprocs, I4P)) == int(me, I4P)) nb_loc = nb_loc + 1_I4P
   enddo
   deallocate(local_blocks)
   allocate(local_blocks(nb_loc))
   call mesh%init(max(nb_loc, 1_I4P), [trim(field_name)], time=tval, iteration=iter)

   lb = 0_I4P
   do b = 1_I4P, nb_tot
      if (mod(b - 1_I4P, int(nprocs, I4P)) /= int(me, I4P)) cycle
      lb = lb + 1_I4P
      local_blocks(lb) = b
      write(bname, '(A,I4.4)') 'blk', b
      grp = '/'//trim(bname)
      call h5%read(trim(grp)//'/origin', lo, err)
      if (.not. err%failed()) call h5%read(trim(grp)//'/spacing', sp, err)
      if (.not. err%failed()) call h5%read(trim(grp)//'/cells', cells, err)
      if (.not. err%failed()) call h5%read_allocatable(trim(grp)//'/'//trim(field_name), vals, err)
      if (err%failed()) then
         iostat = 1_I4P ; iomsg = 'mpi_load_xh5f_shared: '//trim(err%message)
         call h5%close(cerr)
         return
      endif
      call mesh%set_block(lb, trim(bname), lo, sp, cells, ghosts=ng, iostat=iostat, iomsg=iomsg)
      if (iostat == 0_I4P) call mesh%set_field(lb, trim(field_name), vals, iostat, iomsg)
      if (iostat /= 0_I4P) then
         call h5%close(cerr)
         return
      endif
   enddo

   call h5%close(cerr)
   if (cerr%failed()) then
      iostat = 1_I4P ; iomsg = 'mpi_load_xh5f_shared: '//trim(cerr%message)
   endif
   endsubroutine mpi_load_xh5f_shared

   pure function base_only(path) result(name)
   character(len=*), intent(in)  :: path
   character(len=:), allocatable :: name
   integer(I4P)                  :: s

   s = max(index(trim(path), '/', back=.true., kind=I4P), index(trim(path), achar(92), back=.true., kind=I4P))
   name = trim(path(s + 1_I4P:))
   endfunction base_only

   pure function join_path(dir, name) result(full)
   character(len=*), intent(in)  :: dir, name
   character(len=:), allocatable :: full, d

   d = trim(adjustl(dir))
   if (len(d) == 0 .or. d == '.') then
      full = trim(name)
   elseif (d(len(d):len(d)) == '/' .or. d(len(d):len(d)) == achar(92)) then
      full = d//trim(name)
   else
      full = d//'/'//trim(name)
   endif
   endfunction join_path
endmodule foresight_mpi_batch
