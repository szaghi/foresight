!< foresight_mpi_batch_test, verify MPI rank-per-frame orbit/transient byte parity and HDFor-MPI shared loading.
program foresight_mpi_batch_test
!< foresight_mpi_batch_test, Phase 7.3 verification:
!< 1. 12-frame 360-deg orbit: `mpi_batch_orbit` across all MPI ranks matches serial `render_orbit` byte-for-byte
!<    (all 12 PNGs + `frames.txt`).
!< 2. 12-frame `.vti` transient: `mpi_batch_transient` across all MPI ranks matches serial `render_transient_script`
!<    byte-for-byte (all 12 PNGs + `frames.txt`).
!< 3. Shared HDF5/XH5F v1 checkpoint written via `HDFor` `mpi_store(comm)` across ranks and read back via
!<    `mpi_load_xh5f_shared` with exact 0.0 field error on every rank.
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use foresight, only : batch_manifest_object, discover_checkpoints, ensure_directory, frame_filename, &
                      isosurface_object, mesh_object, orbit_spec_object, render_orbit, render_transient_script, &
                      scene3d_object, write_vtk, I4P, I8P, R8P
use foresight_mesh_xh5f, only : FILE_NAME_LEN
use foresight_mpi_batch, only : mpi_batch_orbit, mpi_batch_transient, mpi_load_xh5f_shared
use hdfor, only : hdf5_error, hdf5_file
use hdfor_mpi, only : mpi_store
use mpi_f08

implicit none
character(len=*), parameter :: WORK = 'build/foresight_mpi_batch_test'
integer                     :: me, nprocs, mpi_err, lok, gok, rc, cstat
logical                     :: ok

call MPI_Init(mpi_err)
call MPI_Comm_rank(MPI_COMM_WORLD, me, mpi_err)
call MPI_Comm_size(MPI_COMM_WORLD, nprocs, mpi_err)

ok = .true.
if (me == 0) call execute_command_line('rm -rf "'//WORK//'"', exitstat=rc, cmdstat=cstat)
call MPI_Barrier(MPI_COMM_WORLD, mpi_err)

call check_mpi_orbit(ok)
call check_mpi_transient(ok)
call check_mpi_hdfor_shared(ok)

call MPI_Barrier(MPI_COMM_WORLD, mpi_err)
if (me == 0) call execute_command_line('rm -rf "'//WORK//'"', exitstat=rc, cmdstat=cstat)

lok = merge(1, 0, ok)
call MPI_Allreduce(lok, gok, 1, MPI_INTEGER, MPI_MIN, MPI_COMM_WORLD, mpi_err)
if (me == 0) then
   if (gok == 1) then
      write(output_unit, '(A,I0,A)') 'foresight_mpi_batch_test (np=', nprocs, '): all 3 checks passed.'
   else
      write(error_unit, '(A)') 'foresight_mpi_batch_test: FAILED.'
   endif
endif
call MPI_Finalize(mpi_err)
if (gok /= 1) error stop 1

contains
   subroutine check_mpi_orbit(ok)
   !< Verify 12-frame orbit rendered by `mpi_batch_orbit` is byte-identical to serial `render_orbit`.
   logical, intent(inout)        :: ok
   integer(I4P), parameter       :: N = 20_I4P
   real(R8P)                     :: f(N, N, N), col(N, N, N), x, y, z, dx
   type(isosurface_object)       :: iso
   type(scene3d_object)          :: sc
   type(orbit_spec_object)       :: orb
   type(batch_manifest_object)   :: man_s, man_m
   integer(I4P)                  :: i, j, k, ios, diffs
   character(len=:), allocatable :: msg, sdir, mdir

   sdir = WORK//'/orbit_serial'
   mdir = WORK//'/orbit_mpi'
   dx = 3.0_R8P / real(N - 1_I4P, R8P)
   do k = 1_I4P, N
      z = -1.5_R8P + real(k - 1_I4P, R8P) * dx
      do j = 1_I4P, N
         y = -1.5_R8P + real(j - 1_I4P, R8P) * dx
         do i = 1_I4P, N
            x = -1.5_R8P + real(i - 1_I4P, R8P) * dx
            f(i, j, k) = (x / 1.1_R8P)**2 + (y / 0.7_R8P)**2 + (z / 0.85_R8P)**2
            col(i, j, k) = x - 0.5_R8P * y + 0.3_R8P * z
         enddo
      enddo
   enddo
   call iso%extract_grid(f, [-1.5_R8P, -1.5_R8P, -1.5_R8P], [dx, dx, dx], 0.85_R8P, color_field=col)
   call sc%init(width=128_I4P, height=96_I4P, background='#ffffff', ssao=.true.)
   call sc%add_isosurface(iso, palette='viridis', clim=[-1.5_R8P, 1.5_R8P])
   call orb%init(focal=[0.0_R8P, 0.0_R8P, 0.0_R8P], radius=4.8_R8P, elevation_deg=22.0_R8P, n_frames=12_I4P)

   if (me == 0) then
      call render_orbit(sc, orb, sdir, 'orb', man_s, ios, msg)
      if (ios /= 0_I4P) then
         write(error_unit, '(A)') '  FAIL serial orbit: '//msg
         ok = .false.
      endif
   endif
   call MPI_Barrier(MPI_COMM_WORLD, mpi_err)

   call mpi_batch_orbit(MPI_COMM_WORLD, sc, orb, mdir, 'orb', man_m, ios, msg)
   if (ios /= 0_I4P .or. man_m%n /= 12_I4P) then
      if (me == 0) write(error_unit, '(A)') '  FAIL mpi_batch_orbit: '//msg
      ok = .false.
      return
   endif

   if (me == 0) then
      diffs = 0_I4P
      do k = 1_I4P, 12_I4P
         if (.not. same_bytes(frame_filename(sdir, 'orb', k, 'png'), frame_filename(mdir, 'orb', k, 'png'))) &
            diffs = diffs + 1_I4P
      enddo
      if (.not. same_bytes(sdir//'/frames.txt', mdir//'/frames.txt')) diffs = diffs + 1_I4P
      if (diffs /= 0_I4P) then
         write(error_unit, '(A,I0)') '  FAIL mpi orbit byte diffs=', diffs
         ok = .false.
      else
         write(output_unit, '(A)') '  ok mpi_batch_orbit: 12 PNGs + frames.txt byte-identical to serial (0 diffs)'
      endif
   endif
   endsubroutine check_mpi_orbit

   subroutine check_mpi_transient(ok)
   !< Verify 12-frame transient rendered by `mpi_batch_transient` is byte-identical to serial.
   logical, intent(inout)                    :: ok
   type(mesh_object)                         :: mesh
   integer(I4P), parameter                   :: NX = 12_I4P, NY = 12_I4P, NZ = 2_I4P
   real(R8P), allocatable                    :: vals(:,:,:)
   character(len=FILE_NAME_LEN), allocatable :: files(:)
   integer(I8P),                 allocatable :: iters(:)
   real(R8P),                    allocatable :: times(:)
   type(batch_manifest_object)               :: man_s, man_m
   integer(I4P)                              :: s, i, j, k, ios, diffs
   real(R8P)                                 :: xc, x, y, tval
   character(len=:), allocatable             :: cdir, sdir, mdir, msg, script
   character(len=1), parameter               :: nl = new_line('a')

   cdir = WORK//'/ckpts'
   sdir = WORK//'/trans_serial'
   mdir = WORK//'/trans_mpi'
   if (me == 0) then
      call ensure_directory(cdir, ios, msg)
      allocate(vals(NX, NY, NZ))
      do s = 1_I4P, 12_I4P
         tval = 0.1_R8P * real(s - 1_I4P, R8P)
         xc = -0.5_R8P + real(s - 1_I4P, R8P) / 11.0_R8P
         do k = 1_I4P, NZ
            do j = 1_I4P, NY
               y = -1.0_R8P + 2.0_R8P * (real(j, R8P) - 0.5_R8P) / real(NY, R8P)
               do i = 1_I4P, NX
                  x = -1.0_R8P + 2.0_R8P * (real(i, R8P) - 0.5_R8P) / real(NX, R8P)
                  vals(i, j, k) = exp(-((x - xc)**2 + y**2) / 0.2_R8P)
               enddo
            enddo
         enddo
         call mesh%init(1_I4P, ['rho'], time=tval, iteration=int(s * 10_I4P, I8P))
         call mesh%set_block(1_I4P, 'b1', [-1.0_R8P, -1.0_R8P, -0.2_R8P], &
                             [2.0_R8P / real(NX, R8P), 2.0_R8P / real(NY, R8P), 0.4_R8P / real(NZ, R8P)], &
                             [NX, NY, NZ], iostat=ios, iomsg=msg)
         call mesh%set_field(1_I4P, 'rho', vals, ios, msg)
         call write_vtk(frame_filename(cdir, 'run', s * 10_I4P, 'vti'), mesh, ios, msg)
      enddo
   endif
   call MPI_Barrier(MPI_COMM_WORLD, mpi_err)

   call discover_checkpoints(cdir//'/run', files, iters, times, ios, msg)
   if (ios /= 0_I4P .or. size(files) /= 12_I4P) then
      if (me == 0) write(error_unit, '(A)') '  FAIL discover_checkpoints: '//msg
      ok = .false. ; return
   endif
   do s = 1_I4P, 12_I4P
      times(s) = 0.1_R8P * real(s - 1_I4P, R8P)
   enddo
   script = 'set terminal png size 140,110'//nl//'set palette magma'//nl//'set cbrange [0:1]'//nl// &
            'plot "{{FILE}}" mesh field "rho" slice z 0.0 with image'

   if (me == 0) then
      call render_transient_script(script, sdir, 'tr', files, iters, times, man_s, ios, msg)
      if (ios /= 0_I4P) then
         write(error_unit, '(A)') '  FAIL serial transient: '//msg
         ok = .false.
      endif
   endif
   call MPI_Barrier(MPI_COMM_WORLD, mpi_err)

   call mpi_batch_transient(MPI_COMM_WORLD, script, mdir, 'tr', files, iters, times, man_m, ios, msg)
   if (ios /= 0_I4P .or. man_m%n /= 12_I4P) then
      if (me == 0) write(error_unit, '(A)') '  FAIL mpi_batch_transient: '//msg
      ok = .false. ; return
   endif

   if (me == 0) then
      diffs = 0_I4P
      do s = 1_I4P, 12_I4P
         if (.not. same_bytes(frame_filename(sdir, 'tr', s, 'png'), frame_filename(mdir, 'tr', s, 'png'))) &
            diffs = diffs + 1_I4P
      enddo
      if (.not. same_bytes(sdir//'/frames.txt', mdir//'/frames.txt')) diffs = diffs + 1_I4P
      if (diffs /= 0_I4P) then
         write(error_unit, '(A,I0)') '  FAIL mpi transient byte diffs=', diffs
         ok = .false.
      else
         write(output_unit, '(A)') '  ok mpi_batch_transient: 12 PNGs + frames.txt byte-identical to serial (0 diffs)'
      endif
   endif
   endsubroutine check_mpi_transient

   subroutine check_mpi_hdfor_shared(ok)
   !< Write a 4-block shared HDF5 file via HDFor `mpi_store`, read back distributed blocks via `mpi_load_xh5f_shared`.
   logical, intent(inout)        :: ok
   integer(I4P), parameter       :: NB = 4_I4P, NC = 6_I4P
   type(hdf5_file)               :: h5
   type(hdf5_error)              :: err
   type(mesh_object)             :: mesh
   integer(I4P), allocatable     :: loc(:)
   real(R8P)                     :: vals(NC, NC, NC), lo(3), sp(3), max_err
   integer(I4P)                  :: b, lb, i, j, k, owner, cells(3), ios
   character(len=32)             :: grp
   character(len=:), allocatable :: h5path, msg

   h5path = WORK//'/shared_xh5f.h5'
   if (me == 0) call ensure_directory(WORK, ios, msg)
   call MPI_Barrier(MPI_COMM_WORLD, mpi_err)

   call h5%create(h5path, err, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   if (err%failed()) then
      if (me == 0) write(error_unit, '(A)') '  FAIL hdfor mpi create: '//trim(err%message)
      ok = .false. ; return
   endif
   call h5%declare('/xh5f/n_blocks', 0_I4P, [integer(I8P) ::], err, owner=0_I4P)
   call h5%declare('/xh5f/time_iteration', 0_I8P, [integer(I8P) ::], err, owner=0_I4P)
   call h5%declare('/xh5f/time', 0.0_R8P, [integer(I8P) ::], err, owner=0_I4P)
   do b = 1_I4P, NB
      owner = mod(b - 1_I4P, int(nprocs, I4P))
      write(grp, '(A,I4.4)') '/blk', b
      call h5%declare(trim(grp)//'/origin', 0.0_R8P, [3_I8P], err, owner=owner)
      call h5%declare(trim(grp)//'/spacing', 0.0_R8P, [3_I8P], err, owner=owner)
      call h5%declare(trim(grp)//'/cells', 0_I4P, [3_I8P], err, owner=owner)
      call h5%declare(trim(grp)//'/rho', 0.0_R8P, [int(NC, I8P), int(NC, I8P), int(NC, I8P)], err, owner=owner)
   enddo

   if (me == 0) then
      call h5%write('/xh5f/n_blocks', NB, err)
      call h5%write('/xh5f/time_iteration', 42_I8P, err)
      call h5%write('/xh5f/time', 1.25_R8P, err)
   endif
   sp = [0.25_R8P, 0.25_R8P, 0.25_R8P]
   cells = [NC, NC, NC]
   do b = 1_I4P, NB
      owner = mod(b - 1_I4P, int(nprocs, I4P))
      if (me /= owner) cycle
      write(grp, '(A,I4.4)') '/blk', b
      lo = [real(b - 1_I4P, R8P) * 1.5_R8P, 0.0_R8P, 0.0_R8P]
      do k = 1_I4P, NC
         do j = 1_I4P, NC
            do i = 1_I4P, NC
               vals(i, j, k) = real(b * 1000_I4P + i + 10_I4P * j + 100_I4P * k, R8P)
            enddo
         enddo
      enddo
      call h5%write(trim(grp)//'/origin', lo, err)
      call h5%write(trim(grp)//'/spacing', sp, err)
      call h5%write(trim(grp)//'/cells', cells, err)
      call h5%write(trim(grp)//'/rho', vals, err)
   enddo
   call h5%close(err)
   if (err%failed()) then
      if (me == 0) write(error_unit, '(A)') '  FAIL hdfor mpi close: '//trim(err%message)
      ok = .false. ; return
   endif
   call MPI_Barrier(MPI_COMM_WORLD, mpi_err)

   call mpi_load_xh5f_shared(MPI_COMM_WORLD, h5path, 'rho', mesh, loc, ios, msg)
   if (ios /= 0_I4P) then
      write(error_unit, '(A,I0,1X,A)') '  FAIL mpi_load_xh5f_shared rank=', me, msg
      ok = .false. ; return
   endif
   max_err = 0.0_R8P
   do lb = 1_I4P, size(loc, kind=I4P)
      b = loc(lb)
      do k = 1_I4P, NC
         do j = 1_I4P, NC
            do i = 1_I4P, NC
               max_err = max(max_err, abs(mesh%blocks(lb)%fields(1)%v(i, j, k) - &
                                          real(b * 1000_I4P + i + 10_I4P * j + 100_I4P * k, R8P)))
            enddo
         enddo
      enddo
   enddo
   if (max_err /= 0.0_R8P .or. mesh%iteration /= 42_I8P .or. abs(mesh%time - 1.25_R8P) > 1.0e-12_R8P) then
      write(error_unit, '(A,I0,1X,ES12.4)') '  FAIL mpi_load_xh5f_shared value error rank=', me, max_err
      ok = .false.
   elseif (me == 0) then
      write(output_unit, '(A,I0,A)') '  ok mpi_load_xh5f_shared (HDFor mpi_store): ', NB, &
                                     ' blocks distributed across ranks, max_err=0.0'
   endif
   endsubroutine check_mpi_hdfor_shared

   logical function same_bytes(a, b)
   character(len=*), intent(in)  :: a, b
   character(len=:), allocatable :: ba, bb

   call read_all(a, ba) ; call read_all(b, bb)
   same_bytes = (len(ba) > 0) .and. (len(ba) == len(bb))
   if (same_bytes) same_bytes = (ba == bb)
   endfunction same_bytes

   subroutine read_all(path, buf)
   character(len=*),              intent(in)  :: path
   character(len=:), allocatable, intent(out) :: buf
   integer(I4P)                               :: u, sz, ios

   buf = ''
   inquire(file=trim(path), size=sz)
   if (sz <= 0_I4P) return
   deallocate(buf)
   allocate(character(len=sz) :: buf)
   open(newunit=u, file=trim(path), access='stream', form='unformatted', action='read', status='old', iostat=ios)
   if (ios /= 0_I4P) then
      buf = '' ; return
   endif
   read(u, iostat=ios) buf
   close(u)
   if (ios /= 0_I4P) buf = ''
   endsubroutine read_all
endprogram foresight_mpi_batch_test
