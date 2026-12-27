!< foresight_mpi_cli, optional MPI-parallel batch runner for 360-deg orbits and transient sequences.
program foresight_mpi_cli
!< foresight_mpi_cli, rank-per-frame MPI batch CLI (`foresight-mpi`).
!<
!< Runs `--orbit` and `--frames --run PREFIX` across MPI ranks via `foresight_mpi_batch`, writing byte-identical
!< PNG frames and `frames.txt` manifests; rank 0 invokes `--encode` via `ffmpeg` after `MPI_Barrier`.
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use foresight, only : batch_manifest_object, build_scene_dsl, discover_checkpoints, encode_animation, &
                      FORESIGHT_VERSION, orbit_spec_object, parse_frame_range, parse_orbit_spec_str, &
                      scene3d_object, I4P, I8P, R8P
use foresight_mesh_xh5f, only : FILE_NAME_LEN
use foresight_mpi_batch, only : mpi_batch_orbit, mpi_batch_transient
use mpi_f08

implicit none
integer                                   :: me, nprocs, mpi_err
character(len=:), allocatable             :: script, theme, frames_spec, run_prefix, orbit_spec, out_dir
character(len=:), allocatable             :: frame_pref, encode_file, text, iomsg, out_file
integer(I4P)                              :: fps, status, n_frames, stride
logical                                   :: has_elev, has_rad, has_start, has_end
real(R8P)                                 :: elev_deg, radius
integer(I8P)                              :: s_start, s_end
type(scene3d_object)                      :: sc
type(orbit_spec_object)                   :: orb
type(batch_manifest_object)               :: manifest
character(len=FILE_NAME_LEN), allocatable :: files(:)
integer(I8P),                 allocatable :: iters(:)
real(R8P),                    allocatable :: times(:)

call MPI_Init(mpi_err)
call MPI_Comm_rank(MPI_COMM_WORLD, me, mpi_err)
call MPI_Comm_size(MPI_COMM_WORLD, nprocs, mpi_err)

call parse_args
call read_text_file(script, text, status, iomsg)
if (status /= 0_I4P) then
   if (me == 0) write(error_unit, '(A)') 'foresight-mpi: '//iomsg
   call MPI_Finalize(mpi_err)
   stop 1, quiet=.true.
endif

if (len(orbit_spec) > 0) then
   call parse_orbit_spec_str(orbit_spec, n_frames, has_elev, elev_deg, has_rad, radius, status, iomsg)
   if (status == 0_I4P) call build_scene_dsl(text, sc, out_file, status, iomsg, render_output=.false.)
   if (status /= 0_I4P) then
      if (me == 0) write(error_unit, '(A)') 'foresight-mpi: '//iomsg
      call MPI_Finalize(mpi_err)
      stop 1, quiet=.true.
   endif
   if (has_elev .and. has_rad) then
      call orb%from_camera(sc%camera, n_frames, elevation_deg=elev_deg, radius=radius)
   elseif (has_elev) then
      call orb%from_camera(sc%camera, n_frames, elevation_deg=elev_deg)
   elseif (has_rad) then
      call orb%from_camera(sc%camera, n_frames, radius=radius)
   else
      call orb%from_camera(sc%camera, n_frames)
   endif
   call mpi_batch_orbit(MPI_COMM_WORLD, sc, orb, out_dir, frame_pref, manifest, status, iomsg)
   call sc%free()
   if (status /= 0_I4P) then
      if (me == 0) write(error_unit, '(A)') 'foresight-mpi: '//iomsg
      call MPI_Finalize(mpi_err)
      stop 1, quiet=.true.
   endif
   if (me == 0) write(output_unit, '(A,I0,A,I0,A)') 'foresight-mpi: rendered ', manifest%n, &
                                                    ' orbit frames on ', nprocs, ' rank(s) in '//out_dir
elseif (len(frames_spec) > 0) then
   call parse_frame_range(frames_spec, has_start, s_start, has_end, s_end, stride, status, iomsg)
   if (status == 0_I4P) then
      if (has_start .and. has_end) then
         call discover_checkpoints(run_prefix, files, iters, times, status, iomsg, &
                                   step_start=s_start, step_end=s_end, step_stride=stride)
      elseif (has_start) then
         call discover_checkpoints(run_prefix, files, iters, times, status, iomsg, &
                                   step_start=s_start, step_stride=stride)
      elseif (has_end) then
         call discover_checkpoints(run_prefix, files, iters, times, status, iomsg, &
                                   step_end=s_end, step_stride=stride)
      else
         call discover_checkpoints(run_prefix, files, iters, times, status, iomsg, step_stride=stride)
      endif
   endif
   if (status /= 0_I4P) then
      if (me == 0) write(error_unit, '(A)') 'foresight-mpi: '//iomsg
      call MPI_Finalize(mpi_err)
      stop 1, quiet=.true.
   endif
   call mpi_batch_transient(MPI_COMM_WORLD, text, out_dir, frame_pref, files, iters, times, manifest, status, iomsg, &
                            theme=theme)
   if (status /= 0_I4P) then
      if (me == 0) write(error_unit, '(A)') 'foresight-mpi: '//iomsg
      call MPI_Finalize(mpi_err)
      stop 1, quiet=.true.
   endif
   if (me == 0) write(output_unit, '(A,I0,A,I0,A)') 'foresight-mpi: rendered ', manifest%n, &
                                                    ' transient frames on ', nprocs, ' rank(s) in '//out_dir
endif

if (me == 0 .and. len(encode_file) > 0) then
   call encode_animation(out_dir, frame_pref, encode_file, status, iomsg, fps=fps)
   if (status /= 0_I4P) then
      write(error_unit, '(A)') 'foresight-mpi: '//iomsg
      call MPI_Finalize(mpi_err)
      stop 1, quiet=.true.
   endif
   write(output_unit, '(A)') 'foresight-mpi: '//encode_file
endif

call MPI_Finalize(mpi_err)

contains
   subroutine parse_args
   character(len=:), allocatable :: arg, val
   integer(I4P)                  :: a, n, ios

   script = '' ; theme = '' ; frames_spec = '' ; run_prefix = '' ; orbit_spec = ''
   out_dir = 'frames' ; frame_pref = 'frame' ; encode_file = '' ; fps = 24_I4P
   n = command_argument_count()
   a = 1_I4P
   do while (a <= n)
      arg = get_arg(a)
      select case (arg)
      case ('-h', '--help')
         if (me == 0) then
            write(output_unit, '(A)') 'usage: mpirun -np N foresight-mpi --orbit N[,EL[,R]] [options] SCENE.gp'
            write(output_unit, '(A)') '       mpirun -np N foresight-mpi --frames RANGE --run PREFIX [options] SCRIPT.gp'
         endif
         call MPI_Finalize(mpi_err) ; stop
      case ('-V', '--version')
         if (me == 0) write(output_unit, '(A)') 'foresight-mpi '//FORESIGHT_VERSION
         call MPI_Finalize(mpi_err) ; stop
      case ('--frames')  ; a = a + 1_I4P ; frames_spec = get_arg(a)
      case ('--run')     ; a = a + 1_I4P ; run_prefix  = get_arg(a)
      case ('--orbit')   ; a = a + 1_I4P ; orbit_spec  = get_arg(a)
      case ('--out-dir') ; a = a + 1_I4P ; out_dir     = get_arg(a)
      case ('--prefix')  ; a = a + 1_I4P ; frame_pref  = get_arg(a)
      case ('--encode')  ; a = a + 1_I4P ; encode_file = get_arg(a)
      case ('-t', '--theme') ; a = a + 1_I4P ; theme   = get_arg(a)
      case ('--fps')
         a = a + 1_I4P ; val = get_arg(a) ; read(val, *, iostat=ios) fps
         if (ios /= 0_I4P .or. fps < 1_I4P) fps = 24_I4P
      case default
         script = arg
      endselect
      a = a + 1_I4P
   enddo
   if (len(script) == 0 .or. (len(orbit_spec) == 0 .and. len(frames_spec) == 0)) then
      if (me == 0) write(error_unit, '(A)') 'foresight-mpi: specify --orbit or --frames with a script (see --help)'
      call MPI_Finalize(mpi_err)
      stop 2, quiet=.true.
   endif
   endsubroutine parse_args

   function get_arg(idx) result(s)
   integer(I4P), intent(in)      :: idx
   character(len=:), allocatable :: s
   integer(I4P)                  :: l

   call get_command_argument(idx, length=l)
   allocate(character(len=max(l, 0_I4P)) :: s)
   if (l > 0_I4P) call get_command_argument(idx, s)
   endfunction get_arg

   subroutine read_text_file(path, buf, ios, msg)
   character(len=*),              intent(in)  :: path
   character(len=:), allocatable, intent(out) :: buf
   integer(I4P),                  intent(out) :: ios
   character(len=:), allocatable, intent(out) :: msg
   integer(I4P)                               :: u, sz, st

   ios = 0_I4P ; msg = '' ; buf = ''
   inquire(file=trim(path), size=sz)
   if (sz < 0_I4P) then
      ios = 1_I4P ; msg = trim(path)//': no such file' ; return
   endif
   if (sz == 0_I4P) return
   deallocate(buf)
   allocate(character(len=sz) :: buf)
   open(newunit=u, file=trim(path), access='stream', form='unformatted', action='read', status='old', iostat=st)
   if (st /= 0_I4P) then
      ios = 1_I4P ; msg = trim(path)//': cannot open' ; return
   endif
   read(u, iostat=st) buf
   close(u)
   if (st /= 0_I4P) then
      ios = 1_I4P ; msg = trim(path)//': read error'
   endif
   endsubroutine read_text_file
endprogram foresight_mpi_cli
