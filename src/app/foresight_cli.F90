!< foresight command line tool: scientific plotting and headless CFD-HPC post-processing.
program foresight_cli
!< foresight command line tool: scientific plotting and headless CFD-HPC post-processing.
!<
!< `foresight [-e COMMANDS] [-o OUTPUT] [-t THEME] [-w [SECONDS]] [SCRIPT]` runs `COMMANDS` then `SCRIPT`, in the output
!< `THEME` unless a `set terminal ... theme` of theirs says otherwise. With `--watch` the run
!< is repeated whenever the script or a data file it plotted changes (size or content, see foresight_fingerprint), or a
!< run it shows by its newest checkpoint (`mesh step last`) has a newer one, complete, the
!< HTML output reloading itself in the browser; errors in a cycle are reported and watching goes on.
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use foresight, only : batch_manifest_object, build_scene_dsl, discover_checkpoints, encode_animation, file_fingerprint, &
                      find_step, FORESIGHT_VERSION, orbit_spec_object, parse_frame_range, parse_orbit_spec_str, &
                      render_orbit, render_transient_script, run_modal_command, run_temporal_command, scene3d_object, &
                      STEP_LAST, xh5f_swmr_probe, I4P, I8P, R8P, script_object, sleep_ms, THEMES
use foresight_mesh_xh5f, only : FILE_NAME_LEN

implicit none
character(len=:), allocatable :: script      !< Script file, empty for none.
character(len=:), allocatable :: commands    !< Commands of `-e`, run first.
character(len=4096)            :: args(9)     !< Script arguments of `-c` (ARG1 ... ARG9), the first `nargs`.
integer(I4P)                   :: nargs       !< Script arguments.
character(len=:), allocatable :: output      !< Default output.
character(len=:), allocatable :: theme       !< Default output theme, empty for classic.
integer(I8P),     allocatable :: prints(:,:) !< Watched file fingerprints.
integer(I8P),     allocatable :: newest(:)   !< Newest complete checkpoint of each run watched, -1 for none.
type(script_object)           :: interpreter !< Interpreter.
real(R8P)                     :: period      !< Watch period [s], 0 for no watch.
integer(I4P)                  :: max_cycles  !< Watch polls before stopping, negative for forever.
integer(I4P)                  :: cycle_count !< Watch polls done.
integer(I4P)                  :: status      !< Run status.
character(len=:), allocatable :: frames_spec !< `--frames` range spec, empty if unused.
character(len=:), allocatable :: run_prefix  !< `--run` checkpoint prefix for `--frames`.
character(len=:), allocatable :: orbit_spec  !< `--orbit` spec, empty if unused.
character(len=:), allocatable :: out_dir     !< Batch frame directory (`--out-dir`).
character(len=:), allocatable :: frame_pref  !< Frame filename prefix (`--prefix`).
character(len=:), allocatable :: encode_file !< Optional `--encode` video/GIF/APNG path.
integer(I4P)                  :: fps         !< Frame rate for `--encode` (`--fps`).
character(len=:), allocatable :: temp_mode   !< Temporal CLI mode (`stats`, `psd`, `pod`, empty if unused).
character(len=:), allocatable :: temp_input  !< Temporal input prefix or probe file.
character(len=:), allocatable :: temp_field  !< Temporal `--field` expression.
character(len=:), allocatable :: temp_axis   !< Temporal `--axis` (`x|y|z`).
character(len=:), allocatable :: temp_pos    !< Temporal `--pos` string.
character(len=:), allocatable :: temp_col    !< Temporal `--col` string.
character(len=:), allocatable :: temp_col2   !< Temporal `--col2` string (for `--coherence`).
character(len=:), allocatable :: temp_file2  !< Temporal `--file2` string (for `--coherence`).
character(len=:), allocatable :: temp_fs     !< Temporal `--fs` string.
character(len=:), allocatable :: temp_seg    !< Temporal `--nperseg` string.
character(len=:), allocatable :: temp_win    !< Temporal `--window` string.
character(len=:), allocatable :: temp_modes  !< Temporal `--modes` string.
character(len=:), allocatable :: temp_dt     !< Temporal `--dt` string (for `--dmd`).
character(len=:), allocatable :: temp_rank   !< Temporal `--rank` string (for `--dmd`).
character(len=:), allocatable :: temp_u      !< Temporal `--u` velocity expression.
character(len=:), allocatable :: temp_v      !< Temporal `--v` velocity expression.
character(len=:), allocatable :: temp_w      !< Temporal `--w` velocity expression.

call parse_arguments
if (len(temp_mode) > 0) then
   status = run_temporal_cli()
   if (status /= 0_I4P) stop 1, quiet=.true.
   stop
endif
if (len(orbit_spec) > 0 .or. len(frames_spec) > 0) then
   status = run_batch()
   if (status /= 0_I4P) stop 1, quiet=.true.
   stop
endif
status = run()
if (period <= 0.0_R8P) then
   if (status /= 0_I4P) stop 1, quiet=.true.
   ! gnuplot's exit status N
   if (interpreter%exit_status /= 0_I4P) stop interpreter%exit_status, quiet=.true.
   stop
endif
newest = interpreter%mesh_steps
prints = fingerprints(.false.)
write(output_unit, '(A)') 'foresight: watching, Ctrl-C to stop'
cycle_count = 0_I4P
do while (max_cycles < 0_I4P .or. cycle_count < max_cycles)
   call sleep_ms(int(period * 1000.0_R8P, I8P))
   cycle_count = cycle_count + 1_I4P
   if (all_equal(prints, fingerprints(.true.))) cycle
   status = run()
   newest = interpreter%mesh_steps
   prints = fingerprints(.false.)
enddo

contains
   subroutine parse_arguments
   !< Parse the command line.
   character(len=:), allocatable :: arg   !< Current argument.
   character(len=:), allocatable :: value !< Option value.
   integer(I4P)                  :: a     !< Argument counter.
   integer(I4P)                  :: n     !< Number of arguments.
   integer(I4P)                  :: ios   !< Conversion status.

   script = ''
   commands = ''
   args = ''
   nargs = 0_I4P
   output = ''
   theme = ''
   period = 0.0_R8P
   max_cycles = -1_I4P
   frames_spec = ''
   run_prefix = ''
   orbit_spec = ''
   out_dir = 'frames'
   frame_pref = 'frame'
   encode_file = ''
   fps = 24_I4P
   temp_mode = '' ; temp_input = '' ; temp_field = '' ; temp_axis = 'z' ; temp_pos = '0.0'
   temp_col = '2' ; temp_col2 = '3' ; temp_file2 = '' ; temp_fs = '1.0' ; temp_seg = '' ; temp_win = 'hann' ; temp_modes = ''
   temp_dt = '' ; temp_rank = ''
   temp_u = '' ; temp_v = '' ; temp_w = ''
   n = command_argument_count()
   a = 1_I4P
   do while (a <= n)
      arg = argument(a)
      select case (arg)
      case ('-h', '--help')
         call print_usage
         stop
      case ('-V', '--version')
         write(output_unit, '(A)') 'foresight '//FORESIGHT_VERSION
         stop
      case ('-e', '--execute')
         value = option_value(a)
         commands = commands//value//new_line('a')
      case ('-o', '--output')
         output = option_value(a)
      case ('-t', '--theme')
         theme = option_value(a)
         if (index(' '//THEMES//' ', ' '//theme//' ') == 0) &
            call usage_error('unknown theme "'//theme//'" (supported: '//THEMES//')')
      case ('-w', '--watch')
         period = 1.0_R8P
         if (a < n) then
            value = argument(a + 1_I4P)
            read(value, *, iostat=ios) period
            if (ios == 0_I4P .and. verify(value, '0123456789.') == 0) then
               a = a + 1_I4P
            else
               period = 1.0_R8P
            endif
         endif
         if (period <= 0.0_R8P) call usage_error('--watch needs a positive period')
      case ('-c', '--call')
         ! gnuplot's -c: the script, then its arguments (ARG1 ... ARG9), the rest of the command line
         if (len(script) > 0) call usage_error('only one script can be given')
         script = option_value(a)
         do while (a < n)
            a = a + 1_I4P
            call push_argument(argument(a))
         enddo
      case ('--max-cycles')
         value = option_value(a)
         read(value, *, iostat=ios) max_cycles
         if (ios /= 0_I4P) call usage_error('--max-cycles needs an integer')
      case ('--frames')
         frames_spec = option_value(a)
      case ('--run')
         run_prefix = option_value(a)
      case ('--orbit')
         orbit_spec = option_value(a)
      case ('--out-dir')
         out_dir = option_value(a)
      case ('--prefix')
         frame_pref = option_value(a)
      case ('--encode')
         encode_file = option_value(a)
      case ('--fps')
         value = option_value(a)
         read(value, *, iostat=ios) fps
         if (ios /= 0_I4P .or. fps < 1_I4P) call usage_error('--fps needs a positive integer')
      case ('--temporal-stats')
         temp_mode = 'stats' ; temp_input = option_value(a)
      case ('--welch-psd')
         temp_mode = 'psd' ; temp_input = option_value(a)
      case ('--coherence')
         temp_mode = 'coherence' ; temp_input = option_value(a)
      case ('--pod')
         temp_mode = 'pod' ; temp_input = option_value(a)
      case ('--spod')
         temp_mode = 'spod' ; temp_input = option_value(a)
      case ('--dmd')
         temp_mode = 'dmd' ; temp_input = option_value(a)
      case ('--dt')
         temp_dt = option_value(a)
      case ('--rank')
         temp_rank = option_value(a)
      case ('--field')
         temp_field = option_value(a)
      case ('--axis')
         temp_axis = option_value(a)
      case ('--pos')
         temp_pos = option_value(a)
      case ('--col')
         temp_col = option_value(a)
      case ('--col2')
         temp_col2 = option_value(a)
      case ('--file2')
         temp_file2 = option_value(a)
      case ('--fs')
         temp_fs = option_value(a)
      case ('--nperseg')
         temp_seg = option_value(a)
      case ('--window')
         temp_win = option_value(a)
      case ('--modes')
         temp_modes = option_value(a)
      case ('--u')
         temp_u = option_value(a)
      case ('--v')
         temp_v = option_value(a)
      case ('--w')
         temp_w = option_value(a)
      case default
         if (arg(1:1) == '-') call usage_error('unknown option "'//arg//'"')
         if (len(script) > 0) call usage_error('only one script can be given')
         script = arg
      endselect
      a = a + 1_I4P
   enddo
   if (len(script) == 0 .and. len(commands) == 0 .and. len(temp_mode) == 0) then
      call print_usage
      stop 1, quiet=.true.
   endif
   if (len(output) == 0) then
      output = 'foresight.html'
      if (len(script) > 0) output = base_name(script)//'.html'
   endif
   endsubroutine parse_arguments

   function run() result(status)
   !< Run commands and script from a fresh interpreter; report errors.
   integer(I4P)                  :: status !< 0 on success.
   character(len=:), allocatable :: iomsg  !< Error message.

   call interpreter%init(output, theme=theme)
   if (period > 0.0_R8P) interpreter%live_refresh = max(1_I4P, nint(period, I4P))
   status = 0_I4P
   if (len(commands) > 0) call interpreter%run_text(commands, status, iomsg, source='-e')
   if (status == 0_I4P .and. len(script) > 0) call interpreter%run_file(script, status, iomsg, args=args(1:nargs))
   if (status /= 0_I4P) then
      write(error_unit, '(A)') 'foresight: '//iomsg
   elseif (interpreter%output /= '-' .and. interpreter%drew) then
      ! a plot on standard output (dumb terminal) is the whole output; a script that only prints, or plots on gnuplot's
      ! `unknown` terminal, wrote no file; a test page (`test palette`) is a page
      write(output_unit, '(A)') 'foresight: '//interpreter%output
   endif
   endfunction run

   function run_temporal_cli() result(status)
   !< Dispatch `--temporal-stats`, `--welch-psd`, or `--pod` CLI flags via `run_temporal_command`.
   integer(I4P)                  :: status
   character(len=:), allocatable :: cmd, iomsg, out_p

   status = 0_I4P ; iomsg = ''
   out_p = output
   if (out_p == 'foresight.html') then
      select case (temp_mode)
      case ('psd')       ; out_p = 'welch_psd.csv'
      case ('coherence') ; out_p = 'coherence.csv'
      case ('stats')     ; out_p = 'temporal_stats.csv'
      case ('spod')      ; out_p = 'spod'
      case ('dmd')       ; out_p = 'dmd'
      case default       ; out_p = 'pod'
      endselect
   endif
   select case (temp_mode)
   case ('psd')
      cmd = 'temporal psd "'//temp_input//'" col '//temp_col//' fs '//temp_fs//' window '//temp_win//' output "'//out_p//'"'
      if (len(temp_seg) > 0) cmd = cmd//' nperseg '//temp_seg
   case ('coherence')
      cmd = 'temporal coherence "'//temp_input//'" col '//temp_col//' col2 '//temp_col2//' fs '//temp_fs// &
            ' window '//temp_win//' output "'//out_p//'"'
      if (len(temp_file2) > 0) cmd = cmd//' file2 "'//temp_file2//'"'
      if (len(temp_seg) > 0) cmd = cmd//' nperseg '//temp_seg
   case ('stats')
      cmd = 'temporal stats "'//temp_input//'" field "'//temp_field//'" axis '//temp_axis//' pos '//temp_pos// &
            ' output "'//out_p//'"'
      if (len(temp_u) > 0 .and. len(temp_v) > 0 .and. len(temp_w) > 0) then
         cmd = cmd//' u "'//temp_u//'" v "'//temp_v//'" w "'//temp_w//'"'
      endif
   case ('spod')
      cmd = 'temporal spod "'//temp_input//'" field "'//temp_field//'" axis '//temp_axis//' pos '//temp_pos// &
            ' fs '//temp_fs//' window '//temp_win//' output "'//out_p//'"'
      if (len(temp_seg) > 0) cmd = cmd//' nperseg '//temp_seg
      if (len(temp_modes) > 0) cmd = cmd//' modes '//temp_modes
   case ('dmd')
      cmd = 'temporal dmd "'//temp_input//'" field "'//temp_field//'" axis '//temp_axis//' pos '//temp_pos// &
            ' output "'//out_p//'"'
      if (len(temp_dt) > 0) cmd = cmd//' dt '//temp_dt
      if (len(temp_rank) > 0) cmd = cmd//' rank '//temp_rank
   case default ! 'pod'
      cmd = 'temporal pod "'//temp_input//'" field "'//temp_field//'" axis '//temp_axis//' pos '//temp_pos// &
            ' output "'//out_p//'"'
      if (len(temp_modes) > 0) cmd = cmd//' modes '//temp_modes
   endselect
   if (temp_mode == 'spod' .or. temp_mode == 'dmd') then
      call run_modal_command(cmd, status, iomsg)
   else
      call run_temporal_command(cmd, status, iomsg)
   endif
   if (status /= 0_I4P) then
      write(error_unit, '(A)') 'foresight: '//iomsg
   else
      write(output_unit, '(A)') 'foresight: '//out_p
   endif
   endfunction run_temporal_cli

   function run_batch() result(status)
   !< Execute `--orbit` or `--frames` batch animation pipeline (and optional `--encode`).
   integer(I4P)                              :: status
   character(len=:), allocatable             :: text, iomsg, out_file
   type(scene3d_object)                      :: sc
   type(orbit_spec_object)                   :: orb
   type(batch_manifest_object)               :: manifest
   integer(I4P)                              :: n_frames, stride
   logical                                   :: has_elev, has_rad, has_start, has_end
   real(R8P)                                 :: elev_deg, radius
   integer(I8P)                              :: s_start, s_end
   character(len=FILE_NAME_LEN), allocatable :: files(:)
   integer(I8P),                 allocatable :: iters(:)
   real(R8P),                    allocatable :: times(:)

   status = 0_I4P
   iomsg = ''
   if (len(script) > 0) then
      call read_text_file(script, text, status, iomsg)
      if (status /= 0_I4P) then
         write(error_unit, '(A)') 'foresight: '//iomsg ; return
      endif
      if (len(commands) > 0) text = commands//text
   else
      text = commands
   endif

   if (len(orbit_spec) > 0) then
      call parse_orbit_spec_str(orbit_spec, n_frames, has_elev, elev_deg, has_rad, radius, status, iomsg)
      if (status /= 0_I4P) then
         write(error_unit, '(A)') 'foresight: '//iomsg ; return
      endif
      call build_scene_dsl(text, sc, out_file, status, iomsg, render_output=.false.)
      if (status /= 0_I4P) then
         write(error_unit, '(A)') 'foresight: '//iomsg ; return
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
      call render_orbit(sc, orb, out_dir, frame_pref, manifest, status, iomsg)
      call sc%free()
      if (status /= 0_I4P) then
         write(error_unit, '(A)') 'foresight: '//iomsg ; return
      endif
      write(output_unit, '(A,I0,A)') 'foresight: rendered ', manifest%n, ' orbit frames in '//out_dir
   elseif (len(frames_spec) > 0) then
      if (len(run_prefix) == 0) then
         status = 1_I4P
         write(error_unit, '(A)') 'foresight: --frames requires --run PREFIX'
         return
      endif
      call parse_frame_range(frames_spec, has_start, s_start, has_end, s_end, stride, status, iomsg)
      if (status /= 0_I4P) then
         write(error_unit, '(A)') 'foresight: '//iomsg ; return
      endif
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
      if (status /= 0_I4P) then
         write(error_unit, '(A)') 'foresight: '//iomsg ; return
      endif
      call render_transient_script(text, out_dir, frame_pref, files, iters, times, manifest, status, iomsg, theme=theme)
      if (status /= 0_I4P) then
         write(error_unit, '(A)') 'foresight: '//iomsg ; return
      endif
      write(output_unit, '(A,I0,A)') 'foresight: rendered ', manifest%n, ' transient frames in '//out_dir
   endif

   if (len(encode_file) > 0) then
      call encode_animation(out_dir, frame_pref, encode_file, status, iomsg, fps=fps)
      if (status /= 0_I4P) then
         write(error_unit, '(A)') 'foresight: '//iomsg ; return
      endif
      write(output_unit, '(A)') 'foresight: '//encode_file
   endif
   endfunction run_batch

   subroutine read_text_file(path, text, iostat, iomsg)
   !< Read entire text file into an allocatable string.
   character(len=*),              intent(in)  :: path
   character(len=:), allocatable, intent(out) :: text
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   integer(I4P)                               :: u, sz, ios

   iostat = 0_I4P ; iomsg = '' ; text = ''
   inquire(file=trim(path), size=sz)
   if (sz < 0_I4P) then
      iostat = 1_I4P ; iomsg = trim(path)//': no such file' ; return
   endif
   if (sz == 0_I4P) return
   deallocate(text)
   allocate(character(len=sz) :: text)
   open(newunit=u, file=trim(path), access='stream', form='unformatted', action='read', status='old', iostat=ios)
   if (ios /= 0_I4P) then
      iostat = 1_I4P ; iomsg = trim(path)//': cannot open file' ; return
   endif
   read(u, iostat=ios) text
   close(u)
   if (ios /= 0_I4P) then
      iostat = 1_I4P ; iomsg = trim(path)//': read error'
   endif
   endsubroutine read_text_file

   function fingerprints(look) result(prints)
   !< Fingerprints of the script and of the data files read in the last run, one per column, then the newest complete
   !< checkpoint of each run shown by it: the files of one being written change nothing.
   logical, intent(in)           :: look        !< Look for newer checkpoints, else those shown.
   integer(I8P), allocatable     :: prints(:,:) !< Fingerprints.
   character(len=:), allocatable :: file        !< File of a checkpoint.
   character(len=:), allocatable :: iomsg       !< Message.
   integer(I8P)                  :: found       !< Its iteration.
   integer(I4P)                  :: iostat      !< Status.
   integer(I4P)                  :: n           !< Data files.
   integer(I4P)                  :: f           !< Counter.
   integer(I8P)                  :: h5fp(2)     !< HDFor SWMR fingerprint.
   logical                       :: h5_ok       !< HDFor SWMR file is complete and readable.
   character(len=:), allocatable :: df          !< Data file path.

   n = size(interpreter%data_files, kind=I4P)
   allocate(prints(2, n + 1_I4P + size(newest, kind=I4P)))
   prints = 0_I8P
   prints(:, 1) = file_fingerprint(script)
   do f = 1_I4P, n
      df = trim(interpreter%data_files(f)%text)
      if (is_hdf5_ext(df)) then
         call xh5f_swmr_probe(df, h5fp, h5_ok)
         if (h5_ok) then
            prints(:, f + 1_I4P) = h5fp
         elseif (allocated(prints) .and. look) then
            ! Transient partial write under SWMR: hold last valid fingerprint so watch never triggers on half-written H5
            if (size(prints, 2) >= f + 1_I4P) prints(:, f + 1_I4P) = -1_I8P
         endif
      else
         prints(:, f + 1_I4P) = file_fingerprint(df)
      endif
   enddo
   do f = 1_I4P, size(newest, kind=I4P)
      if (look) then
         call find_step(interpreter%mesh_runs(f)%text, STEP_LAST, file, found, iostat, iomsg, known=newest(f))
         if (iostat == 0_I4P) newest(f) = found
      endif
      prints(1, n + 1_I4P + f) = newest(f)
   enddo
   endfunction fingerprints

   pure function all_equal(a, b) result(equal)
   !< Whether two fingerprint lists are identical.
   integer(I8P), intent(in) :: a(:,:) !< First list.
   integer(I8P), intent(in) :: b(:,:) !< Second list.
   logical                  :: equal  !< Identical.
   integer(I4P)             :: f      !< Column counter.

   equal = size(a, 2) == size(b, 2)
   if (equal) then
      do f = 1_I4P, size(a, 2, kind=I4P)
         ! `-1` sentinel marks a transient unreadable SWMR HDF5 probe: treat as unchanged until next flush completes
         if (b(1, f) == -1_I8P .and. b(2, f) == -1_I8P) cycle
         if (any(a(:, f) /= b(:, f))) then
            equal = .false.
            return
         endif
      enddo
   endif
   endfunction all_equal

   pure function is_hdf5_ext(path) result(yes)
   !< Whether `path` ends with `.h5`, `.hdf5`, or `.vtkhdf` (case-insensitive).
   character(len=*), intent(in) :: path
   logical                      :: yes
   integer(I4P)                 :: n, i, c
   character(len=8)             :: tail

   yes = .false.
   n = len_trim(path)
   if (n < 3_I4P) return
   tail = ''
   do i = max(1_I4P, n - 7_I4P), n
      c = iachar(path(i:i))
      if (c >= iachar('A') .and. c <= iachar('Z')) c = c + 32_I4P
      tail = trim(tail)//achar(c)
   enddo
   n = len_trim(tail)
   if (n >= 3_I4P) then
      if (tail(n - 2_I4P:n) == '.h5') yes = .true.
   endif
   if (n >= 5_I4P) then
      if (tail(n - 4_I4P:n) == '.hdf5') yes = .true.
   endif
   if (n >= 7_I4P) then
      if (tail(n - 6_I4P:n) == '.vtkhdf') yes = .true.
   endif
   endfunction is_hdf5_ext

   function argument(a) result(arg)
   !< Command line argument `a`.
   integer(I4P), intent(in)      :: a      !< Argument index.
   character(len=:), allocatable :: arg    !< Argument.
   integer(I4P)                  :: length !< Argument length.

   call get_command_argument(a, length=length)
   allocate(character(len=length) :: arg)
   call get_command_argument(a, arg)
   endfunction argument

   function option_value(a) result(value)
   !< Value of the option at `a`, advancing past it.
   integer(I4P), intent(inout)   :: a     !< Option index.
   character(len=:), allocatable :: value !< Option value.

   if (a >= command_argument_count()) call usage_error('"'//argument(a)//'" needs a value')
   a = a + 1_I4P
   value = argument(a)
   endfunction option_value

   pure function base_name(file) result(base)
   !< `file` without directory and extension.
   character(len=*), intent(in)  :: file  !< File name.
   character(len=:), allocatable :: base  !< Base name.
   integer(I4P)                  :: slash !< Last slash.
   integer(I4P)                  :: dot   !< Last dot.

   slash = max(index(file, '/', back=.true., kind=I4P), index(file, achar(92), back=.true., kind=I4P))
   base = file(slash + 1_I4P:)
   dot = index(base, '.', back=.true., kind=I4P)
   if (dot > 1_I4P) base = base(1:dot - 1_I4P)
   endfunction base_name

   subroutine push_argument(arg)
   !< Append a script argument (`-c`), at most 9.
   character(len=*), intent(in) :: arg !< Argument.

   if (nargs == 9_I4P) call usage_error('at most 9 script arguments')
   if (len(arg) > len(args)) call usage_error('a script argument is too long')
   nargs = nargs + 1_I4P
   args(nargs) = arg
   endsubroutine push_argument

   subroutine print_usage
   !< Print the command line usage.
   write(output_unit, '(A)') 'usage: foresight [options] [SCRIPT]'
   write(output_unit, '(A)') '       foresight [options] -c SCRIPT [ARG1 ... ARG9]'
   write(output_unit, '(A)') ''
   write(output_unit, '(A)') 'Render a scientific plotting or CFD scene SCRIPT to HTML (default), SVG, PNG, PDF, TeX or text.'
   write(output_unit, '(A)') ''
   write(output_unit, '(A)') 'options:'
   write(output_unit, '(A)') '  -c, --call SCRIPT ARGS  run SCRIPT with ARGS as ARG1 ... ARG9 (ARGC their number), as gnuplot -c'
   write(output_unit, '(A)') '  -e, --execute COMMANDS  run COMMANDS before SCRIPT (repeatable)'
   write(output_unit, '(A)') '  -o, --output FILE       default output file (.html, .svg, .png, .pdf, .tex, .txt or -)'
   write(output_unit, '(A)') '  -t, --theme NAME        default output theme: '//THEMES
   write(output_unit, '(A)') '  -w, --watch [SECONDS]   re-run when SCRIPT or its data files change (default 1 s)'
   write(output_unit, '(A)') '      --max-cycles N      stop watching after N polls'
   write(output_unit, '(A)') '      --frames RANGE      render checkpoints matching --run (all or START:END[:STRIDE])'
   write(output_unit, '(A)') '      --run PREFIX        checkpoint path prefix for --frames'
   write(output_unit, '(A)') '      --orbit N[,EL[,R]]  render N-frame 360-deg camera orbit of a scene { ... } script'
   write(output_unit, '(A)') '      --out-dir DIR       output directory for numbered frames and frames.txt (default frames)'
   write(output_unit, '(A)') '      --prefix NAME       frame filename prefix (default frame)'
   write(output_unit, '(A)') '      --encode FILE       encode frames to .gif/.apng (pure Fortran) or .mp4 (via ffmpeg)'
   write(output_unit, '(A)') '      --fps N             frame rate for --encode (default 24)'
   write(output_unit, '(A)') '      --temporal-stats P  stream Chan-Welford mean/RMS/TKE across checkpoint series prefix P'
   write(output_unit, '(A)') '      --welch-psd FILE    compute Welch one-sided PSD from 1D probe log FILE (--col, --fs, --nperseg)'
   write(output_unit, '(A)') '      --coherence FILE    compute two-probe cross-PSD & coherence (--col, --col2, --file2, --fs)'
   write(output_unit, '(A)') '      --pod PREFIX        compute Sirovich snapshot POD across checkpoint series (--field, --modes)'
   write(output_unit, '(A)') '      --spod PREFIX       compute Spectral POD across series (--field, --fs, --nperseg, --modes)'
   write(output_unit, '(A)') '      --dmd PREFIX        compute Exact DMD across series (--field, --dt, --rank)'
   write(output_unit, '(A)') '  -V, --version           show the version'
   write(output_unit, '(A)') '  -h, --help              show this help'
   endsubroutine print_usage

   subroutine usage_error(message)
   !< Report a command line error and stop.
   character(len=*), intent(in) :: message !< Error message.

   write(error_unit, '(A)') 'foresight: '//message//' (see --help)'
   stop 2, quiet=.true.
   endsubroutine usage_error
endprogram foresight_cli
