!< foresight command line tool: gnuplot-like scripts rendered to SVG/HTML.
program foresight_cli
!< foresight command line tool: gnuplot-like scripts rendered to SVG/HTML.
!<
!< `foresight [-e COMMANDS] [-o OUTPUT] [-t THEME] [-w [SECONDS]] [SCRIPT]` runs `COMMANDS` then `SCRIPT`, in the output
!< `THEME` unless a `set terminal ... theme` of theirs says otherwise. With `--watch` the run
!< is repeated whenever the script or a data file it plotted changes (size or content, see foresight_fingerprint), or a
!< run it shows by its newest checkpoint (`mesh step last`) has a newer one, complete, the
!< HTML output reloading itself in the browser; errors in a cycle are reported and watching goes on.
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use foresight, only : file_fingerprint, find_step, FORESIGHT_VERSION, STEP_LAST, I4P, I8P, R8P, script_object, sleep_ms, &
                      THEMES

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

call parse_arguments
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
      case default
         if (arg(1:1) == '-') call usage_error('unknown option "'//arg//'"')
         if (len(script) > 0) call usage_error('only one script can be given')
         script = arg
      endselect
      a = a + 1_I4P
   enddo
   if (len(script) == 0 .and. len(commands) == 0) then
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

   n = size(interpreter%data_files, kind=I4P)
   allocate(prints(2, n + 1_I4P + size(newest, kind=I4P)))
   prints = 0_I8P
   prints(:, 1) = file_fingerprint(script)
   do f = 1_I4P, n
      prints(:, f + 1_I4P) = file_fingerprint(interpreter%data_files(f)%text)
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

   equal = size(a, 2) == size(b, 2)
   if (equal) equal = all(a == b)
   endfunction all_equal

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
   write(output_unit, '(A)') 'Render a gnuplot-like SCRIPT to interactive HTML (default SCRIPT.html), SVG, PNG, PDF, TeX or text.'
   write(output_unit, '(A)') ''
   write(output_unit, '(A)') 'options:'
   write(output_unit, '(A)') '  -c, --call SCRIPT ARGS  run SCRIPT with ARGS as ARG1 ... ARG9 (ARGC their number), as gnuplot -c'
   write(output_unit, '(A)') '  -e, --execute COMMANDS  run COMMANDS before SCRIPT (repeatable)'
   write(output_unit, '(A)') '  -o, --output FILE       default output file (.html, .svg, .png, .pdf, .tex, .txt or -)'
   write(output_unit, '(A)') '  -t, --theme NAME        default output theme: '//THEMES
   write(output_unit, '(A)') '  -w, --watch [SECONDS]   re-run when SCRIPT or its data files change (default 1 s)'
   write(output_unit, '(A)') '      --max-cycles N      stop watching after N polls'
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
