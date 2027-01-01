!< foresight_batch, batch time-series, 360-degree camera orbits, frame manifests, and optional ffmpeg encoding.
module foresight_batch
!< foresight_batch, batch time-series, 360-degree camera orbits, frame manifests, and optional ffmpeg encoding.
!<
!< Drives multi-checkpoint transient sequences and 360-degree 3D camera orbits from Fortran or the `foresight` CLI:
!< - `orbit_spec_object`: spherical camera orbit around a focal point with arbitrary `up` axis, elevation, azimuth
!<   sweep, and seamless loop (`endpoint=.false.`).
!< - `batch_manifest_object`: writes and reads `frames.txt` manifests (`frame`, `filename`, `time`, `iteration`,
!<   `azimuth_deg`) for deterministic post-processing, resume, and video encoding.
!< - `discover_checkpoints`: scans XH5F (`-proc000000.h5` / `.h5`) and VTK (`.vti`/`.vtr`/`.vts`/`.vtm`/`.vtkhdf`)
!<   checkpoint series via `list_directory` (no shell `ls`), sorted numerically by iteration with `start:end:stride`.
!< - `render_orbit`: renders numbered PNG frames (`<prefix>_0001.png`, ...) from a preloaded `scene3d_object`,
!<   supporting strided frame ranges (`frame_start`, `frame_end`, `frame_step`) for zero-duplication MPI execution.
!< - `render_transient_script`: evaluates a template script or `scene { ... }` block across discovered checkpoints,
!<   substituting `{{FRAME}}`, `{{FILE}}`, `{{ITERATION}}`, `{{TIME}}`, and `{{OUT}}`.
!< - `encode_animation`: optional `ffmpeg` hook writing H.264 `.mp4` (`yuv420p`) or two-pass palette `.gif`.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite, ieee_quiet_nan, ieee_value
use foresight_format, only : int_str
use foresight_mesh_xh5f, only : FILE_NAME_LEN
use foresight_render3d, only : camera3d_object, scene3d_object
use foresight_scene_dsl, only : build_scene_dsl
use foresight_script, only : script_object
use foresight_sort, only : sorted
use foresight_sys, only : list_directory
use hdfor, only : hdf5_error, hdf5_file, is_hdf5
use penf, only : I4P, I8P, R8P

implicit none
private
public :: batch_frame_entry
public :: batch_manifest_object
public :: discover_checkpoints
public :: encode_animation
public :: ensure_directory
public :: frame_filename
public :: orbit_spec_object
public :: parse_frame_range
public :: parse_orbit_spec_str
public :: render_orbit
public :: render_transient_script

real(R8P), parameter :: PI_R8 = acos(-1.0_R8P)

type :: orbit_spec_object
   !< Spherical 3D camera orbit specification around a focal target.
   real(R8P)    :: focal(3)      = [0.0_R8P, 0.0_R8P, 0.0_R8P] !< Look-at center.
   real(R8P)    :: radius        = 5.0_R8P                     !< Distance from focal point.
   real(R8P)    :: elevation_deg = 20.0_R8P                    !< Elevation angle above horizontal plane [deg].
   real(R8P)    :: az_start_deg  = 0.0_R8P                     !< Starting azimuth angle [deg].
   real(R8P)    :: az_end_deg    = 360.0_R8P                   !< Ending azimuth angle [deg].
   integer(I4P) :: n_frames      = 24_I4P                      !< Total number of frames.
   real(R8P)    :: up(3)         = [0.0_R8P, 0.0_R8P, 1.0_R8P] !< World up axis.
   real(R8P)    :: fov_deg       = 30.0_R8P                    !< Vertical camera FOV [deg].
   logical      :: endpoint      = .false.                     !< Include `az_end_deg` at `n_frames` (false for loops).
   contains
      procedure, pass(self) :: init        !< Configure orbit parameters.
      procedure, pass(self) :: from_camera !< Derive focal, radius, elevation, up, fov from an existing camera.
      procedure, pass(self) :: azimuth_at  !< Azimuth [deg] for 1-based frame index.
      procedure, pass(self) :: camera_at   !< World camera position `(3)` for 1-based frame index.
endtype orbit_spec_object

type :: batch_frame_entry
   !< One rendered animation frame recorded in `frames.txt`.
   integer(I4P)                :: frame_index = 0_I4P     !< 1-based frame number.
   character(len=FILE_NAME_LEN):: filename    = ''        !< Relative or path filename of rendered frame.
   real(R8P)                   :: time        = 0.0_R8P   !< Physical simulation time (or normalized orbit fraction).
   integer(I8P)                :: iteration   = 0_I8P     !< Solver iteration (or frame index for pure orbits).
   real(R8P)                   :: azimuth_deg = 0.0_R8P   !< Camera azimuth [deg].
endtype batch_frame_entry

type :: batch_manifest_object
   !< Ordered table of rendered frames backed by `frames.txt`.
   integer(I4P)                         :: n = 0_I4P
   type(batch_frame_entry), allocatable :: entries(:)
   contains
      procedure, pass(self) :: free  => manifest_free !< Release entries.
      procedure, pass(self) :: init  => manifest_init !< Preallocate capacity.
      procedure, pass(self) :: add   !< Append one frame entry.
      procedure, pass(self) :: write !< Write `frames.txt` manifest.
      procedure, pass(self) :: read  !< Parse `frames.txt` manifest.
endtype batch_manifest_object

contains
   pure subroutine init(self, focal, radius, elevation_deg, az_start_deg, az_end_deg, n_frames, up, fov_deg, endpoint)
   !< Configure spherical orbit parameters.
   class(orbit_spec_object), intent(inout)        :: self
   real(R8P),                intent(in), optional :: focal(3)
   real(R8P),                intent(in), optional :: radius
   real(R8P),                intent(in), optional :: elevation_deg
   real(R8P),                intent(in), optional :: az_start_deg
   real(R8P),                intent(in), optional :: az_end_deg
   integer(I4P),             intent(in), optional :: n_frames
   real(R8P),                intent(in), optional :: up(3)
   real(R8P),                intent(in), optional :: fov_deg
   logical,                  intent(in), optional :: endpoint

   if (present(focal)) self%focal = focal
   if (present(radius)) self%radius = max(radius, 1.0e-9_R8P)
   if (present(elevation_deg)) self%elevation_deg = min(max(elevation_deg, -89.5_R8P), 89.5_R8P)
   if (present(az_start_deg)) self%az_start_deg = az_start_deg
   if (present(az_end_deg)) self%az_end_deg = az_end_deg
   if (present(n_frames)) self%n_frames = max(n_frames, 1_I4P)
   if (present(up)) then
      if (sqrt(dot_product(up, up)) > 1.0e-12_R8P) self%up = up / sqrt(dot_product(up, up))
   endif
   if (present(fov_deg)) self%fov_deg = fov_deg
   if (present(endpoint)) self%endpoint = endpoint
   endsubroutine init

   pure subroutine from_camera(self, cam, n_frames, elevation_deg, radius)
   !< Initialize an orbit centered on `cam%focal`, preserving its distance, elevation, start azimuth, up, and FOV.
   class(orbit_spec_object), intent(inout)        :: self
   type(camera3d_object),    intent(in)           :: cam
   integer(I4P),             intent(in)           :: n_frames
   real(R8P),                intent(in), optional :: elevation_deg
   real(R8P),                intent(in), optional :: radius
   real(R8P)                                      :: d(3), dist, u(3), e1(3), e2(3), dh, dv, az0, el0

   self%focal = cam%focal
   u = cam%up
   dist = sqrt(dot_product(u, u))
   if (dist > 1.0e-12_R8P) then
      u = u / dist
   else
      u = [0.0_R8P, 0.0_R8P, 1.0_R8P]
   endif
   self%up = u
   self%fov_deg = cam%fov_deg
   self%n_frames = max(n_frames, 1_I4P)
   self%endpoint = .false.

   d = cam%position - cam%focal
   dist = sqrt(dot_product(d, d))
   if (dist <= 1.0e-12_R8P) then
      self%radius = 5.0_R8P
      el0 = 20.0_R8P
      az0 = 0.0_R8P
   else
      self%radius = dist
      call orbit_basis(u, e1, e2)
      dv = dot_product(d, u)
      dh = sqrt(max(0.0_R8P, dist * dist - dv * dv))
      el0 = atan2(dv, max(dh, 1.0e-30_R8P)) * 180.0_R8P / PI_R8
      az0 = atan2(dot_product(d, e2), dot_product(d, e1)) * 180.0_R8P / PI_R8
   endif
   self%elevation_deg = el0
   self%az_start_deg = az0
   self%az_end_deg = az0 + 360.0_R8P
   if (present(elevation_deg)) self%elevation_deg = min(max(elevation_deg, -89.5_R8P), 89.5_R8P)
   if (present(radius)) self%radius = max(radius, 1.0e-9_R8P)
   endsubroutine from_camera

   pure function azimuth_at(self, frame_idx) result(az_deg)
   !< Compute camera azimuth [deg] for 1-based frame index `frame_idx`.
   class(orbit_spec_object), intent(in) :: self
   integer(I4P),             intent(in) :: frame_idx
   real(R8P)                            :: az_deg
   real(R8P)                            :: frac
   integer(I4P)                         :: denom

   if (self%n_frames <= 1_I4P) then
      frac = 0.0_R8P
   elseif (self%endpoint) then
      denom = max(self%n_frames - 1_I4P, 1_I4P)
      frac = real(frame_idx - 1_I4P, R8P) / real(denom, R8P)
   else
      frac = real(frame_idx - 1_I4P, R8P) / real(self%n_frames, R8P)
   endif
   az_deg = self%az_start_deg + frac * (self%az_end_deg - self%az_start_deg)
   endfunction azimuth_at

   pure subroutine camera_at(self, frame_idx, pos)
   !< Compute world camera position `pos(3)` at 1-based frame index `frame_idx`.
   class(orbit_spec_object), intent(in)  :: self
   integer(I4P),             intent(in)  :: frame_idx
   real(R8P),                intent(out) :: pos(3)
   real(R8P)                             :: u(3), e1(3), e2(3), az, el, cel, sel

   u = self%up
   if (sqrt(dot_product(u, u)) > 1.0e-12_R8P) then
      u = u / sqrt(dot_product(u, u))
   else
      u = [0.0_R8P, 0.0_R8P, 1.0_R8P]
   endif
   call orbit_basis(u, e1, e2)
   az = self%azimuth_at(frame_idx) * PI_R8 / 180.0_R8P
   el = self%elevation_deg * PI_R8 / 180.0_R8P
   cel = cos(el)
   sel = sin(el)
   pos = self%focal + self%radius * (cel * cos(az) * e1 + cel * sin(az) * e2 + sel * u)
   endsubroutine camera_at

   pure subroutine orbit_basis(u, e1, e2)
   !< Orthonormal horizontal basis `(e1, e2)` perpendicular to unit up axis `u` (matches `(x, y)` for `u = [0, 0, 1]`).
   real(R8P), intent(in)  :: u(3)
   real(R8P), intent(out) :: e1(3), e2(3)
   real(R8P)              :: ref(3), nrm

   if (abs(u(3)) > 0.999_R8P) then
      ref = [1.0_R8P, 0.0_R8P, 0.0_R8P]
   elseif (abs(u(1)) < 0.9_R8P) then
      ref = [1.0_R8P, 0.0_R8P, 0.0_R8P]
   else
      ref = [0.0_R8P, 1.0_R8P, 0.0_R8P]
   endif
   e1 = ref - dot_product(ref, u) * u
   nrm = sqrt(dot_product(e1, e1))
   e1 = e1 / max(nrm, 1.0e-30_R8P)
   e2 = [u(2)*e1(3) - u(3)*e1(2), u(3)*e1(1) - u(1)*e1(3), u(1)*e1(2) - u(2)*e1(1)]
   nrm = sqrt(dot_product(e2, e2))
   e2 = e2 / max(nrm, 1.0e-30_R8P)
   endsubroutine orbit_basis

   !--- Manifest -------------------------------------------------------------------------------------------------------

   pure subroutine manifest_free(self)
   !< Release manifest entries.
   class(batch_manifest_object), intent(inout) :: self

   self%n = 0_I4P
   if (allocated(self%entries)) deallocate(self%entries)
   endsubroutine manifest_free

   pure subroutine manifest_init(self, cap)
   !< Preallocate manifest capacity.
   class(batch_manifest_object), intent(inout)        :: self
   integer(I4P),                 intent(in), optional :: cap
   integer(I4P)                                       :: c

   call manifest_free(self)
   c = 16_I4P
   if (present(cap)) c = max(cap, 1_I4P)
   allocate(self%entries(c))
   self%n = 0_I4P
   endsubroutine manifest_init

   pure subroutine add(self, frame_index, filename, time, iteration, azimuth_deg)
   !< Append one frame record to the manifest (growing geometrically).
   class(batch_manifest_object), intent(inout)        :: self
   integer(I4P),                 intent(in)           :: frame_index
   character(len=*),             intent(in)           :: filename
   real(R8P),                    intent(in), optional :: time
   integer(I8P),                 intent(in), optional :: iteration
   real(R8P),                    intent(in), optional :: azimuth_deg
   type(batch_frame_entry), allocatable               :: grown(:)
   integer(I4P)                                       :: cap

   if (.not. allocated(self%entries)) allocate(self%entries(16))
   cap = size(self%entries, kind=I4P)
   if (self%n >= cap) then
      allocate(grown(max(2_I4P * cap, 16_I4P)))
      grown(1:self%n) = self%entries(1:self%n)
      call move_alloc(grown, self%entries)
   endif
   self%n = self%n + 1_I4P
   self%entries(self%n)%frame_index = frame_index
   self%entries(self%n)%filename = trim(filename)
   self%entries(self%n)%time = 0.0_R8P ; if (present(time)) self%entries(self%n)%time = time
   self%entries(self%n)%iteration = int(frame_index, I8P)
   if (present(iteration)) self%entries(self%n)%iteration = iteration
   self%entries(self%n)%azimuth_deg = 0.0_R8P
   if (present(azimuth_deg)) self%entries(self%n)%azimuth_deg = azimuth_deg
   endsubroutine add

   subroutine write(self, path, iostat, iomsg)
   !< Write `frames.txt` manifest in a clean, deterministic tabular format.
   class(batch_manifest_object),  intent(in)  :: self
   character(len=*),              intent(in)  :: path
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   integer(I4P)                               :: u, k, ios

   iostat = 0_I4P
   iomsg = ''
   open(newunit=u, file=trim(path), status='replace', action='write', iostat=ios)
   if (ios /= 0_I4P) then
      iostat = 1_I4P
      iomsg = 'batch: cannot open manifest "'//trim(path)//'" for writing'
      return
   endif
   write(u, '(A)') '# foresight frames manifest'
   write(u, '(A)') '# frame  time  iteration  azimuth_deg  filename'
   do k = 1_I4P, self%n
      associate(e => self%entries(k))
         write(u, '(I6,2X,ES20.12E3,2X,I12,2X,F12.4,2X,A)') &
            e%frame_index, e%time, e%iteration, e%azimuth_deg, trim(e%filename)
      endassociate
   enddo
   close(u)
   endsubroutine write

   subroutine read(self, path, iostat, iomsg)
   !< Parse a `frames.txt` manifest back into `self`.
   class(batch_manifest_object),  intent(inout) :: self
   character(len=*),              intent(in)    :: path
   integer(I4P),                  intent(out)   :: iostat
   character(len=:), allocatable, intent(out)   :: iomsg
   character(len=2048)                          :: line
   character(len=FILE_NAME_LEN)                 :: fname
   integer(I4P)                                 :: u, ios, fidx
   integer(I8P)                                 :: iter
   real(R8P)                                    :: tval, az

   iostat = 0_I4P
   iomsg = ''
   call self%init(16_I4P)
   open(newunit=u, file=trim(path), status='old', action='read', iostat=ios)
   if (ios /= 0_I4P) then
      iostat = 1_I4P
      iomsg = 'batch: cannot open manifest "'//trim(path)//'"'
      return
   endif
   do
      read(u, '(A)', iostat=ios) line
      if (ios /= 0_I4P) exit
      line = adjustl(line)
      if (len_trim(line) == 0) cycle
      if (line(1:1) == '#') cycle
      fname = ''
      read(line, *, iostat=ios) fidx, tval, iter, az, fname
      if (ios /= 0_I4P) then
         close(u)
         iostat = 1_I4P
         iomsg = 'batch: malformed line in "'//trim(path)//'": '//trim(line)
         return
      endif
      call self%add(fidx, trim(fname), time=tval, iteration=iter, azimuth_deg=az)
   enddo
   close(u)
   endsubroutine read

   !--- Paths & Directory Helpers --------------------------------------------------------------------------------------

   pure function frame_filename(out_dir, prefix, frame_idx, ext) result(path)
   !< Format numbered frame path `<out_dir>/<prefix>_0001.<ext>` (4+ zero-padded digits).
   character(len=*), intent(in)           :: out_dir
   character(len=*), intent(in)           :: prefix
   integer(I4P),     intent(in)           :: frame_idx
   character(len=*), intent(in), optional :: ext
   character(len=:), allocatable          :: path
   character(len=16)                      :: num
   character(len=:), allocatable          :: e, d

   if (present(ext)) then
      e = trim(adjustl(ext))
   else
      e = 'png'
   endif
   if (len(e) > 0) then
      if (e(1:1) == '.') e = e(2:)
   endif
   if (frame_idx < 10000_I4P) then
      write(num, '(I4.4)') max(frame_idx, 0_I4P)
   else
      write(num, '(I0)') frame_idx
   endif
   d = trim(adjustl(out_dir))
   if (len(d) == 0 .or. d == '.') then
      path = trim(prefix)//'_'//trim(num)//'.'//e
   elseif (d(len(d):len(d)) == '/' .or. d(len(d):len(d)) == achar(92)) then
      path = d//trim(prefix)//'_'//trim(num)//'.'//e
   else
      path = d//'/'//trim(prefix)//'_'//trim(num)//'.'//e
   endif
   endfunction frame_filename

   subroutine ensure_directory(dir, iostat, iomsg)
   !< Ensure output directory exists (creates parent directories as needed).
   character(len=*),              intent(in)  :: dir
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   character(len=:), allocatable              :: d
   integer(I4P)                               :: rc, cstat

   iostat = 0_I4P
   iomsg = ''
   d = trim(adjustl(dir))
   if (len(d) == 0 .or. d == '.') return
   call execute_command_line('mkdir -p "'//d//'"', exitstat=rc, cmdstat=cstat)
   if (cstat /= 0_I4P .or. rc /= 0_I4P) then
      iostat = 1_I4P
      iomsg = 'batch: failed to create directory "'//d//'"'
   endif
   endsubroutine ensure_directory

   !--- Checkpoint Discovery -------------------------------------------------------------------------------------------

   subroutine discover_checkpoints(run_prefix, files, iterations, times, iostat, iomsg, step_start, step_end, step_stride)
   !< Scan `run_prefix`'s directory for XH5F or VTK checkpoints sorted numerically by iteration.
   !<
   !< Matches:
   !< - XH5F rank-0 files `<base>-<iter>-proc000000.h5` or single-file `<base>-<iter>.h5`
   !< - VTK series `<base>_<iter>.vti`/`.vtr`/`.vts`/`.vtm`/`.vtkhdf` (or `-<iter>` separator)
   character(len=*),                         intent(in)           :: run_prefix  !< Path prefix (e.g. `run/case`).
   character(len=FILE_NAME_LEN), allocatable, intent(out)         :: files(:)    !< Sorted checkpoint paths.
   integer(I8P),                 allocatable, intent(out)         :: iterations(:)!< Iteration of each checkpoint.
   real(R8P),                    allocatable, intent(out)         :: times(:)    !< Physical time of each checkpoint.
   integer(I4P),                             intent(out)          :: iostat      !< 0 on success.
   character(len=:),             allocatable, intent(out)         :: iomsg       !< Error diagnostic.
   integer(I8P),                             intent(in), optional :: step_start  !< Minimum iteration (inclusive).
   integer(I8P),                             intent(in), optional :: step_end    !< Maximum iteration (inclusive).
   integer(I4P),                             intent(in), optional :: step_stride !< Keep every `step_stride`-th match.
   character(len=:), allocatable                                  :: dir, base, names, entry, full
   character(len=FILE_NAME_LEN), allocatable                      :: raw_f(:)
   integer(I8P),                 allocatable                      :: raw_it(:)
   real(R8P),                    allocatable                      :: raw_t(:)
   integer(I4P),                 allocatable                      :: ord(:)
   integer(I4P)                                                   :: slash, p, q, nraw, nsel, k, stride, idx, j
   integer(I8P)                                                   :: it
   real(R8P)                                                      :: tv
   logical                                                        :: ok, dup

   iostat = 0_I4P
   iomsg = ''
   allocate(files(0), iterations(0), times(0))
   stride = 1_I4P
   if (present(step_stride)) stride = max(step_stride, 1_I4P)

   slash = max(index(trim(run_prefix), '/', back=.true., kind=I4P), index(trim(run_prefix), achar(92), back=.true., kind=I4P))
   if (slash > 0_I4P) then
      dir = run_prefix(1:slash - 1_I4P)
      base = trim(run_prefix(slash + 1_I4P:))
   else
      dir = '.'
      base = trim(run_prefix)
   endif
   if (len(base) == 0) then
      iostat = 1_I4P ; iomsg = 'batch: empty checkpoint run prefix' ; return
   endif

   call list_directory(dir, names, iostat)
   if (iostat /= 0_I4P) then
      iomsg = 'batch: cannot read directory "'//dir//'"' ; return
   endif

   allocate(raw_f(32), raw_it(32), raw_t(32))
   nraw = 0_I4P
   p = 1_I4P
   do while (p <= len(names))
      q = index(names(p:), achar(0))
      if (q <= 0_I4P) exit
      entry = names(p:p + q - 2_I4P)
      p = p + q
      call match_checkpoint_entry(entry, base, ok, it)
      if (.not. ok) cycle
      if (present(step_start)) then
         if (it < step_start) cycle
      endif
      if (present(step_end)) then
         if (it > step_end) cycle
      endif
      ! Deduplicate identical iterations (e.g. if both .h5 and .xdmf or multiple ranks exist)
      dup = .false.
      do j = 1_I4P, nraw
         if (raw_it(j) == it) then
            dup = .true.
            exit
         endif
      enddo
      if (dup) cycle
      if (dir == '.') then
         full = entry
      else
         full = dir//'/'//entry
      endif
      tv = probe_checkpoint_time(full, it)
      if (nraw >= size(raw_f, kind=I4P)) call grow_candidates(raw_f, raw_it, raw_t, nraw)
      nraw = nraw + 1_I4P
      raw_f(nraw) = full
      raw_it(nraw) = it
      raw_t(nraw) = tv
   enddo

   if (nraw == 0_I4P) then
      iostat = 1_I4P
      iomsg = 'batch: no checkpoints found matching "'//trim(run_prefix)//'"'
      return
   endif

   ord = sorted(real(raw_it(1:nraw), R8P))
   nsel = (nraw - 1_I4P) / stride + 1_I4P
   deallocate(files, iterations, times)
   allocate(files(nsel), iterations(nsel), times(nsel))
   j = 0_I4P
   do k = 1_I4P, nraw, stride
      j = j + 1_I4P
      idx = ord(k)
      files(j) = raw_f(idx)
      iterations(j) = raw_it(idx)
      times(j) = raw_t(idx)
   enddo
   endsubroutine discover_checkpoints

   pure subroutine match_checkpoint_entry(entry, base, matched, iter)
   !< Match `<base>[-_]<digits>(-proc000000.h5|.h5|.vti|.vtr|.vts|.vtm|.vtkhdf)`.
   character(len=*), intent(in)  :: entry
   character(len=*), intent(in)  :: base
   logical,          intent(out) :: matched
   integer(I8P),     intent(out) :: iter
   integer(I4P)                  :: lb, le, pos, d1, d2, ios
   character(len=:), allocatable :: tail, lo

   matched = .false.
   iter = 0_I8P
   lb = len(base)
   le = len_trim(entry)
   if (le <= lb + 3_I4P) return
   if (entry(1:lb) /= base) return
   pos = lb + 1_I4P
   if (entry(pos:pos) == '-' .or. entry(pos:pos) == '_') pos = pos + 1_I4P
   d1 = pos
   do while (pos <= le)
      if (entry(pos:pos) < '0' .or. entry(pos:pos) > '9') exit
      pos = pos + 1_I4P
   enddo
   d2 = pos - 1_I4P
   if (d2 < d1) return
   tail = entry(pos:le)
   lo = lower_ascii(tail)
   if (lo == '-proc000000.h5' .or. lo == '.h5' .or. lo == '.vti' .or. lo == '.vtr' .or. &
       lo == '.vts' .or. lo == '.vtm' .or. lo == '.vtkhdf') then
      read(entry(d1:d2), *, iostat=ios) iter
      matched = (ios == 0_I4P)
   endif
   endsubroutine match_checkpoint_entry

   function probe_checkpoint_time(path, iter) result(t)
   !< Read simulation time from XH5F v1 `/xh5f/time` or sibling `.xdmf` if present; otherwise `real(iter, R8P)`.
   character(len=*), intent(in) :: path
   integer(I8P),     intent(in) :: iter
   real(R8P)                    :: t
   type(hdf5_file)              :: h5
   type(hdf5_error)             :: err, cerr
   real(R8P)                    :: v
   integer(I4P)                 :: k
   character(len=:), allocatable :: xdmf, lo

   t = real(iter, R8P)
   lo = lower_ascii(trim(path))
   if (len(lo) >= 3) then
      if (lo(len(lo) - 2:) == '.h5') then
         if (is_hdf5(trim(path))) then
            call h5%open(trim(path), err)
            if (.not. err%failed()) then
               if (h5%has('/xh5f/time')) then
                  call h5%read('/xh5f/time', v, err)
                  if (.not. err%failed() .and. ieee_is_finite(v)) t = v
               endif
               call h5%close(cerr)
               if (t /= real(iter, R8P)) return
            endif
         endif
         k = index(trim(path), '-proc', back=.true.)
         if (k > 1_I4P) then
            xdmf = path(1:k - 1_I4P)//'.xdmf'
            v = read_xdmf_time(xdmf)
            if (ieee_is_finite(v)) t = v
         endif
      endif
   endif
   endfunction probe_checkpoint_time

   function read_xdmf_time(path) result(t)
   !< Extract `<Time Value="...">` from an XDMF file if present; returns -huge if unavailable.
   character(len=*), intent(in) :: path
   real(R8P)                    :: t
   character(len=512)           :: line
   integer(I4P)                 :: u, ios, k, q
   logical                      :: ex

   t = -huge(1.0_R8P)
   inquire(file=trim(path), exist=ex)
   if (.not. ex) return
   open(newunit=u, file=trim(path), status='old', action='read', iostat=ios)
   if (ios /= 0_I4P) return
   do
      read(u, '(A)', iostat=ios) line
      if (ios /= 0_I4P) exit
      k = index(line, '<Time Value="')
      if (k == 0_I4P) cycle
      k = k + len('<Time Value="')
      q = index(line(k:), '"')
      if (q > 1_I4P) read(line(k:k + q - 2_I4P), *, iostat=ios) t
      exit
   enddo
   close(u)
   if (t == -huge(1.0_R8P)) t = ieee_value(1.0_R8P, ieee_quiet_nan)
   endfunction read_xdmf_time

   subroutine grow_candidates(f, it, tv, n)
   character(len=FILE_NAME_LEN), allocatable, intent(inout) :: f(:)
   integer(I8P),                 allocatable, intent(inout) :: it(:)
   real(R8P),                    allocatable, intent(inout) :: tv(:)
   integer(I4P),                              intent(in)    :: n
   character(len=FILE_NAME_LEN), allocatable                :: nf(:)
   integer(I8P),                 allocatable                :: nit(:)
   real(R8P),                    allocatable                :: ntv(:)
   integer(I4P)                                             :: ncap

   ncap = max(2_I4P * size(f, kind=I4P), 32_I4P)
   allocate(nf(ncap), nit(ncap), ntv(ncap))
   nf(1:n) = f(1:n) ; nit(1:n) = it(1:n) ; ntv(1:n) = tv(1:n)
   call move_alloc(nf, f) ; call move_alloc(nit, it) ; call move_alloc(ntv, tv)
   endsubroutine grow_candidates

   !--- Orbit & Transient Batch Runners --------------------------------------------------------------------------------

   subroutine render_orbit(scene, orbit, out_dir, prefix, manifest, iostat, iomsg, frame_start, frame_end, frame_step, &
                           write_manifest)
   !< Render a camera orbit over `scene` into numbered PNGs and (optionally) `frames.txt`.
   !<
   !< Optional `frame_start`, `frame_end`, `frame_step` allow MPI rank-per-frame partitioning without code duplication.
   type(scene3d_object),          intent(inout)        :: scene
   type(orbit_spec_object),       intent(in)           :: orbit
   character(len=*),              intent(in)           :: out_dir
   character(len=*),              intent(in)           :: prefix
   type(batch_manifest_object),   intent(out)          :: manifest
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   integer(I4P),                  intent(in), optional :: frame_start, frame_end, frame_step
   logical,                       intent(in), optional :: write_manifest
   integer(I4P)                                        :: k0, k1, ks, k
   logical                                             :: do_manifest
   real(R8P)                                           :: pos(3), az, tfrac
   character(len=:), allocatable                       :: fname, mpath

   iostat = 0_I4P
   iomsg = ''
   k0 = 1_I4P ; if (present(frame_start)) k0 = max(frame_start, 1_I4P)
   k1 = orbit%n_frames ; if (present(frame_end)) k1 = min(frame_end, orbit%n_frames)
   ks = 1_I4P ; if (present(frame_step)) ks = max(frame_step, 1_I4P)
   do_manifest = .true. ; if (present(write_manifest)) do_manifest = write_manifest

   call ensure_directory(out_dir, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call manifest%init(orbit%n_frames)
   call scene%upload_volumes_device()

   do k = k0, k1, ks
      call orbit%camera_at(k, pos)
      az = orbit%azimuth_at(k)
      if (orbit%n_frames > 1_I4P) then
         tfrac = real(k - 1_I4P, R8P) / real(orbit%n_frames, R8P)
      else
         tfrac = 0.0_R8P
      endif
      call scene%set_camera(pos, orbit%focal, up=orbit%up, fov_deg=orbit%fov_deg)
      fname = frame_filename(out_dir, prefix, k, 'png')
      call scene%save(fname, iostat, iomsg)
      if (iostat /= 0_I4P) return
      call manifest%add(k, base_only(fname), time=tfrac, iteration=int(k, I8P), azimuth_deg=az)
   enddo

   if (do_manifest) then
      mpath = join_path(out_dir, 'frames.txt')
      call manifest%write(mpath, iostat, iomsg)
   endif
   endsubroutine render_orbit

   subroutine render_transient_script(script_text, out_dir, prefix, files, iterations, times, manifest, iostat, iomsg, &
                                      theme, ext, frame_start, frame_end, frame_step, write_manifest)
   !< Render a multi-checkpoint transient sequence by running `script_text` once per checkpoint.
   !<
   !< In `script_text`, the placeholders `{{FRAME}}`, `{{FILE}}`, `{{ITERATION}}`, `{{TIME}}`, and `{{OUT}}` are
   !< substituted for each frame, and `ARG1..ARG5` receive the same five strings when using a gnuplot script.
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
   integer(I4P),                  intent(in), optional :: frame_start, frame_end, frame_step
   logical,                       intent(in), optional :: write_manifest
   integer(I4P)                                        :: nf, k0, k1, ks, k
   logical                                             :: do_manifest
   character(len=:), allocatable                       :: fext, fname, body, mpath, th
   character(len=64)                                   :: s_frame, s_iter, s_time
   type(script_object)                                 :: interp

   iostat = 0_I4P
   iomsg = ''
   nf = size(files, kind=I4P)
   if (nf < 1_I4P) then
      iostat = 1_I4P ; iomsg = 'batch: no checkpoint files supplied for transient render' ; return
   endif
   fext = 'png' ; if (present(ext)) fext = trim(adjustl(ext))
   th = '' ; if (present(theme)) th = trim(theme)
   k0 = 1_I4P ; if (present(frame_start)) k0 = max(frame_start, 1_I4P)
   k1 = nf ; if (present(frame_end)) k1 = min(frame_end, nf)
   ks = 1_I4P ; if (present(frame_step)) ks = max(frame_step, 1_I4P)
   do_manifest = .true. ; if (present(write_manifest)) do_manifest = write_manifest

   call ensure_directory(out_dir, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call manifest%init(nf)

   do k = k0, k1, ks
      fname = frame_filename(out_dir, prefix, k, fext)
      write(s_frame, '(I0)') k
      write(s_iter, '(I0)') iterations(k)
      write(s_time, '(G0.12)') times(k)
      body = replace_all(script_text, '{{FRAME}}', trim(s_frame))
      body = replace_all(body, '{{FILE}}', trim(files(k)))
      body = replace_all(body, '{{ITERATION}}', trim(s_iter))
      body = replace_all(body, '{{TIME}}', trim(s_time))
      body = replace_all(body, '{{OUT}}', fname)

      call interp%init(fname, theme=th)
      call interp%run_text(body, iostat, iomsg, source='batch')
      if (iostat /= 0_I4P) return
      call manifest%add(k, base_only(fname), time=times(k), iteration=iterations(k), azimuth_deg=0.0_R8P)
   enddo

   if (do_manifest) then
      mpath = join_path(out_dir, 'frames.txt')
      call manifest%write(mpath, iostat, iomsg)
   endif
   endsubroutine render_transient_script

   !--- Optional ffmpeg Encoder ----------------------------------------------------------------------------------------

   subroutine encode_animation(out_dir, prefix, out_video, iostat, iomsg, fps, ext)
   !< Encode numbered frames `<out_dir>/<prefix>_%04d.<ext>` into `.mp4` (H.264) or `.gif` via `ffmpeg`.
   character(len=*),              intent(in)           :: out_dir
   character(len=*),              intent(in)           :: prefix
   character(len=*),              intent(in)           :: out_video
   integer(I4P),                  intent(out)          :: iostat
   character(len=:), allocatable, intent(out)          :: iomsg
   integer(I4P),                  intent(in), optional :: fps
   character(len=*),              intent(in), optional :: ext
   integer(I4P)                                        :: rate, rc, cstat
   character(len=:), allocatable                       :: e, pat, lo, cmd, fps_s
   logical                                             :: ex

   iostat = 0_I4P
   iomsg = ''
   rate = 24_I4P ; if (present(fps)) rate = max(fps, 1_I4P)
   e = 'png' ; if (present(ext)) e = trim(adjustl(ext))
   if (len(e) > 0) then
      if (e(1:1) == '.') e = e(2:)
   endif
   fps_s = int_str(int(rate, I8P))
   pat = join_path(out_dir, trim(prefix)//'_%04d.'//e)

   ! Verify first frame exists before invoking ffmpeg
   inquire(file=frame_filename(out_dir, prefix, 1_I4P, e), exist=ex)
   if (.not. ex) then
      iostat = 1_I4P
      iomsg = 'batch: first frame "'//frame_filename(out_dir, prefix, 1_I4P, e)//'" not found for encoding'
      return
   endif

   lo = lower_ascii(trim(out_video))
   if (ends_with_str(lo, '.gif')) then
      cmd = 'ffmpeg -y -v error -framerate '//fps_s//' -i "'//pat//'" -vf '// &
            '"split[s0][s1];[s0]palettegen=stats_mode=diff[p];[s1][p]paletteuse=dither=bayer:bayer_scale=3" "'// &
            trim(out_video)//'"'
   elseif (ends_with_str(lo, '.mp4') .or. ends_with_str(lo, '.mkv') .or. ends_with_str(lo, '.mov')) then
      cmd = 'ffmpeg -y -v error -framerate '//fps_s//' -i "'//pat// &
            '" -c:v libx264 -pix_fmt yuv420p -vf "pad=ceil(iw/2)*2:ceil(ih/2)*2" "'//trim(out_video)//'"'
   else
      iostat = 1_I4P
      iomsg = 'batch: unsupported video extension for "'//trim(out_video)//'" (expected .mp4 or .gif)'
      return
   endif

   call execute_command_line(cmd, exitstat=rc, cmdstat=cstat)
   if (cstat /= 0_I4P .or. rc /= 0_I4P) then
      iostat = 1_I4P
      iomsg = 'batch: ffmpeg encoding failed for "'//trim(out_video)//'" (exit status '//int_str(int(rc, I8P))//')'
   endif
   endsubroutine encode_animation

   !--- CLI Specification Parsers --------------------------------------------------------------------------------------

   pure subroutine parse_frame_range(spec, has_start, step_start, has_end, step_end, step_stride, iostat, iomsg)
   !< Parse `--frames` specification: `all`, `END`, `START:END`, or `START:END:STRIDE`.
   character(len=*),              intent(in)  :: spec
   logical,                       intent(out) :: has_start, has_end
   integer(I8P),                  intent(out) :: step_start, step_end
   integer(I4P),                  intent(out) :: step_stride
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   character(len=:), allocatable              :: s
   integer(I4P)                               :: c1, c2, ios

   iostat = 0_I4P ; iomsg = ''
   has_start = .false. ; has_end = .false.
   step_start = 0_I8P ; step_end = 0_I8P ; step_stride = 1_I4P
   s = lower_ascii(trim(adjustl(spec)))
   if (len(s) == 0 .or. s == 'all' .or. s == ':') return

   c1 = index(s, ':')
   if (c1 == 0_I4P) then
      read(s, *, iostat=ios) step_end
      if (ios /= 0_I4P) then
         iostat = 1_I4P ; iomsg = 'invalid --frames range "'//trim(spec)//'"' ; return
      endif
      has_end = .true.
      return
   endif

   if (c1 > 1_I4P) then
      read(s(1:c1 - 1_I4P), *, iostat=ios) step_start
      if (ios /= 0_I4P) then
         iostat = 1_I4P ; iomsg = 'invalid --frames start "'//trim(spec)//'"' ; return
      endif
      has_start = .true.
   endif

   c2 = index(s(c1 + 1_I4P:), ':')
   if (c2 == 0_I4P) then
      if (c1 < len(s)) then
         read(s(c1 + 1_I4P:), *, iostat=ios) step_end
         if (ios /= 0_I4P) then
            iostat = 1_I4P ; iomsg = 'invalid --frames end "'//trim(spec)//'"' ; return
         endif
         has_end = .true.
      endif
   else
      c2 = c1 + c2
      if (c2 > c1 + 1_I4P) then
         read(s(c1 + 1_I4P:c2 - 1_I4P), *, iostat=ios) step_end
         if (ios /= 0_I4P) then
            iostat = 1_I4P ; iomsg = 'invalid --frames end "'//trim(spec)//'"' ; return
         endif
         has_end = .true.
      endif
      if (c2 < len(s)) then
         read(s(c2 + 1_I4P:), *, iostat=ios) step_stride
         if (ios /= 0_I4P .or. step_stride < 1_I4P) then
            iostat = 1_I4P ; iomsg = 'invalid --frames stride "'//trim(spec)//'"' ; return
         endif
      endif
   endif
   endsubroutine parse_frame_range

   pure subroutine parse_orbit_spec_str(spec, n_frames, has_elev, elev_deg, has_rad, radius, iostat, iomsg)
   !< Parse `--orbit N[,ELEV[,RADIUS]]` string.
   character(len=*),              intent(in)  :: spec
   integer(I4P),                  intent(out) :: n_frames
   logical,                       intent(out) :: has_elev, has_rad
   real(R8P),                     intent(out) :: elev_deg, radius
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   character(len=:), allocatable              :: s
   integer(I4P)                               :: c1, c2, ios

   iostat = 0_I4P ; iomsg = ''
   n_frames = 24_I4P ; has_elev = .false. ; has_rad = .false.
   elev_deg = 20.0_R8P ; radius = 5.0_R8P
   s = trim(adjustl(spec))
   if (len(s) == 0) then
      iostat = 1_I4P ; iomsg = '--orbit expects N[,ELEV[,RADIUS]]' ; return
   endif
   c1 = index(s, ',')
   if (c1 == 0_I4P) then
      read(s, *, iostat=ios) n_frames
      if (ios /= 0_I4P .or. n_frames < 1_I4P) then
         iostat = 1_I4P ; iomsg = 'invalid --orbit frame count "'//s//'"'
      endif
      return
   endif
   read(s(1:c1 - 1_I4P), *, iostat=ios) n_frames
   if (ios /= 0_I4P .or. n_frames < 1_I4P) then
      iostat = 1_I4P ; iomsg = 'invalid --orbit frame count "'//s//'"' ; return
   endif
   c2 = index(s(c1 + 1_I4P:), ',')
   if (c2 == 0_I4P) then
      read(s(c1 + 1_I4P:), *, iostat=ios) elev_deg
      if (ios /= 0_I4P) then
         iostat = 1_I4P ; iomsg = 'invalid --orbit elevation "'//s//'"' ; return
      endif
      has_elev = .true.
   else
      c2 = c1 + c2
      if (c2 > c1 + 1_I4P) then
         read(s(c1 + 1_I4P:c2 - 1_I4P), *, iostat=ios) elev_deg
         if (ios /= 0_I4P) then
            iostat = 1_I4P ; iomsg = 'invalid --orbit elevation "'//s//'"' ; return
         endif
         has_elev = .true.
      endif
      if (c2 < len(s)) then
         read(s(c2 + 1_I4P:), *, iostat=ios) radius
         if (ios /= 0_I4P .or. radius <= 0.0_R8P) then
            iostat = 1_I4P ; iomsg = 'invalid --orbit radius "'//s//'"' ; return
         endif
         has_rad = .true.
      endif
   endif
   endsubroutine parse_orbit_spec_str

   !--- Internal String Helpers ----------------------------------------------------------------------------------------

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

   pure function lower_ascii(s) result(r)
   character(len=*), intent(in)  :: s
   character(len=:), allocatable :: r
   integer(I4P)                  :: i, n, c

   n = len(s)
   allocate(character(len=n) :: r)
   do i = 1_I4P, n
      c = iachar(s(i:i))
      if (c >= iachar('A') .and. c <= iachar('Z')) c = c + 32_I4P
      r(i:i) = achar(c)
   enddo
   endfunction lower_ascii

   pure function ends_with_str(s, tail) result(yes)
   character(len=*), intent(in) :: s, tail
   logical                      :: yes

   yes = .false.
   if (len(s) < len(tail)) return
   yes = s(len(s) - len(tail) + 1_I4P:) == tail
   endfunction ends_with_str

   pure function replace_all(text, needle, repl) result(out_s)
   character(len=*), intent(in)  :: text, needle, repl
   character(len=:), allocatable :: out_s
   integer(I4P)                  :: p, q, ln, lt

   ln = len(needle)
   lt = len(text)
   if (ln == 0_I4P .or. lt == 0_I4P) then
      out_s = text
      return
   endif
   out_s = ''
   p = 1_I4P
   do while (p <= lt)
      q = index(text(p:), needle)
      if (q == 0_I4P) then
         out_s = out_s//text(p:lt)
         exit
      endif
      if (q > 1_I4P) out_s = out_s//text(p:p + q - 2_I4P)
      out_s = out_s//repl
      p = p + q + ln - 1_I4P
   enddo
   endfunction replace_all
endmodule foresight_batch
