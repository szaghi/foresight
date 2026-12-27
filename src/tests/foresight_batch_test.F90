!< foresight_batch_test, verify 12-frame transient, 12-frame 360-deg orbit, manifest, and ffmpeg encoding.
program foresight_batch_test
!< foresight_batch_test, verify Phase 7.1 batch time-series, camera orbit, frames.txt manifest, and optional ffmpeg hook.
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use foresight, only : batch_manifest_object, discover_checkpoints, encode_animation, ensure_directory, frame_filename, &
                      isosurface_object, mesh_object, orbit_spec_object, parse_frame_range, parse_orbit_spec_str, &
                      render_orbit, render_transient_script, scene3d_object, write_vtk, I4P, I8P, R8P
use foresight_mesh_xh5f, only : FILE_NAME_LEN
use foresight_png, only : png_read

implicit none
character(len=*), parameter :: WORK_ROOT = 'build/foresight_batch_test'
logical                     :: all_ok
integer(I4P)                :: rc_clean, cstat_clean

all_ok = .true.
call check_orbit_geometry(all_ok)
call check_orbit_12frames(all_ok)
call check_transient_12frames(all_ok)
call check_parsers(all_ok)
call execute_command_line('rm -rf "'//WORK_ROOT//'"', exitstat=rc_clean, cmdstat=cstat_clean)

if (all_ok) then
   write(output_unit, '(A)') 'foresight_batch_test: all 4 checks passed.'
else
   write(error_unit, '(A)') 'foresight_batch_test: FAILED.'
   error stop 1
endif

contains
   subroutine check_orbit_geometry(ok)
   !< Verify spherical orbit radius, elevation, and 360-degree seamless wrap across 12 frames.
   logical, intent(inout)  :: ok
   type(orbit_spec_object) :: orb
   real(R8P)               :: pos(3), d(3), rad, el, az, max_rad_err, max_el_err, az_err
   integer(I4P)            :: k
   real(R8P), parameter    :: PI = acos(-1.0_R8P)

   call orb%init(focal=[1.0_R8P, -0.5_R8P, 0.25_R8P], radius=4.0_R8P, elevation_deg=25.0_R8P, &
                 az_start_deg=0.0_R8P, az_end_deg=360.0_R8P, n_frames=12_I4P, endpoint=.false.)
   max_rad_err = 0.0_R8P
   max_el_err = 0.0_R8P
   az_err = 0.0_R8P
   do k = 1_I4P, 12_I4P
      call orb%camera_at(k, pos)
      d = pos - orb%focal
      rad = sqrt(dot_product(d, d))
      el = atan2(d(3), sqrt(d(1)**2 + d(2)**2)) * 180.0_R8P / PI
      az = orb%azimuth_at(k)
      max_rad_err = max(max_rad_err, abs(rad - 4.0_R8P))
      max_el_err = max(max_el_err, abs(el - 25.0_R8P))
      az_err = max(az_err, abs(az - 30.0_R8P * real(k - 1_I4P, R8P)))
   enddo
   if (max_rad_err > 1.0e-12_R8P .or. max_el_err > 1.0e-12_R8P .or. az_err > 1.0e-12_R8P) then
      write(error_unit, '(A,3ES12.4)') '  FAIL orbit geometry: ', max_rad_err, max_el_err, az_err
      ok = .false.
   else
      write(output_unit, '(A,ES10.2)') '  ok orbit geometry: 12 frames 0..330 deg, max_err=', max(max_rad_err, max_el_err)
   endif
   endsubroutine check_orbit_geometry

   subroutine check_orbit_12frames(ok)
   !< Render a 12-frame 360-deg orbit of a 3D isosurface scene, verify PNG decoding, frames.txt, and optional ffmpeg.
   logical, intent(inout)        :: ok
   integer(I4P), parameter       :: N = 24_I4P
   real(R8P)                     :: f(N, N, N), col(N, N, N), x, y, z
   type(isosurface_object)       :: iso
   type(scene3d_object)          :: sc
   type(orbit_spec_object)       :: orb
   type(batch_manifest_object)   :: man, man2
   integer(I4P), allocatable     :: rgba1(:,:,:), rgba4(:,:,:), rgba(:,:,:)
   integer(I4P)                  :: i, j, k, ios, w, h, diff_px, rc, cstat
   character(len=:), allocatable :: msg, odir, fname, gif_path
   logical                       :: have_ff, ex
   character(len=6)              :: magic

   odir = WORK_ROOT//'/orbit'
   call execute_command_line('rm -rf "'//odir//'"', exitstat=rc, cmdstat=cstat)
   do k = 1_I4P, N
      z = -1.5_R8P + 3.0_R8P * real(k - 1_I4P, R8P) / real(N - 1_I4P, R8P)
      do j = 1_I4P, N
         y = -1.5_R8P + 3.0_R8P * real(j - 1_I4P, R8P) / real(N - 1_I4P, R8P)
         do i = 1_I4P, N
            x = -1.5_R8P + 3.0_R8P * real(i - 1_I4P, R8P) / real(N - 1_I4P, R8P)
            ! Asymmetric ellipsoid + lobe so every azimuth view differs cleanly
            f(i, j, k) = (x / 1.1_R8P)**2 + (y / 0.65_R8P)**2 + (z / 0.85_R8P)**2 - &
                         0.35_R8P * exp(-((x - 0.6_R8P)**2 + y**2 + z**2) / 0.18_R8P)
            col(i, j, k) = x + 0.5_R8P * z
         enddo
      enddo
   enddo
   call iso%extract_grid(f, [-1.5_R8P, -1.5_R8P, -1.5_R8P], [3.0_R8P / real(N - 1_I4P, R8P), &
                         3.0_R8P / real(N - 1_I4P, R8P), 3.0_R8P / real(N - 1_I4P, R8P)], 0.85_R8P, &
                         color_field=col)
   if (iso%n_triangles < 10_I4P) then
      write(error_unit, '(A)') '  FAIL orbit iso extract: too few triangles'
      ok = .false. ; return
   endif

   call sc%init(width=160_I4P, height=120_I4P, background='#f5f5f7', ssao=.true.)
   call sc%add_isosurface(iso, palette='viridis', clim=[-1.5_R8P, 1.5_R8P])
   call orb%init(focal=[0.0_R8P, 0.0_R8P, 0.0_R8P], radius=5.0_R8P, elevation_deg=20.0_R8P, n_frames=12_I4P)
   call render_orbit(sc, orb, odir, 'orbit', man, ios, msg)
   if (ios /= 0_I4P .or. man%n /= 12_I4P) then
      write(error_unit, '(A,I0,1X,A)') '  FAIL render_orbit: n=', man%n, msg
      ok = .false. ; return
   endif

   ! Read manifest back and validate every frame PNG
   call man2%read(odir//'/frames.txt', ios, msg)
   if (ios /= 0_I4P .or. man2%n /= 12_I4P) then
      write(error_unit, '(A,I0,1X,A)') '  FAIL orbit manifest read: n=', man2%n, msg
      ok = .false. ; return
   endif
   do k = 1_I4P, 12_I4P
      if (man2%entries(k)%frame_index /= k .or. &
          abs(man2%entries(k)%azimuth_deg - 30.0_R8P * real(k - 1_I4P, R8P)) > 1.0e-3_R8P) then
         write(error_unit, '(A,I0)') '  FAIL orbit manifest entry mismatch at k=', k
         ok = .false. ; return
      endif
      fname = frame_filename(odir, 'orbit', k, 'png')
      call png_read(fname, rgba, ios, msg)
      w = 0_I4P ; h = 0_I4P
      if (ios == 0_I4P .and. allocated(rgba)) then
         w = size(rgba, 2, kind=I4P) ; h = size(rgba, 3, kind=I4P)
      endif
      if (ios /= 0_I4P .or. w /= 160_I4P .or. h /= 120_I4P) then
         write(error_unit, '(A,I0,1X,I0,1X,I0)') '  FAIL orbit png_read k=', k, w, h
         ok = .false. ; return
      endif
      if (k == 1_I4P) rgba1 = rgba
      if (k == 4_I4P) rgba4 = rgba
   enddo
   diff_px = count(rgba1(1,:,:) /= rgba4(1,:,:) .or. rgba1(2,:,:) /= rgba4(2,:,:) .or. rgba1(3,:,:) /= rgba4(3,:,:))
   if (diff_px < 100_I4P) then
      write(error_unit, '(A,I0)') '  FAIL orbit frames 1 and 4 too similar: diff_px=', diff_px
      ok = .false. ; return
   endif

   ! Optional ffmpeg smoke check
   call execute_command_line('command -v ffmpeg >/dev/null 2>&1', exitstat=rc, cmdstat=cstat)
   have_ff = (cstat == 0_I4P .and. rc == 0_I4P)
   if (have_ff) then
      gif_path = odir//'/orbit.gif'
      call encode_animation(odir, 'orbit', gif_path, ios, msg, fps=12_I4P)
      if (ios /= 0_I4P) then
         write(error_unit, '(A)') '  FAIL orbit ffmpeg gif: '//msg
         ok = .false. ; return
      endif
      inquire(file=gif_path, exist=ex)
      magic = ''
      if (ex) then
         open(newunit=i, file=gif_path, access='stream', form='unformatted', action='read', status='old')
         read(i) magic
         close(i)
      endif
      if (magic /= 'GIF89a') then
         write(error_unit, '(A)') '  FAIL orbit gif magic: '//magic
         ok = .false. ; return
      endif
   endif
   write(output_unit, '(A,I0,A,L1)') '  ok 12-frame orbit: 12 PNGs + frames.txt, diff_px(1,4)=', diff_px, &
                                     ', ffmpeg_gif=', have_ff
   endsubroutine check_orbit_12frames

   subroutine check_transient_12frames(ok)
   !< Write 12 synthetic .vti checkpoints, discover them, render 12 PNGs + frames.txt, and verify timestamps & pixels.
   logical, intent(inout)                    :: ok
   type(mesh_object)                         :: mesh
   integer(I4P), parameter                   :: NX = 16_I4P, NY = 16_I4P, NZ = 4_I4P
   real(R8P),    allocatable                 :: vals(:,:,:)
   character(len=FILE_NAME_LEN), allocatable :: files(:), files_s(:)
   integer(I8P),                 allocatable :: iters(:), iters_s(:)
   real(R8P),                    allocatable :: times(:), times_s(:)
   type(batch_manifest_object)               :: man, man2
   integer(I4P),                 allocatable :: rgba1(:,:,:), rgba7(:,:,:), rgba(:,:,:)
   integer(I4P)                              :: step, i, j, k, ios, w, h, diff_px, rc, cstat
   real(R8P)                                 :: xc, yc, x, y, tval
   character(len=:), allocatable             :: cdir, odir, msg, ckpt, script, fname
   character(len=1), parameter               :: nl = new_line('a')

   cdir = WORK_ROOT//'/ckpts'
   odir = WORK_ROOT//'/transient'
   call execute_command_line('rm -rf "'//cdir//'" "'//odir//'"', exitstat=rc, cmdstat=cstat)
   call ensure_directory(cdir, ios, msg)
   if (ios /= 0_I4P) then
      write(error_unit, '(A)') '  FAIL ensure_directory: '//msg
      ok = .false. ; return
   endif

   allocate(vals(NX, NY, NZ))
   do step = 1_I4P, 12_I4P
      tval = 0.1_R8P * real(step - 1_I4P, R8P)
      xc = -0.6_R8P + 1.2_R8P * real(step - 1_I4P, R8P) / 11.0_R8P
      yc = 0.25_R8P * sin(6.283185307179586_R8P * real(step - 1_I4P, R8P) / 12.0_R8P)
      do k = 1_I4P, NZ
         do j = 1_I4P, NY
            y = -1.0_R8P + 2.0_R8P * (real(j, R8P) - 0.5_R8P) / real(NY, R8P)
            do i = 1_I4P, NX
               x = -1.0_R8P + 2.0_R8P * (real(i, R8P) - 0.5_R8P) / real(NX, R8P)
               vals(i, j, k) = exp(-((x - xc)**2 + (y - yc)**2) / 0.14_R8P)
            enddo
         enddo
      enddo
      call mesh%init(1_I4P, ['rho'], time=tval, iteration=int(step * 10_I4P, I8P))
      call mesh%set_block(1_I4P, 'b1', [-1.0_R8P, -1.0_R8P, -0.5_R8P], &
                          [2.0_R8P / real(NX, R8P), 2.0_R8P / real(NY, R8P), 1.0_R8P / real(NZ, R8P)], &
                          [NX, NY, NZ], iostat=ios, iomsg=msg)
      if (ios == 0_I4P) call mesh%set_field(1_I4P, 'rho', vals, ios, msg)
      if (ios /= 0_I4P) then
         write(error_unit, '(A)') '  FAIL mesh build: '//msg
         ok = .false. ; return
      endif
      ckpt = frame_filename(cdir, 'pulse', step * 10_I4P, 'vti')
      call write_vtk(ckpt, mesh, ios, msg)
      if (ios /= 0_I4P) then
         write(error_unit, '(A)') '  FAIL write_vtk checkpoint: '//msg
         ok = .false. ; return
      endif
   enddo

   call discover_checkpoints(cdir//'/pulse', files, iters, times, ios, msg)
   if (ios /= 0_I4P .or. size(files) /= 12_I4P) then
      write(error_unit, '(A,I0,1X,A)') '  FAIL discover_checkpoints: n=', size(files), msg
      ok = .false. ; return
   endif
   call discover_checkpoints(cdir//'/pulse', files_s, iters_s, times_s, ios, msg, step_stride=2_I4P)
   if (ios /= 0_I4P .or. size(files_s) /= 6_I4P) then
      write(error_unit, '(A,I0)') '  FAIL discover_checkpoints stride=2: n=', size(files_s)
      ok = .false. ; return
   endif
   ! Set exact physical times for manifest verification
   do step = 1_I4P, 12_I4P
      times(step) = 0.1_R8P * real(step - 1_I4P, R8P)
   enddo

   script = 'set terminal png size 180,140'//nl// &
            'set palette magma'//nl// &
            'set cbrange [0:1]'//nl// &
            'set title "pulse step {{ITERATION}} t={{TIME}}"'//nl// &
            'plot "{{FILE}}" mesh field "rho" slice z 0.0 with image'
   call render_transient_script(script, odir, 'pulse', files, iters, times, man, ios, msg)
   if (ios /= 0_I4P .or. man%n /= 12_I4P) then
      write(error_unit, '(A,I0,1X,A)') '  FAIL render_transient_script: n=', man%n, msg
      ok = .false. ; return
   endif

   call man2%read(odir//'/frames.txt', ios, msg)
   if (ios /= 0_I4P .or. man2%n /= 12_I4P) then
      write(error_unit, '(A,I0,1X,A)') '  FAIL transient manifest read: n=', man2%n, msg
      ok = .false. ; return
   endif
   do step = 1_I4P, 12_I4P
      if (man2%entries(step)%iteration /= int(step * 10_I4P, I8P) .or. &
          abs(man2%entries(step)%time - 0.1_R8P * real(step - 1_I4P, R8P)) > 1.0e-10_R8P) then
         write(error_unit, '(A,I0)') '  FAIL transient manifest timestamp/iter mismatch at step=', step
         ok = .false. ; return
      endif
      fname = frame_filename(odir, 'pulse', step, 'png')
      call png_read(fname, rgba, ios, msg)
      w = 0_I4P ; h = 0_I4P
      if (ios == 0_I4P .and. allocated(rgba)) then
         w = size(rgba, 2, kind=I4P) ; h = size(rgba, 3, kind=I4P)
      endif
      if (ios /= 0_I4P .or. w /= 180_I4P .or. h /= 140_I4P) then
         write(error_unit, '(A,I0)') '  FAIL transient png_read at step=', step
         ok = .false. ; return
      endif
      if (step == 1_I4P) rgba1 = rgba
      if (step == 7_I4P) rgba7 = rgba
   enddo
   diff_px = count(rgba1(1,:,:) /= rgba7(1,:,:) .or. rgba1(2,:,:) /= rgba7(2,:,:) .or. rgba1(3,:,:) /= rgba7(3,:,:))
   if (diff_px < 200_I4P) then
      write(error_unit, '(A,I0)') '  FAIL transient frames 1 and 7 too similar: diff_px=', diff_px
      ok = .false. ; return
   endif
   write(output_unit, '(A,I0)') '  ok 12-frame transient: 12 PNGs + frames.txt + stride=2 (6), diff_px(1,7)=', diff_px
   endsubroutine check_transient_12frames

   subroutine check_parsers(ok)
   !< Verify --frames and --orbit CLI specification parsers.
   logical, intent(inout)        :: ok
   logical                       :: hs, he, hel, hrad
   integer(I8P)                  :: s0, s1
   integer(I4P)                  :: st, nf, ios
   real(R8P)                     :: el, rad
   character(len=:), allocatable :: msg

   call parse_frame_range('10:200:5', hs, s0, he, s1, st, ios, msg)
   if (ios /= 0_I4P .or. (.not. hs) .or. (.not. he) .or. s0 /= 10_I8P .or. s1 /= 200_I8P .or. st /= 5_I4P) then
      write(error_unit, '(A)') '  FAIL parse_frame_range 10:200:5'
      ok = .false. ; return
   endif
   call parse_orbit_spec_str('36,22.5,6.5', nf, hel, el, hrad, rad, ios, msg)
   if (ios /= 0_I4P .or. nf /= 36_I4P .or. (.not. hel) .or. (.not. hrad) .or. &
       abs(el - 22.5_R8P) > 1.0e-12_R8P .or. abs(rad - 6.5_R8P) > 1.0e-12_R8P) then
      write(error_unit, '(A)') '  FAIL parse_orbit_spec_str 36,22.5,6.5'
      ok = .false. ; return
   endif
   write(output_unit, '(A)') '  ok CLI range & orbit parsers'
   endsubroutine check_parsers
endprogram foresight_batch_test
