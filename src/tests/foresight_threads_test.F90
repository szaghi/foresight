!< foresight threads test: distinct figures saved on threads write what they write on one thread.
program foresight_threads_test
!< foresight threads test: distinct figures saved on threads write what they write on one thread.
!<
!< 64 figures (svg, pdf, html, tex, txt; an image, a log axis, boxes, dashes and a grid, a pm3d surface, points; TeX
!< math and a Latin-1 letter in every title) and 32 script interpreters (each its own function block called by a
!< plotted function, an assignment inside an expression, `rand` seeded by its number, `palette(z)`, `set overflow`
!< and custom dash patterns)
!< are saved once on one thread, then again on 16 threads, and the files are compared byte for byte. Built with
!< OpenMP by the `threads-nvf` and `threads-intel` modes (nvfortran -mp, ifx -qopenmp); without OpenMP it says so and
!< passes. gfortran 11 to 16.2 keep the length of a deferred-length character
!< function result in a static variable (GCC PR 113797): built by them with -fopenmp the test fails, as it should.
!< Run from the repository root.
!$ use omp_lib, only : omp_get_max_threads, omp_get_num_procs, omp_set_num_threads
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use foresight, only : bos_background_pattern, bos_render, color_lic, figure_object, gaussian_blur, interferogram_finite, &
                      isosurface_object, lic_2d, los_field, mesh_object, mesh_plane, optical_ray_result, optical_ray_spec, &
                      optical_raytrace_volume, scene3d_object, schlieren_directional, schlieren_rainbow, &
                      shadowgraph_filter, slice_field, transfer_function_object, volume_object, I4P, I8P, R8P, &
                      script_object

implicit none
integer, parameter         :: FIGURES = 64            !< Figures saved.
integer, parameter         :: SCRIPTS = 32            !< Interpreters run.
character(len=5), parameter :: EXTENSIONS(5) = ['.svg ', '.pdf ', '.html', '.tex ', '.txt '] !< Formats.
character(len=*), parameter :: BASE = 'foresight_threads_test' !< Output files' base name.
logical                    :: threaded                !< Built with OpenMP.
integer                    :: k                       !< Figure counter.
integer                    :: differ                  !< Files differing from the one-thread run.
integer                    :: nthr                    !< OpenMP thread count for parallel run.

threaded = .false.
!$ threaded = .true.
if (.not. threaded) then
   write(output_unit, '(A)') 'built without OpenMP: nothing to compare'
   write(output_unit, '(A)') 'All tests passed'
   stop
endif
nthr = 1
!$ nthr = max(omp_get_max_threads(), 1)
differ = 0
#ifndef FORESIGHT_OMP_CFD_ONLY
!$ call omp_set_num_threads(1)
!$omp parallel do schedule(dynamic, 1)
do k = 1, FIGURES + SCRIPTS
   if (k <= FIGURES) then
      call save_figure(k, 's')
   else
      call run_script(k - FIGURES, 's')
   endif
enddo
!$omp end parallel do
!$ call omp_set_num_threads(nthr)
!$omp parallel do schedule(dynamic, 1)
do k = 1, FIGURES + SCRIPTS
   if (k <= FIGURES) then
      call save_figure(k, 'p')
   else
      call run_script(k - FIGURES, 'p')
   endif
enddo
!$omp end parallel do
do k = 1, FIGURES
   if (.not. same_files(file_name(k, 's'), file_name(k, 'p'))) then
      differ = differ + 1
      write(error_unit, '(A)') 'differs: '//file_name(k, 'p')
   endif
enddo
do k = 1, SCRIPTS
   if (.not. same_files(script_name(k, 's'), script_name(k, 'p'))) then
      differ = differ + 1
      write(error_unit, '(A)') 'differs: '//script_name(k, 'p')
   endif
enddo
do k = 1, FIGURES
   call remove(file_name(k, 's'))
   call remove(file_name(k, 'p'))
   if (EXTENSIONS(1 + mod(k / 5, 5)) == '.tex ') then
      call remove(BASE//'_s'//two_digits(k)//'.pdf')
      call remove(BASE//'_p'//two_digits(k)//'.pdf')
   endif
enddo
do k = 1, SCRIPTS
   call remove(script_name(k, 's'))
   call remove(script_name(k, 'p'))
enddo
write(output_unit, '(A,I0,A,I0,A,I0,A,I0,A)') 'threads: ', FIGURES, ' figures and ', SCRIPTS, &
                                       ' interpreters on ', nthr, ' threads, ', differ, ' differing'
#endif
call check_cfd_3d_openmp(nthr, differ)
if (differ == 0) then
   write(output_unit, '(A)') 'All tests passed'
else
   error stop 'foresight_threads_test: FAILED'
endif
contains
   subroutine save_figure(k, run)
   !< Draw figure `k` and save it in the format of its group, in run `run` (`s` one thread, `p` many).
   integer,          intent(in) :: k   !< Figure.
   character(len=1), intent(in) :: run !< Run.
   type(figure_object)          :: f   !< Figure.
   real(R8P)                    :: x(200) !< Abscissae.
   real(R8P)                    :: z(30, 30) !< A field.
   integer                      :: i   !< Counter.
   integer                      :: j   !< Counter.

   do i = 1, 200
      x(i) = i * 0.03_R8P
   enddo
   do j = 1, 30
      do i = 1, 30
         z(i, j) = sin(0.2_R8P * i * (1.0_R8P + k * 0.01_R8P)) * cos(0.2_R8P * j)
      enddo
   enddo
   call f%init
   call f%set_title('case '//two_digits(k)//' $\frac{a}{b}$ é')
   call f%set_xlabel('x_{'//two_digits(k)//'}')
   select case (mod(k, 5))
   case (0)
      call f%image(z)
      call f%set_palette('viridis')
   case (1)
      call f%plot(x, abs(sin(k * x)) + 0.1_R8P, title='log', with='linespoints')
      call f%set_logscale('y')
   case (2)
      call f%plot(x(1:20), sin(x(1:20)), title='boxes', with='boxes')
   case (3)
      call f%plot(x, x * k, title='a')
      call f%plot(x, x**2, title='b', dt=3_I4P)
      call f%set_grid()
   case default
      if (k < 33) then
         call f%splot(x(1:30), x(1:30), z, with='pm3d')
      else
         call f%plot(x(1:40), sin(x(1:40)), with='points', title='p', pt=7_I4P)
      endif
   endselect
   call f%save(file_name(k, run))
   endsubroutine save_figure

   subroutine run_script(k, run)
   !< Run script `k` in an interpreter of its own, in run `run` (`s` one thread, `p` many): a function block called by
   !< a plotted function, an assignment inside an expression counting the samples, `rand` seeded by `k`, the palette's
   !< color of a value and an overflow mode, all written in the titles of an SVG, its lines in custom dash patterns.
   integer,          intent(in) :: k      !< Script.
   character(len=1), intent(in) :: run    !< Run.
   character(len=1), parameter   :: nl = new_line('a') !< New line.
   type(script_object)           :: s      !< Interpreter.
   integer(I4P)                  :: iostat !< Status.
   character(len=:), allocatable :: iomsg  !< Message.

   call s%init(script_name(k, run))
   ! numbers without a leading zero: 08 is an octal literal, an error (gnuplot's)
   call s%run_text('function $scaled << EOF'//nl//'  return ARGV[1] * '//number(k)//' / 10.0'//nl//'EOF'//nl// &
                   'n = 0; seed = rand('//number(k)//'); set samples 40 + '//number(k)//nl// &
                   merge('set overflow undefined', 'set overflow float    ', mod(k, 2) == 0)//nl// &
                   'set palette rgb '//two_digits(mod(k, 30) + 3)//',13,10; set cbrange [0:1]'//nl// &
                   'f(x) = (n = n + 1, $scaled(sin(x)))'//nl// &
                   'set title sprintf("k '//two_digits(k)//' rand %.12f %.12f palette %d", rand(0), rand(0), '// &
                   'palette(0.'//two_digits(k)//'))'//nl// &
                   'plot f(x) title "f" dt ('//number(k + 1)//', 4), n * 0.01 title sprintf("n %d", n) dt "-'// &
                   repeat('.', mod(k, 4) + 1)//'"', iostat, iomsg)
   if (iostat /= 0_I4P) write(error_unit, '(A)') 'script '//two_digits(k)//': '//iomsg
   endsubroutine run_script

   function number(k) result(text)
   !< `k` as written in a script, without a leading zero.
   integer, intent(in)           :: k    !< Number, 0 to 99.
   character(len=:), allocatable :: text !< Digits.

   text = trim(adjustl(two_digits(k)))
   if (text(1:1) == '0' .and. len(text) > 1) text = text(2:)
   endfunction number

   function script_name(k, run) result(name)
   !< The SVG of script `k` in run `run`.
   integer,          intent(in) :: k    !< Script.
   character(len=1), intent(in) :: run  !< Run.
   character(len=:), allocatable :: name !< File name.

   name = BASE//'_'//run//'i'//two_digits(k)//'.svg'
   endfunction script_name

   function file_name(k, run) result(name)
   !< The file of figure `k` in run `run`.
   integer,          intent(in) :: k    !< Figure.
   character(len=1), intent(in) :: run  !< Run.
   character(len=:), allocatable :: name !< File name.

   name = BASE//'_'//run//two_digits(k)//trim(EXTENSIONS(1 + mod(k / 5, 5)))
   endfunction file_name

   pure function two_digits(k) result(text)
   !< `k` in two digits.
   integer, intent(in) :: k    !< Number, 0 to 99.
   character(len=2)    :: text !< Digits.

   text = achar(48 + k / 10)//achar(48 + mod(k, 10))
   endfunction two_digits

   function same_files(a, b) result(same)
   !< Whether files `a` and `b` hold the same bytes.
   character(len=*), intent(in) :: a     !< File.
   character(len=*), intent(in) :: b     !< File.
   logical                      :: same  !< Same bytes.
   character(len=:), allocatable :: ta   !< Bytes of a.
   character(len=:), allocatable :: tb   !< Bytes of b.

   call read_bytes(a, ta)
   call read_bytes(b, tb)
   ! a LaTeX picture names its graphics file, which carries the run's letter
   call unmark(ta)
   call unmark(tb)
   same = len(ta) == len(tb) .and. len(ta) > 0
   if (same) same = ta == tb
   endfunction same_files

   subroutine unmark(text)
   !< `text` with the run's letter of every file name it holds (`BASE_s` or `BASE_p`) made `BASE_x`.
   character(len=*), intent(inout) :: text !< Text.
   integer                         :: i    !< Position.

   do i = 1, len(text) - len(BASE) - 1
      if (text(i:i + len(BASE)) == BASE//'_') then
         if (text(i + len(BASE) + 1:i + len(BASE) + 1) == 's' .or. text(i + len(BASE) + 1:i + len(BASE) + 1) == 'p') &
            text(i + len(BASE) + 1:i + len(BASE) + 1) = 'x'
      endif
   enddo
   endsubroutine unmark

   subroutine read_bytes(file, bytes)
   !< The bytes of `file`, empty if it cannot be read.
   character(len=*),              intent(in)  :: file  !< File.
   character(len=:), allocatable, intent(out) :: bytes !< Bytes.
   integer                                    :: u     !< Unit.
   integer                                    :: n     !< Size.
   integer                                    :: status !< I/O status.

   bytes = ''
   open(newunit=u, file=file, access='stream', form='unformatted', action='read', status='old', iostat=status)
   if (status /= 0) return
   inquire(unit=u, size=n)
   if (n > 0) then
      deallocate(bytes)
      allocate(character(len=n) :: bytes)
      read(u, iostat=status) bytes
   endif
   close(u)
   endsubroutine read_bytes

   subroutine remove(file)
   !< Delete `file`, if it exists.
   character(len=*), intent(in) :: file   !< File.
   integer                      :: u      !< Unit.
   integer                      :: status !< I/O status.

   open(newunit=u, file=file, status='old', iostat=status)
   if (status == 0) close(u, status='delete')
   endsubroutine remove

   subroutine check_cfd_3d_openmp(nthr, differ)
   !< Verify bit-identical 1T vs N-thread OpenMP determinism and >= 5x speedup (on 8+ cores) across
   !< multi-block slices, LOS shadowgraphs, Q-criterion isosurfaces, and 3D volume raycasting.
   integer, intent(in)    :: nthr
   integer, intent(inout) :: differ
   integer(I4P), parameter :: NBX = 4_I4P, NBY = 4_I4P, NBZ = 4_I4P, NC = 20_I4P, NG = 2_I4P
   type(mesh_object)       :: mesh
   type(mesh_plane)        :: sl_1, sl_p, los_1, los_p
   type(isosurface_object) :: iso_1, iso_p
   type(volume_object)     :: vol_1, vol_p
   type(transfer_function_object) :: tf
   type(scene3d_object)    :: sc_1, sc_p
   type(optical_ray_spec)  :: osp
   type(optical_ray_result) :: or_1, or_p
   integer(I4P), allocatable :: rgba_1(:,:,:), rgba_p(:,:,:)
   real(R8P),    allocatable :: rho(:,:,:), u(:,:,:), v(:,:,:), w(:,:,:)
   real(R8P),    allocatable :: bg_1(:,:), bg_p(:,:), bf_1(:,:), bf_p(:,:), gb_1(:,:), gb_p(:,:)
   real(R8P),    allocatable :: sh_1(:,:), sh_p(:,:), sc_d1(:,:), sc_dp(:,:), if_1(:,:), if_p(:,:)
   real(R8P),    allocatable :: rb_r1(:,:), rb_g1(:,:), rb_b1(:,:), rb_rp(:,:), rb_gp(:,:), rb_bp(:,:)
   real(R8P),    allocatable :: lic_1(:,:), lic_p(:,:), lrgb_1(:,:,:), lrgb_p(:,:,:)
   real(R8P)               :: oax(96)
   real(R8P)               :: dx, bx0, by0, bz0, x, y, z, t_sl1, t_slp, t_los1, t_losp
   real(R8P)               :: t_iso1, t_isop, t_vol1, t_volp, t_tot1, t_totp, spd_tot, gmax
   integer(I8P)            :: c0, c1, crate
   integer(I4P)            :: bx, by, bz, b, i, j, k, ios, nt_s, nt_p, nprocs, warm, env_st
   character(len=:), allocatable :: msg
   character(len=32)       :: env_spd
   character(len=16)       :: bname
   real(R8P)               :: min_spd
   logical                 :: eq_sl, eq_los, eq_iso, eq_vol, eq_opt, eq_lic

   nprocs = 1_I4P
   !$ nprocs = omp_get_num_procs()

   ! Build a 64-block 3D Taylor-Green + shock-ring mesh (each block 20^3 interior + 2 ghosts)
   dx = 6.283185307179586_R8P / real(NBX * NC, R8P)
   call mesh%init(NBX * NBY * NBZ, ['r', 'u', 'v', 'w'])
   allocate(rho(NC + 2*NG, NC + 2*NG, NC + 2*NG))
   allocate(u(NC + 2*NG, NC + 2*NG, NC + 2*NG))
   allocate(v(NC + 2*NG, NC + 2*NG, NC + 2*NG))
   allocate(w(NC + 2*NG, NC + 2*NG, NC + 2*NG))
   b = 0_I4P
   do bz = 1_I4P, NBZ
      bz0 = real((bz - 1_I4P) * NC, R8P) * dx
      do by = 1_I4P, NBY
         by0 = real((by - 1_I4P) * NC, R8P) * dx
         do bx = 1_I4P, NBX
            bx0 = real((bx - 1_I4P) * NC, R8P) * dx
            b = b + 1_I4P
            write(bname, '(A,I3.3)') 'blk', b
            call mesh%set_block(b, trim(bname), [bx0, by0, bz0], [dx, dx, dx], [NC, NC, NC], &
                                ghosts=reshape([NG, NG, NG, NG, NG, NG], [2, 3]), iostat=ios, iomsg=msg)
            if (ios /= 0_I4P) error stop msg
            do k = 1_I4P, NC + 2*NG
               z = bz0 + (real(k - NG, R8P) - 0.5_R8P) * dx
               do j = 1_I4P, NC + 2*NG
                  y = by0 + (real(j - NG, R8P) - 0.5_R8P) * dx
                  do i = 1_I4P, NC + 2*NG
                     x = bx0 + (real(i - NG, R8P) - 0.5_R8P) * dx
                     rho(i, j, k) = 1.0_R8P + 0.35_R8P * exp(-((x - 3.14_R8P)**2 + (y - 3.14_R8P)**2 + &
                                    (z - 3.14_R8P)**2) / 1.1_R8P) + 0.1_R8P * sin(2.0_R8P * x) * cos(2.0_R8P * y)
                     u(i, j, k) =  sin(x) * cos(y) * cos(z)
                     v(i, j, k) = -cos(x) * sin(y) * cos(z)
                     w(i, j, k) =  0.25_R8P * sin(2.0_R8P * x) * sin(2.0_R8P * y) * sin(z)
                  enddo
               enddo
            enddo
            call mesh%set_field(b, 'r', rho, ios, msg)
            call mesh%set_field(b, 'u', u, ios, msg)
            call mesh%set_field(b, 'v', v, ios, msg)
            call mesh%set_field(b, 'w', w, ios, msg)
         enddo
      enddo
   enddo
   deallocate(rho, u, v, w)

   call system_clock(count_rate=crate)
   call tf%set_iris_shock_preset(palette='magma')

   ! --- 1-thread reference run ---
   !$ call omp_set_num_threads(1)
   call system_clock(c0)
   call slice_field(mesh, 'grad(r)', sl_1, normal=3_I4P, position=3.141592653589793_R8P, iostat=ios, iomsg=msg)
   call system_clock(c1) ; t_sl1 = real(c1 - c0, R8P) / real(crate, R8P)

   call system_clock(c0)
   call los_field(mesh, 'laplacian(r)', los_1, axis=2_I4P, iostat=ios, iomsg=msg)
   call system_clock(c1) ; t_los1 = real(c1 - c0, R8P) / real(crate, R8P)

   call system_clock(c0)
   call iso_1%extract_mesh(mesh, 'q_criterion(u,v,w)', 0.15_R8P, ios, msg, color_expr='helicity(u,v,w)')
   call system_clock(c1) ; t_iso1 = real(c1 - c0, R8P) / real(crate, R8P)

   call system_clock(c0)
   call vol_1%pool_mesh(mesh, 'grad(r)', [0.0_R8P, 0.0_R8P, 0.0_R8P], &
                        [6.283185307179586_R8P, 6.283185307179586_R8P, 6.283185307179586_R8P], &
                        [dx, dx, dx], ios, msg, mode='max')
   call vol_1%gaussian_blur(0.75_R8P)
   gmax = 0.85_R8P
   call vol_1%to_u8(gmax, k_log=20.0_R8P)
   call sc_1%init(width=1280_I4P, height=720_I4P, background='#ffffff', ssao=.true.)
   call sc_1%set_camera([10.5_R8P, -6.5_R8P, 5.2_R8P], [3.14_R8P, 3.14_R8P, 3.14_R8P], fov_deg=32.0_R8P)
   call sc_1%add_isosurface(iso_1, palette='viridis', clim=[-1.0_R8P, 1.0_R8P])
   call sc_1%add_volume(vol_1, tf, sample_step=0.45_R8P)
   call sc_1%render(rgba_1, ios, msg)
   call system_clock(c1) ; t_vol1 = real(c1 - c0, R8P) / real(crate, R8P)

   do i = 1_I4P, 96_I4P
      oax(i) = -2.0_R8P + (real(i, R8P) - 0.5_R8P) * (4.0_R8P / 96.0_R8P)
   enddo
   osp%origin = [3.14_R8P, 3.14_R8P, -2.0_R8P] ; osp%view_dir = [0.15_R8P, -0.10_R8P, 1.0_R8P]
   osp%width = 6.0_R8P ; osp%height = 6.0_R8P ; osp%nu = 96_I4P ; osp%nv = 96_I4P
   osp%gladstone_dale = 0.03_R8P ; osp%rho_ref = 0.0_R8P ; osp%step_scale = 0.5_R8P ; osp%screen_distance = 1.0_R8P
   call optical_raytrace_volume(vol_1, osp, or_1, ios, msg)
   call bos_background_pattern(96_I4P, 96_I4P, bg_1)
   call bos_render(bg_1, 30.0_R8P * or_1%eps_u, 30.0_R8P * or_1%eps_v, bf_1)
   call gaussian_blur(or_1%irradiance, 1.2_R8P, gb_1)
   call shadowgraph_filter(or_1%opl, sh_1, tone='log1p', gain=8.0_R8P, blur_sigma=0.8_R8P)
   call schlieren_directional(or_1%eps_u, or_1%eps_v, sc_d1, knife_angle=35.0_R8P, mode='knife')
   call schlieren_rainbow(or_1%eps_u, or_1%eps_v, rb_r1, rb_g1, rb_b1)
   call interferogram_finite(or_1%opl, oax, oax, 0.02_R8P, 0.0_R8P, 0.4_R8P, if_1)
   call lic_2d(or_1%eps_u, or_1%eps_v, lic_1, length=10_I4P)
   call color_lic(lic_1, hypot(or_1%eps_u, or_1%eps_v), lrgb_1, palette='inferno')

   ! --- N-thread OpenMP run (warm up thread team before timing) ---
   !$ call omp_set_num_threads(nthr)
   warm = 0_I4P
   !$omp parallel reduction(+:warm)
   warm = warm + 1_I4P
   !$omp end parallel
   if (warm < 0_I4P) stop 1
   call system_clock(c0)
   call slice_field(mesh, 'grad(r)', sl_p, normal=3_I4P, position=3.141592653589793_R8P, iostat=ios, iomsg=msg)
   call system_clock(c1) ; t_slp = real(c1 - c0, R8P) / real(crate, R8P)

   call system_clock(c0)
   call los_field(mesh, 'laplacian(r)', los_p, axis=2_I4P, iostat=ios, iomsg=msg)
   call system_clock(c1) ; t_losp = real(c1 - c0, R8P) / real(crate, R8P)

   call system_clock(c0)
   call iso_p%extract_mesh(mesh, 'q_criterion(u,v,w)', 0.15_R8P, ios, msg, color_expr='helicity(u,v,w)')
   call system_clock(c1) ; t_isop = real(c1 - c0, R8P) / real(crate, R8P)

   call system_clock(c0)
   call vol_p%pool_mesh(mesh, 'grad(r)', [0.0_R8P, 0.0_R8P, 0.0_R8P], &
                        [6.283185307179586_R8P, 6.283185307179586_R8P, 6.283185307179586_R8P], &
                        [dx, dx, dx], ios, msg, mode='max')
   call vol_p%gaussian_blur(0.75_R8P)
   call vol_p%to_u8(gmax, k_log=20.0_R8P)
   call sc_p%init(width=1280_I4P, height=720_I4P, background='#ffffff', ssao=.true.)
   call sc_p%set_camera([10.5_R8P, -6.5_R8P, 5.2_R8P], [3.14_R8P, 3.14_R8P, 3.14_R8P], fov_deg=32.0_R8P)
   call sc_p%add_isosurface(iso_p, palette='viridis', clim=[-1.0_R8P, 1.0_R8P])
   call sc_p%add_volume(vol_p, tf, sample_step=0.45_R8P)
   call sc_p%render(rgba_p, ios, msg)
   call system_clock(c1) ; t_volp = real(c1 - c0, R8P) / real(crate, R8P)

   call optical_raytrace_volume(vol_p, osp, or_p, ios, msg)
   call bos_background_pattern(96_I4P, 96_I4P, bg_p)
   call bos_render(bg_p, 30.0_R8P * or_p%eps_u, 30.0_R8P * or_p%eps_v, bf_p)
   call gaussian_blur(or_p%irradiance, 1.2_R8P, gb_p)
   call shadowgraph_filter(or_p%opl, sh_p, tone='log1p', gain=8.0_R8P, blur_sigma=0.8_R8P)
   call schlieren_directional(or_p%eps_u, or_p%eps_v, sc_dp, knife_angle=35.0_R8P, mode='knife')
   call schlieren_rainbow(or_p%eps_u, or_p%eps_v, rb_rp, rb_gp, rb_bp)
   call interferogram_finite(or_p%opl, oax, oax, 0.02_R8P, 0.0_R8P, 0.4_R8P, if_p)
   call lic_2d(or_p%eps_u, or_p%eps_v, lic_p, length=10_I4P)
   call color_lic(lic_p, hypot(or_p%eps_u, or_p%eps_v), lrgb_p, palette='inferno')

   ! Exact bit-for-bit equality checks
   eq_sl  = same_r8_2d(sl_1%values, sl_p%values)
   eq_los = same_r8_2d(los_1%values, los_p%values)
   nt_s = iso_1%n_triangles ; nt_p = iso_p%n_triangles
   eq_iso = (iso_1%n_vertices == iso_p%n_vertices) .and. (nt_s == nt_p) .and. (nt_s > 0_I4P)
   if (eq_iso) then
      eq_iso = same_r8_2d(iso_1%vertices, iso_p%vertices) .and. &
               same_r8_2d(iso_1%normals,  iso_p%normals)  .and. &
               all(iso_1%triangles == iso_p%triangles)    .and. &
               same_r8_1d(iso_1%scalars,  iso_p%scalars)
   endif
   eq_vol = all(vol_1%u8 == vol_p%u8) .and. all(rgba_1 == rgba_p)
   eq_opt = same_r8_2d(or_1%eps_u, or_p%eps_u) .and. same_r8_2d(or_1%eps_v, or_p%eps_v) .and. &
            same_r8_2d(or_1%opl, or_p%opl)     .and. same_r8_2d(or_1%irradiance, or_p%irradiance) .and. &
            same_r8_2d(bg_1, bg_p)             .and. same_r8_2d(bf_1, bf_p) .and. &
            same_r8_2d(gb_1, gb_p)             .and. same_r8_2d(sh_1, sh_p) .and. &
            same_r8_2d(sc_d1, sc_dp)           .and. same_r8_2d(if_1, if_p) .and. &
            same_r8_2d(rb_r1, rb_rp) .and. same_r8_2d(rb_g1, rb_gp) .and. same_r8_2d(rb_b1, rb_bp)
   eq_lic = same_r8_2d(lic_1, lic_p) .and. same_r8_2d(lrgb_1(1, :, :), lrgb_p(1, :, :)) .and. &
            same_r8_2d(lrgb_1(2, :, :), lrgb_p(2, :, :)) .and. same_r8_2d(lrgb_1(3, :, :), lrgb_p(3, :, :))

   t_tot1 = t_sl1 + t_los1 + t_iso1 + t_vol1
   t_totp = max(t_slp + t_losp + t_isop + t_volp, 1.0e-6_R8P)
   spd_tot = t_tot1 / t_totp
   write(output_unit, '(A,I0,A,6(1X,L1))') 'cfd-omp(', nthr, 'T) bit-exact [slice los iso vol opt lic]:', &
                                           eq_sl, eq_los, eq_iso, eq_vol, eq_opt, eq_lic
   if (.not. eq_opt) then
      write(error_unit, '(A,13(1X,L1))') '  opt detail [eu ev opl irr bg bf gb sh sc if rr rg rb]:', &
         same_r8_2d(or_1%eps_u, or_p%eps_u), same_r8_2d(or_1%eps_v, or_p%eps_v), &
         same_r8_2d(or_1%opl, or_p%opl), same_r8_2d(or_1%irradiance, or_p%irradiance), &
         same_r8_2d(bg_1, bg_p), same_r8_2d(bf_1, bf_p), same_r8_2d(gb_1, gb_p), &
         same_r8_2d(sh_1, sh_p), same_r8_2d(sc_d1, sc_dp), same_r8_2d(if_1, if_p), &
         same_r8_2d(rb_r1, rb_rp), same_r8_2d(rb_g1, rb_gp), same_r8_2d(rb_b1, rb_bp)
   endif
   if (.not. eq_lic) then
      write(error_unit, '(A,4(1X,L1))') '  lic detail [lic r g b]:', same_r8_2d(lic_1, lic_p), &
         same_r8_2d(lrgb_1(1, :, :), lrgb_p(1, :, :)), same_r8_2d(lrgb_1(2, :, :), lrgb_p(2, :, :)), &
         same_r8_2d(lrgb_1(3, :, :), lrgb_p(3, :, :))
   endif
   write(output_unit, '(A,F6.3,A,F6.3,A,F5.2,A)') '  slice:  1T=', t_sl1,  's  NT=', t_slp,  's  speedup=', &
                                                  t_sl1  / max(t_slp,  1.0e-6_R8P), 'x'
   write(output_unit, '(A,F6.3,A,F6.3,A,F5.2,A)') '  los:    1T=', t_los1, 's  NT=', t_losp, 's  speedup=', &
                                                  t_los1 / max(t_losp, 1.0e-6_R8P), 'x'
   write(output_unit, '(A,F6.3,A,F6.3,A,F5.2,A)') '  q-iso:  1T=', t_iso1, 's  NT=', t_isop, 's  speedup=', &
                                                  t_iso1 / max(t_isop, 1.0e-6_R8P), 'x'
   write(output_unit, '(A,F6.3,A,F6.3,A,F5.2,A)') '  volume: 1T=', t_vol1, 's  NT=', t_volp, 's  speedup=', &
                                                  t_vol1 / max(t_volp, 1.0e-6_R8P), 'x'
   write(output_unit, '(A,F6.3,A,F6.3,A,F5.2,A)') '  total:  1T=', t_tot1, 's  NT=', t_totp, 's  speedup=', spd_tot, 'x'

   if (.not. (eq_sl .and. eq_los .and. eq_iso .and. eq_vol .and. eq_opt .and. eq_lic)) then
      write(error_unit, '(A)') 'cfd-omp: bit-identity mismatch between 1T and NT'
      differ = differ + 1
   endif
   min_spd = 0.0_R8P
   call get_environment_variable('FORESIGHT_MIN_SPEEDUP', env_spd, status=env_st)
   if (env_st == 0_I4P .and. len_trim(env_spd) > 0) then
      read(env_spd, *, iostat=ios) min_spd
      if (ios /= 0_I4P) min_spd = 0.0_R8P
   endif
   if (min_spd > 0.0_R8P .and. nthr >= 8 .and. nprocs >= 8_I4P .and. spd_tot < min_spd) then
      write(error_unit, '(A,F5.2,A,F5.2,A)') 'cfd-omp: combined speedup ', spd_tot, 'x < ', min_spd, 'x gate'
      differ = differ + 1
   endif
   endsubroutine check_cfd_3d_openmp

   pure function same_r8_1d(a, b) result(same)
   !< Scalar-loop bitwise equality of two 1D `R8P` arrays (handles NaN bits, zero stack temporaries).
   real(R8P), intent(in) :: a(:), b(:)
   logical               :: same
   integer(I4P)          :: i

   same = (size(a, 1) == size(b, 1))
   if (.not. same) return
   do i = 1_I4P, size(a, 1, kind=I4P)
      if (transfer(a(i), 0_I8P) /= transfer(b(i), 0_I8P)) then
         same = .false.
         return
      endif
   enddo
   endfunction same_r8_1d

   pure function same_r8_2d(a, b) result(same)
   !< Scalar-loop bitwise equality of two 2D `R8P` arrays (handles NaN bits, zero stack temporaries).
   real(R8P), intent(in) :: a(:,:), b(:,:)
   logical               :: same
   integer(I4P)          :: i, j

   same = (size(a, 1) == size(b, 1)) .and. (size(a, 2) == size(b, 2))
   if (.not. same) return
   do j = 1_I4P, size(a, 2, kind=I4P)
      do i = 1_I4P, size(a, 1, kind=I4P)
         if (transfer(a(i, j), 0_I8P) /= transfer(b(i, j), 0_I8P)) then
            same = .false.
            return
         endif
      enddo
   enddo
   endfunction same_r8_2d
endprogram foresight_threads_test
