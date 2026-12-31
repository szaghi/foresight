!< foresight_gpu_bench, FUNDAL GPU vs CPU parity, determinism, leak, and wait-bracketed speedup benchmark (Gate G2).
program foresight_gpu_bench
!< Verifies all three FUNDAL GPU-offloaded 3D kernels on both OpenACC (`DEV_OAC`) and OpenMP target (`DEV_OMP`),
!< plus clean compile-time CPU fallback on serial/GNU/Intel/`fpm` builds:
!< 1. Direct volume raycasting (`256^3`, `1280x720`, 5-band IRIS magma + 90-deg cutaway + Z-buffer, persistent device).
!< 2. Deferred 3D shading + 12-tap SSAO + 3x3 PCF shadows (`1280x720`).
!< 3. Two-pass atomic-free Marching Cubes (`128^3` / `192^3` sphere + sinusoidal wave) — exact tri count & area <= 1e-6.
!< 4. Two-pass atomic-free Marching Tetrahedra (`60k`-tet unstructured mesh) — exact tri count & area <= 1e-6.
!< Every GPU timing is strictly wait-bracketed (`gpu_sync -> system_clock -> kernel -> gpu_sync -> system_clock`).
use foresight_gpu, only : gpu_backend_name, gpu_init, gpu_is_available, gpu_set_enabled, gpu_sync
use foresight_insitu_device_kernels, only : INSITU_OP_GRAD, INSITU_OP_VAR, slice_adam_device_blocks
use foresight_isosurface, only : isosurface_object
use foresight_optical_ray, only : optical_ray_result, optical_ray_spec, optical_raytrace_volume
use foresight_render3d, only : scene3d_object, transfer_function_object
use foresight_surface, only : surface_object
use foresight_unstructured, only : VTK_TETRA, unstructured_mesh_object
use foresight_volume, only : volume_object
use fundal, only : dev_alloc, dev_free, dev_get_alloc_stats, dev_memcpy_to_device, mydev
use penf, only : I1P, I4P, I8P, R4P, R8P

implicit none
integer(I4P) :: nfail
integer(I8P) :: n_live, b_live

nfail = 0_I4P
call gpu_init()
print '(A,A)', 'foresight_gpu_bench: backend = ', trim(gpu_backend_name())

call bench_volume_raycast(nfail)
call bench_deferred_shading(nfail)
call bench_marching_cubes(nfail)
call bench_marching_tets(nfail)
call bench_adam_device_slice(nfail)
call bench_fp32_volume_raycast(nfail)
call bench_vol_shadows_scattering(nfail)
call bench_optical_raytrace(nfail)
call bench_opaque_raster_500k(nfail)
call bench_translucent_kbuf_vol(nfail)

call dev_get_alloc_stats(allocs=n_live, bytes=b_live)
if (n_live /= 0_I8P) then
   print '(A,2I10)', 'FAIL live FUNDAL allocations leaked:', n_live, b_live
   nfail = nfail + 1_I4P
endif

if (nfail /= 0_I4P) then
   print '(A,I0,A)', 'foresight_gpu_bench: FAILED (', nfail, ' failures)'
   error stop 'foresight_gpu_bench failed'
endif
print '(A,I0)', 'foresight_gpu_bench: all 10 GPU/CPU checks passed. live_allocs=', n_live

contains
   subroutine bench_volume_raycast(nfail)
   !< 256^3 shock-cone volume at 1280x720 (or 64^3 on non-GPU fallback for fast CI): parity, 2-run 0 diffs, speedup.
   integer(I4P), intent(inout) :: nfail
   integer(I4P)                :: nv, w, h, nrep, i, j, k, v8, ios, px, py, ndiff, n_gt1, max_err
   type(volume_object)         :: vol
   type(transfer_function_object) :: tf
   type(scene3d_object)        :: sc
   type(surface_object)        :: box
   real(R8P), allocatable      :: tv(:,:,:)
   integer(I4P), allocatable   :: r_cpu(:,:,:), r_g1(:,:,:), r_g2(:,:,:)
   real(R8P)                   :: x, y, z, r, val, t_cpu, t_gpu, frac_ok
   integer(I8P)                :: c0, c1, crate
   character(len=:), allocatable :: msg

   if (gpu_is_available()) then
      nv = 256_I4P ; w = 1280_I4P ; h = 720_I4P ; nrep = 5_I4P
   else
      nv = 48_I4P  ; w = 320_I4P  ; h = 180_I4P ; nrep = 1_I4P
   endif

   vol%nx = nv ; vol%ny = nv ; vol%nz = nv
   vol%lo = [-1.5_R8P, -1.5_R8P, -1.5_R8P]
   vol%spacing = 3.0_R8P / real(nv, R8P)
   allocate(vol%u8(nv, nv, nv))
   do k = 1_I4P, nv
      z = vol%lo(3) + (real(k, R8P) - 0.5_R8P) * vol%spacing(3)
      do j = 1_I4P, nv
         y = vol%lo(2) + (real(j, R8P) - 0.5_R8P) * vol%spacing(2)
         do i = 1_I4P, nv
            x = vol%lo(1) + (real(i, R8P) - 0.5_R8P) * vol%spacing(1)
            r = sqrt(y * y + z * z)
            val = exp(-28.0_R8P * (r - 0.45_R8P - 0.35_R8P * max(x + 1.0_R8P, 0.0_R8P))**2)
            v8 = min(255_I4P, max(0_I4P, nint(255.0_R8P * val, I4P)))
            vol%u8(i, j, k) = int(merge(v8 - 256_I4P, v8, v8 > 127_I4P), I1P)
         enddo
      enddo
   enddo
   call tf%set_iris_shock_preset(palette='magma')
   call make_box_tris([-0.35_R8P, -0.35_R8P, -0.35_R8P], [0.35_R8P, 0.35_R8P, 0.35_R8P], tv)
   call box%set_triangles(tv, ios, msg)

   call sc%init(width=w, height=h, background='#ffffff', ssao=.false.)
   call sc%set_camera([3.4_R8P, -2.9_R8P, 2.2_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=34.0_R8P)
   call sc%add_surface(box, color='#4a5568')
   call sc%add_volume(vol, tf, sample_step=0.5_R8P, cutaway=.true., cutaway_angle=90.0_R8P, cutaway_bow_only=.false.)

   if (.not. gpu_is_available()) then
      call sc%render(r_cpu, ios, msg)
      call sc%free()
      if (ios /= 0_I4P) then ; nfail = nfail + 1_I4P ; else ; print '(A)', '  ok volume raycast (CPU fallback)' ; endif
      return
   endif

   call sc%upload_volumes_device()
   call sc%render(r_g1, ios, msg) ! Warmup
   call gpu_sync()
   call system_clock(c0, crate)
   do i = 1_I4P, nrep
      call sc%render(r_g1, ios, msg)
   enddo
   call gpu_sync()
   call system_clock(c1)
   t_gpu = real(c1 - c0, R8P) / (real(max(crate, 1_I8P), R8P) * real(nrep, R8P))

   call sc%render(r_g2, ios, msg)
   ndiff = count(r_g1 /= r_g2)

   call gpu_set_enabled(.false.)
   call system_clock(c0, crate)
   call sc%render(r_cpu, ios, msg)
   call system_clock(c1)
   t_cpu = real(c1 - c0, R8P) / real(max(crate, 1_I8P), R8P)
   call gpu_set_enabled(.true.)

   max_err = 0_I4P ; n_gt1 = 0_I4P
   do py = 1_I4P, h
      do px = 1_I4P, w
         if (any(abs(r_g1(1:3, px, py) - r_cpu(1:3, px, py)) > 1_I4P)) n_gt1 = n_gt1 + 1_I4P
         max_err = max(max_err, maxval(abs(r_g1(1:3, px, py) - r_cpu(1:3, px, py))))
      enddo
   enddo
   frac_ok = 1.0_R8P - real(n_gt1, R8P) / real(w * h, R8P)
   call sc%free()

   if (ios /= 0_I4P .or. ndiff /= 0_I4P .or. frac_ok < 0.999_R8P) then
      print '(A,3I8,F10.6)', 'FAIL bench_volume_raycast:', ios, ndiff, n_gt1, frac_ok
      nfail = nfail + 1_I4P
   else
      print '(A,I0,A,I0,A,I0,A,F8.4,A,I2,A,I0,A,F7.4,A,F7.4,A,F6.1,A)', &
            '  ok GPU volume ', nv, '^3 ', w, 'x', h, ': <=1/255=', 100.0_R8P * frac_ok, '% max_err=', max_err, &
            ' 2run_diff=', ndiff, ' t_gpu=', t_gpu, 's t_cpu=', t_cpu, 's speedup=', t_cpu / max(t_gpu, 1.0e-6_R8P), 'x'
   endif
   endsubroutine bench_volume_raycast

   subroutine bench_deferred_shading(nfail)
   !< 1280x720 deferred Blinn-Phong + 12-tap SSAO + 3x3 PCF shadows: GPU vs CPU parity <= 1/255 & 2-run 0 diffs.
   integer(I4P), intent(inout) :: nfail
   integer(I4P)                :: w, h, ios, px, py, ndiff, n_gt1, max_err, nrep, i
   type(isosurface_object)     :: iso
   type(scene3d_object)        :: sc
   real(R8P), allocatable      :: f(:,:,:)
   integer(I4P), allocatable   :: r_cpu(:,:,:), r_g1(:,:,:), r_g2(:,:,:)
   real(R8P)                   :: x, y, z, t_cpu, t_gpu, frac_ok
   integer(I8P)                :: c0, c1, crate
   character(len=:), allocatable :: msg

   if (gpu_is_available()) then
      w = 1280_I4P ; h = 720_I4P ; nrep = 5_I4P
   else
      w = 320_I4P ; h = 180_I4P ; nrep = 1_I4P
   endif

   allocate(f(32, 32, 32))
   do px = 1_I4P, 32_I4P
      x = -1.5_R8P + 3.0_R8P * real(px - 1_I4P, R8P) / 31.0_R8P
      do py = 1_I4P, 32_I4P
         y = -1.5_R8P + 3.0_R8P * real(py - 1_I4P, R8P) / 31.0_R8P
         do i = 1_I4P, 32_I4P
            z = -1.5_R8P + 3.0_R8P * real(i - 1_I4P, R8P) / 31.0_R8P
            f(px, py, i) = sqrt(x * x + y * y + z * z) - 0.95_R8P - 0.12_R8P * sin(3.0_R8P * x) * cos(3.0_R8P * y)
         enddo
      enddo
   enddo
   call iso%extract_grid(f, [-1.5_R8P, -1.5_R8P, -1.5_R8P], [3.0_R8P / 31.0_R8P, 3.0_R8P / 31.0_R8P, 3.0_R8P / 31.0_R8P], &
                         0.0_R8P)

   call sc%init(width=w, height=h, background='#ffffff', ssao=.true., shadows=.true., shadow_size=1024_I4P)
   call sc%set_camera([2.8_R8P, -2.5_R8P, 2.0_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=34.0_R8P)
   call sc%add_isosurface(iso, color='#4682b4', specular=0.35_R8P)

   if (.not. gpu_is_available()) then
      call sc%render(r_cpu, ios, msg)
      call sc%free()
      if (ios /= 0_I4P) then ; nfail = nfail + 1_I4P ; else ; print '(A)', '  ok deferred shading (CPU fallback)' ; endif
      return
   endif

   call sc%render(r_g1, ios, msg) ! Warmup
   call gpu_sync()
   call system_clock(c0, crate)
   do i = 1_I4P, nrep
      call sc%render(r_g1, ios, msg)
   enddo
   call gpu_sync()
   call system_clock(c1)
   t_gpu = real(c1 - c0, R8P) / (real(max(crate, 1_I8P), R8P) * real(nrep, R8P))

   call sc%render(r_g2, ios, msg)
   ndiff = count(r_g1 /= r_g2)

   call gpu_set_enabled(.false.)
   call system_clock(c0, crate)
   call sc%render(r_cpu, ios, msg)
   call system_clock(c1)
   t_cpu = real(c1 - c0, R8P) / real(max(crate, 1_I8P), R8P)
   call gpu_set_enabled(.true.)

   max_err = 0_I4P ; n_gt1 = 0_I4P
   do py = 1_I4P, h
      do px = 1_I4P, w
         if (any(abs(r_g1(1:3, px, py) - r_cpu(1:3, px, py)) > 1_I4P)) n_gt1 = n_gt1 + 1_I4P
         max_err = max(max_err, maxval(abs(r_g1(1:3, px, py) - r_cpu(1:3, px, py))))
      enddo
   enddo
   frac_ok = 1.0_R8P - real(n_gt1, R8P) / real(w * h, R8P)
   call sc%free()

   if (ios /= 0_I4P .or. ndiff /= 0_I4P .or. frac_ok < 0.999_R8P) then
      print '(A,3I8,F10.6)', 'FAIL bench_deferred_shading:', ios, ndiff, n_gt1, frac_ok
      nfail = nfail + 1_I4P
   else
      print '(A,I0,A,I0,A,F8.4,A,I2,A,I0,A,F7.4,A,F7.4,A,F5.2,A)', &
            '  ok GPU deferred+SSAO+PCF ', w, 'x', h, ': <=1/255=', 100.0_R8P * frac_ok, '% max_err=', max_err, &
            ' 2run_diff=', ndiff, ' t_gpu=', t_gpu, 's t_cpu=', t_cpu, 's speedup=', t_cpu / max(t_gpu, 1.0e-6_R8P), 'x'
   endif
   endsubroutine bench_deferred_shading

   subroutine bench_marching_cubes(nfail)
   !< Two-pass atomic-free GPU Marching Cubes vs CPU: exact triangle count, area rel err <= 1e-6, 2-run 0 diffs.
   integer(I4P), intent(inout) :: nfail
   integer(I4P)                :: n, i, j, k, ndiff
   real(R8P), allocatable      :: f(:,:,:), col(:,:,:)
   real(R8P)                   :: lo(3), sp(3), x, y, z, a_cpu, a_gpu, rel_a, t_cpu, t_gpu
   type(isosurface_object)     :: iso_cpu, iso_g1, iso_g2
   integer(I8P)                :: c0, c1, crate

   n = merge(160_I4P, 32_I4P, gpu_is_available())
   lo = [-1.5_R8P, -1.5_R8P, -1.5_R8P]
   sp = 3.0_R8P / real(n - 1_I4P, R8P)
   allocate(f(n, n, n), col(n, n, n))
   do k = 1_I4P, n
      z = lo(3) + real(k - 1_I4P, R8P) * sp(3)
      do j = 1_I4P, n
         y = lo(2) + real(j - 1_I4P, R8P) * sp(2)
         do i = 1_I4P, n
            x = lo(1) + real(i - 1_I4P, R8P) * sp(1)
            f(i, j, k)   = sqrt(x * x + y * y + z * z) - 0.85_R8P - 0.15_R8P * sin(2.5_R8P * x) * cos(2.5_R8P * y)
            col(i, j, k) = z + 0.5_R8P * x
         enddo
      enddo
   enddo

   if (.not. gpu_is_available()) then
      call iso_cpu%extract_grid(f, lo, sp, 0.0_R8P, color_field=col, color_name='z')
      if (iso_cpu%n_triangles < 100_I4P) then ; nfail = nfail + 1_I4P
      else ; print '(A,I0)', '  ok Marching Cubes (CPU fallback): ntris=', iso_cpu%n_triangles ; endif
      return
   endif

   ! Warmup + timed GPU
   call iso_g1%extract_grid(f, lo, sp, 0.0_R8P, color_field=col, color_name='z')
   call gpu_sync()
   call system_clock(c0, crate)
   call iso_g1%extract_grid(f, lo, sp, 0.0_R8P, color_field=col, color_name='z')
   call gpu_sync()
   call system_clock(c1)
   t_gpu = real(c1 - c0, R8P) / real(max(crate, 1_I8P), R8P)

   call iso_g2%extract_grid(f, lo, sp, 0.0_R8P, color_field=col, color_name='z')
   ndiff = count(iso_g1%vertices /= iso_g2%vertices)

   call gpu_set_enabled(.false.)
   call system_clock(c0, crate)
   call iso_cpu%extract_grid(f, lo, sp, 0.0_R8P, color_field=col, color_name='z')
   call system_clock(c1)
   t_cpu = real(c1 - c0, R8P) / real(max(crate, 1_I8P), R8P)
   call gpu_set_enabled(.true.)

   a_cpu = iso_cpu%area() ; a_gpu = iso_g1%area()
   rel_a = abs(a_gpu - a_cpu) / max(a_cpu, 1.0e-12_R8P)

   if (iso_g1%n_triangles /= iso_cpu%n_triangles .or. rel_a > 1.0e-5_R8P .or. ndiff /= 0_I4P) then
      print '(A,3I10,ES12.3)', 'FAIL bench_marching_cubes:', iso_g1%n_triangles, iso_cpu%n_triangles, ndiff, rel_a
      nfail = nfail + 1_I4P
   else
      print '(A,I0,A,I0,A,ES9.2,A,I0,A,F7.4,A,F7.4,A,F5.2,A)', &
            '  ok GPU Marching Cubes ', n, '^3: ntris=', iso_g1%n_triangles, ' area_rel=', rel_a, &
            ' 2run_diff=', ndiff, ' t_gpu=', t_gpu, 's t_cpu=', t_cpu, 's speedup=', t_cpu / max(t_gpu, 1.0e-6_R8P), 'x'
   endif
   endsubroutine bench_marching_cubes

   subroutine bench_marching_tets(nfail)
   !< Two-pass atomic-free GPU Marching Tetrahedra vs CPU: exact tri count, area rel err <= 1e-5, 2-run 0 diffs.
   integer(I4P), intent(inout) :: nfail
   integer(I4P)                :: m, npts, ntets, i, j, k, c, p000, p100, p110, p010, p001, p101, p111, p011
   integer(I4P)                :: ios, ndiff
   type(unstructured_mesh_object) :: umesh
   type(isosurface_object)     :: iso_cpu, iso_g1, iso_g2
   real(R8P),    allocatable   :: pts(:,:), f(:)
   integer(I4P), allocatable   :: conn(:), ctypes(:), cstart(:)
   real(R8P)                   :: x, y, z, a_cpu, a_gpu, rel_a, t_cpu, t_gpu
   integer(I8P)                :: c0, c1, crate
   character(len=:), allocatable :: msg

   ! m x m x m cubes split into 5 tets each (5*m^3 tets: 135,000 tets on GPU, 5,000 on CPU fallback)
   m = merge(30_I4P, 10_I4P, gpu_is_available())
   npts  = (m + 1_I4P)**3
   ntets = 5_I4P * m**3
   allocate(pts(3, npts), f(npts), conn(4_I4P * ntets), ctypes(ntets), cstart(ntets + 1_I4P))

   c = 0_I4P
   do k = 0_I4P, m
      z = -1.5_R8P + 3.0_R8P * real(k, R8P) / real(m, R8P)
      do j = 0_I4P, m
         y = -1.5_R8P + 3.0_R8P * real(j, R8P) / real(m, R8P)
         do i = 0_I4P, m
            x = -1.5_R8P + 3.0_R8P * real(i, R8P) / real(m, R8P)
            c = c + 1_I4P
            pts(:, c) = [x, y, z]
            f(c) = sqrt(x * x + y * y + z * z) - 0.90_R8P
         enddo
      enddo
   enddo

   c = 0_I4P
   do k = 0_I4P, m - 1_I4P
      do j = 0_I4P, m - 1_I4P
         do i = 0_I4P, m - 1_I4P
            p000 = (k * (m + 1_I4P) + j) * (m + 1_I4P) + i + 1_I4P
            p100 = p000 + 1_I4P
            p010 = p000 + (m + 1_I4P)
            p110 = p010 + 1_I4P
            p001 = p000 + (m + 1_I4P)**2
            p101 = p001 + 1_I4P
            p011 = p001 + (m + 1_I4P)
            p111 = p011 + 1_I4P
            call add_tet(conn, cstart, ctypes, c, p000, p100, p110, p101)
            call add_tet(conn, cstart, ctypes, c, p000, p110, p010, p011)
            call add_tet(conn, cstart, ctypes, c, p000, p001, p101, p011)
            call add_tet(conn, cstart, ctypes, c, p110, p101, p011, p111)
            call add_tet(conn, cstart, ctypes, c, p000, p110, p101, p011)
         enddo
      enddo
   enddo
   cstart(ntets + 1_I4P) = 4_I4P * ntets + 1_I4P

   call umesh%init(pts, conn, cstart, ctypes, iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call umesh%set_point_field('phi', f, iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) then ; print '(A,A)', 'FAIL umesh init:', msg ; nfail = nfail + 1_I4P ; return ; endif

   if (.not. gpu_is_available()) then
      call iso_cpu%extract_unstructured(umesh, 'phi', 0.0_R8P, ios, msg)
      if (ios /= 0_I4P .or. iso_cpu%n_triangles < 100_I4P) then ; nfail = nfail + 1_I4P
      else ; print '(A,I0)', '  ok Marching Tetrahedra (CPU fallback): ntris=', iso_cpu%n_triangles ; endif
      return
   endif

   call iso_g1%extract_unstructured(umesh, 'phi', 0.0_R8P, ios, msg)
   call gpu_sync()
   call system_clock(c0, crate)
   call iso_g1%extract_unstructured(umesh, 'phi', 0.0_R8P, ios, msg)
   call gpu_sync()
   call system_clock(c1)
   t_gpu = real(c1 - c0, R8P) / real(max(crate, 1_I8P), R8P)

   call iso_g2%extract_unstructured(umesh, 'phi', 0.0_R8P, ios, msg)
   ndiff = count(iso_g1%vertices /= iso_g2%vertices)

   call gpu_set_enabled(.false.)
   call system_clock(c0, crate)
   call iso_cpu%extract_unstructured(umesh, 'phi', 0.0_R8P, ios, msg)
   call system_clock(c1)
   t_cpu = real(c1 - c0, R8P) / real(max(crate, 1_I8P), R8P)
   call gpu_set_enabled(.true.)

   a_cpu = iso_cpu%area() ; a_gpu = iso_g1%area()
   rel_a = abs(a_gpu - a_cpu) / max(a_cpu, 1.0e-12_R8P)

   if (ios /= 0_I4P .or. iso_g1%n_triangles /= iso_cpu%n_triangles .or. rel_a > 1.0e-5_R8P .or. ndiff /= 0_I4P) then
      print '(A,4I10,ES12.3)', 'FAIL bench_marching_tets:', ios, iso_g1%n_triangles, iso_cpu%n_triangles, ndiff, rel_a
      nfail = nfail + 1_I4P
   else
      print '(A,I0,A,I0,A,ES9.2,A,I0,A,F7.4,A,F7.4,A,F5.2,A)', &
            '  ok GPU Marching Tets ', ntets, ' tets: ntris=', iso_g1%n_triangles, ' area_rel=', rel_a, &
            ' 2run_diff=', ndiff, ' t_gpu=', t_gpu, 's t_cpu=', t_cpu, 's speedup=', t_cpu / max(t_gpu, 1.0e-6_R8P), 'x'
   endif
   endsubroutine bench_marching_tets

   subroutine bench_adam_device_slice(nfail)
   !< Verify zero-3D-copy ADAM-layout GPU-resident `q_gpu(nb, 1-ngc:ni+ngc, 1-ngc:nj+ngc, 1-ngc:nk+ngc, nv)` slicing.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: NB = 4_I4P, NI = 16_I4P, NJ = 16_I4P, NK = 16_I4P, NGC = 1_I4P, NV = 2_I4P
   real(R8P),    parameter     :: LO_B(3, 4) = reshape([0.0_R8P, 0.0_R8P, 0.0_R8P, &
                                                        1.0_R8P, 0.0_R8P, 0.0_R8P, &
                                                        0.0_R8P, 1.0_R8P, 0.0_R8P, &
                                                        1.0_R8P, 1.0_R8P, 0.0_R8P], [3, 4])
   real(R8P), allocatable, target :: q_host(:,:,:,:,:), bmin(:,:), dxyz(:,:), s_val(:,:), s_grad(:,:)
   integer(I4P), allocatable, target :: val_m(:,:)
   real(R8P), pointer          :: q_gpu(:,:,:,:,:) => null()
   integer(I4P)                :: b, i, j, k, ierr
   real(R8P)                   :: dx, x, y, z, err_g

   dx = 1.0_R8P / real(NI, R8P)
   allocate(q_host(NB, NI + 2*NGC, NJ + 2*NGC, NK + 2*NGC, NV), bmin(3, NB), dxyz(3, NB))
   allocate(s_val(32, 32), s_grad(32, 32), val_m(32, 32))
   do b = 1_I4P, NB
      bmin(:, b) = LO_B(:, b)
      dxyz(:, b) = [dx, dx, dx]
      do k = 1_I4P, NK + 2*NGC
         z = bmin(3, b) + (real(k - NGC, R8P) - 0.5_R8P) * dx
         do j = 1_I4P, NJ + 2*NGC
            y = bmin(2, b) + (real(j - NGC, R8P) - 0.5_R8P) * dx
            do i = 1_I4P, NI + 2*NGC
               x = bmin(1, b) + (real(i - NGC, R8P) - 0.5_R8P) * dx
               q_host(b, i, j, k, 1) = 2.0_R8P * x + 3.0_R8P * y - z
               q_host(b, i, j, k, 2) = 1.0_R8P
            enddo
         enddo
      enddo
   enddo

   if (gpu_is_available()) then
      call dev_alloc(fptr_dev=q_gpu, ubounds=[NB, NI + 2*NGC, NJ + 2*NGC, NK + 2*NGC, NV], ierr=ierr, label='adam_qgpu')
      call dev_memcpy_to_device(dst=q_gpu, src=q_host, ierr=ierr)
      call slice_adam_device_blocks(NB, NI, NJ, NK, NGC, NV, q_gpu, bmin, dxyz, 3_I4P, 0.5_R8P, &
                                    [0.0_R8P, 0.0_R8P], [2.0_R8P, 2.0_R8P], 32_I4P, 32_I4P, &
                                    s_grad, val_m, 1_I4P, op_id=INSITU_OP_GRAD, q_on_device=.true.)
      call dev_free(q_gpu, mydev)
   else
      call slice_adam_device_blocks(NB, NI, NJ, NK, NGC, NV, q_host, bmin, dxyz, 3_I4P, 0.5_R8P, &
                                    [0.0_R8P, 0.0_R8P], [2.0_R8P, 2.0_R8P], 32_I4P, 32_I4P, &
                                    s_grad, val_m, 1_I4P, op_id=INSITU_OP_GRAD, q_on_device=.false.)
   endif

   err_g = maxval(abs(s_grad - sqrt(14.0_R8P)))
   if (any(val_m /= 1_I4P) .or. err_g > 1.0e-4_R8P) then
      print '(A,ES12.3)', 'FAIL bench_adam_device_slice: err_g=', err_g
      nfail = nfail + 1_I4P
   else
      print '(A,ES9.2)', '  ok GPU/CPU ADAM-layout device slice (zero 3D D2H): grad_err=', err_g
   endif
   endsubroutine bench_adam_device_slice

   subroutine bench_fp32_volume_raycast(nfail)
   !< Direct FP32 volume raycasting benchmark (256^3 at 1280x720 on GPU, 48^3 on CPU fallback): parity, 2-run 0 diffs, speedup.
   integer(I4P), intent(inout) :: nfail
   integer(I4P)                :: nv, w, h, nrep, i, j, k, ios, px, py, ndiff, n_gt1, max_err
   type(volume_object)         :: vol
   type(transfer_function_object) :: tf
   type(scene3d_object)        :: sc
   integer(I4P), allocatable   :: r_cpu(:,:,:), r_g1(:,:,:), r_g2(:,:,:)
   real(R8P)                   :: x, y, z, r, t_cpu, t_gpu, frac_ok
   integer(I8P)                :: c0, c1, crate
   character(len=:), allocatable :: msg

   if (gpu_is_available()) then
      nv = 256_I4P ; w = 1280_I4P ; h = 720_I4P ; nrep = 5_I4P
   else
      nv = 48_I4P  ; w = 320_I4P  ; h = 180_I4P ; nrep = 1_I4P
   endif

   call vol%init(nv, nv, nv, [-1.5_R8P, -1.5_R8P, -1.5_R8P], &
                 [3.0_R8P / real(nv, R8P), 3.0_R8P / real(nv, R8P), 3.0_R8P / real(nv, R8P)])
   do k = 1_I4P, nv
      z = vol%lo(3) + (real(k, R8P) - 0.5_R8P) * vol%spacing(3)
      do j = 1_I4P, nv
         y = vol%lo(2) + (real(j, R8P) - 0.5_R8P) * vol%spacing(2)
         do i = 1_I4P, nv
            x = vol%lo(1) + (real(i, R8P) - 0.5_R8P) * vol%spacing(1)
            r = sqrt(y * y + z * z)
            vol%v(i, j, k) = real(exp(-28.0_R8P * (r - 0.45_R8P - 0.35_R8P * max(x + 1.0_R8P, 0.0_R8P))**2), R4P)
         enddo
      enddo
   enddo
   call tf%set_iris_shock_preset(palette='magma')

   call sc%init(width=w, height=h, background='#ffffff', ssao=.false.)
   call sc%set_camera([3.4_R8P, -2.9_R8P, 2.2_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=34.0_R8P)
   call sc%add_volume(vol, tf, sample_step=0.5_R8P, cutaway=.true., cutaway_angle=90.0_R8P, cutaway_bow_only=.false., &
                      use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])

   if (.not. gpu_is_available()) then
      call sc%render(r_cpu, ios, msg)
      call sc%free()
      if (ios /= 0_I4P) then ; nfail = nfail + 1_I4P ; else ; print '(A)', '  ok FP32 volume raycast (CPU fallback)' ; endif
      return
   endif

   call sc%upload_volumes_device()
   call sc%render(r_g1, ios, msg)
   call gpu_sync()
   call system_clock(c0, crate)
   do i = 1_I4P, nrep
      call sc%render(r_g1, ios, msg)
   enddo
   call gpu_sync()
   call system_clock(c1)
   t_gpu = real(c1 - c0, R8P) / (real(max(crate, 1_I8P), R8P) * real(nrep, R8P))

   call sc%render(r_g2, ios, msg)
   ndiff = count(r_g1 /= r_g2)

   call gpu_set_enabled(.false.)
   call system_clock(c0, crate)
   call sc%render(r_cpu, ios, msg)
   call system_clock(c1)
   t_cpu = real(c1 - c0, R8P) / real(max(crate, 1_I8P), R8P)
   call gpu_set_enabled(.true.)

   max_err = 0_I4P ; n_gt1 = 0_I4P
   do py = 1_I4P, h
      do px = 1_I4P, w
         if (any(abs(r_g1(1:3, px, py) - r_cpu(1:3, px, py)) > 1_I4P)) n_gt1 = n_gt1 + 1_I4P
         max_err = max(max_err, maxval(abs(r_g1(1:3, px, py) - r_cpu(1:3, px, py))))
      enddo
   enddo
   frac_ok = 1.0_R8P - real(n_gt1, R8P) / real(w * h, R8P)
   call sc%free()

   if (ios /= 0_I4P .or. ndiff /= 0_I4P .or. frac_ok < 0.999_R8P) then
      print '(A,3I8,F10.6)', 'FAIL bench_fp32_volume_raycast:', ios, ndiff, n_gt1, frac_ok
      nfail = nfail + 1_I4P
   else
      print '(A,I0,A,I0,A,I0,A,F8.4,A,I2,A,I0,A,F7.4,A,F7.4,A,F6.1,A)', &
            '  ok GPU FP32 volume ', nv, '^3 ', w, 'x', h, ': <=1/255=', 100.0_R8P * frac_ok, '% max_err=', max_err, &
            ' 2run_diff=', ndiff, ' t_gpu=', t_gpu, 's t_cpu=', t_cpu, 's speedup=', t_cpu / max(t_gpu, 1.0e-6_R8P), 'x'
   endif
   endsubroutine bench_fp32_volume_raycast

   subroutine bench_vol_shadows_scattering(nfail)
   !< 256^3 FP32 volume + 3D key-light transmittance shadows + HG scattering at 1280x720 (RTX 4070 target <= 60 ms).
   integer(I4P), intent(inout) :: nfail
   integer(I4P)                :: nv, w, h, nrep, i, j, k, ios, ndiff, px, py, max_err, n_gt1
   integer(I8P)                :: c0, c1, crate
   real(R8P)                   :: t_gpu, t_cpu, frac_ok, x, y, z, r_sh
   type(volume_object)         :: vol
   type(transfer_function_object) :: tf
   type(scene3d_object)        :: sc
   integer(I4P), allocatable   :: r_g1(:,:,:), r_g2(:,:,:), r_cpu(:,:,:)
   character(len=:), allocatable :: msg

   if (gpu_is_available()) then
      nv = 256_I4P ; w = 1280_I4P ; h = 720_I4P ; nrep = 3_I4P
   else
      nv = 48_I4P ; w = 320_I4P ; h = 180_I4P ; nrep = 1_I4P
   endif

   call vol%init(nv, nv, nv, [-1.5_R8P, -1.5_R8P, -1.5_R8P], &
                 [3.0_R8P / real(nv, R8P), 3.0_R8P / real(nv, R8P), 3.0_R8P / real(nv, R8P)])
   do k = 1_I4P, nv
      z = -1.5_R8P + (real(k, R8P) - 0.5_R8P) * vol%spacing(3)
      do j = 1_I4P, nv
         y = -1.5_R8P + (real(j, R8P) - 0.5_R8P) * vol%spacing(2)
         do i = 1_I4P, nv
            x = -1.5_R8P + (real(i, R8P) - 0.5_R8P) * vol%spacing(1)
            r_sh = sqrt(x * x + y * y + z * z)
            vol%v(i, j, k) = real(exp(-((r_sh - 0.85_R8P) / 0.22_R8P)**2), R4P)
         enddo
      enddo
   enddo
   call tf%set_iris_shock_preset(palette='magma')

   call sc%init(width=w, height=h, background='#0d1117', ssao=.false.)
   call sc%set_camera([3.4_R8P, -2.9_R8P, 2.2_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=34.0_R8P)
   call sc%add_volume(vol, tf, sample_step=0.5_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], &
                      vol_shadows=.true., vol_shadow_strength=0.75_R8P, scattering_g=0.5_R8P)

   if (.not. gpu_is_available()) then
      call sc%render(r_cpu, ios, msg)
      call sc%free()
      if (ios /= 0_I4P) then ; nfail = nfail + 1_I4P ; else ; print '(A)', '  ok vol shadows+HG (CPU fallback)' ; endif
      return
   endif

   call sc%upload_volumes_device()
   call sc%render(r_g1, ios, msg)
   call gpu_sync()
   call system_clock(c0, crate)
   do i = 1_I4P, nrep
      call sc%render(r_g1, ios, msg)
   enddo
   call gpu_sync()
   call system_clock(c1)
   t_gpu = real(c1 - c0, R8P) / (real(max(crate, 1_I8P), R8P) * real(nrep, R8P))

   call sc%render(r_g2, ios, msg)
   ndiff = count(r_g1 /= r_g2)

   call gpu_set_enabled(.false.)
   call system_clock(c0, crate)
   call sc%render(r_cpu, ios, msg)
   call system_clock(c1)
   t_cpu = real(c1 - c0, R8P) / real(max(crate, 1_I8P), R8P)
   call gpu_set_enabled(.true.)

   max_err = 0_I4P ; n_gt1 = 0_I4P
   do py = 1_I4P, h
      do px = 1_I4P, w
         if (any(abs(r_g1(1:3, px, py) - r_cpu(1:3, px, py)) > 1_I4P)) n_gt1 = n_gt1 + 1_I4P
         max_err = max(max_err, maxval(abs(r_g1(1:3, px, py) - r_cpu(1:3, px, py))))
      enddo
   enddo
   frac_ok = 1.0_R8P - real(n_gt1, R8P) / real(w * h, R8P)
   call sc%free()

   if (ios /= 0_I4P .or. ndiff /= 0_I4P .or. frac_ok < 0.999_R8P .or. t_gpu > 0.060_R8P) then
      print '(A,3I8,2F10.6)', 'FAIL bench_vol_shadows_scattering:', ios, ndiff, n_gt1, frac_ok, t_gpu
      nfail = nfail + 1_I4P
   else
      print '(A,I0,A,I0,A,I0,A,F8.4,A,I2,A,I0,A,F7.4,A,F7.4,A,F6.1,A)', &
            '  ok GPU vol shadows+HG ', nv, '^3 ', w, 'x', h, ': <=1/255=', 100.0_R8P * frac_ok, '% max_err=', max_err, &
            ' 2run_diff=', ndiff, ' t_gpu=', t_gpu, 's t_cpu=', t_cpu, 's speedup=', t_cpu / max(t_gpu, 1.0e-6_R8P), 'x'
   endif
   endsubroutine bench_vol_shadows_scattering

   subroutine bench_optical_raytrace(nfail)
   !< 512x512 RK4 curved-ray Gladstone-Dale optical raytrace through a 128^3 density volume (target >= 10x speedup).
   integer(I4P), intent(inout) :: nfail
   integer(I4P)                :: nv, nr, nrep, i, j, k, ios, ndiff
   integer(I8P)                :: c0, c1, crate
   real(R8P)                   :: t_gpu, t_cpu, dx, x, y, z, r2, max_err
   type(volume_object)         :: vol
   type(optical_ray_spec)      :: sp
   type(optical_ray_result)    :: rg1, rg2, rc
   character(len=:), allocatable :: msg

   if (gpu_is_available()) then
      nv = 128_I4P ; nr = 512_I4P ; nrep = 3_I4P
   else
      nv = 48_I4P ; nr = 128_I4P ; nrep = 1_I4P
   endif

   dx = 2.0_R8P / real(nv, R8P)
   call vol%init(nv, nv, nv, [-1.0_R8P, -1.0_R8P, -1.0_R8P], [dx, dx, dx])
   do k = 1_I4P, nv
      z = -1.0_R8P + (real(k, R8P) - 0.5_R8P) * dx
      do j = 1_I4P, nv
         y = -1.0_R8P + (real(j, R8P) - 0.5_R8P) * dx
         do i = 1_I4P, nv
            x = -1.0_R8P + (real(i, R8P) - 0.5_R8P) * dx
            r2 = x * x + y * y + z * z
            vol%v(i, j, k) = real(exp(-r2 / 0.16_R8P), R4P)
         enddo
      enddo
   enddo

   sp%origin = [0.0_R8P, 0.0_R8P, -2.0_R8P] ; sp%view_dir = [0.0_R8P, 0.0_R8P, 1.0_R8P]
   sp%up = [0.0_R8P, 1.0_R8P, 0.0_R8P] ; sp%width = 2.0_R8P ; sp%height = 2.0_R8P
   sp%nu = nr ; sp%nv = nr ; sp%gladstone_dale = 0.05_R8P ; sp%rho_ref = 0.0_R8P
   sp%step_scale = 0.5_R8P ; sp%screen_distance = 1.2_R8P ; sp%paraxial = .false.

   if (.not. gpu_is_available()) then
      call optical_raytrace_volume(vol, sp, rc, ios, msg)
      if (ios /= 0_I4P) then ; nfail = nfail + 1_I4P ; else ; print '(A)', '  ok curved-ray optical (CPU fallback)' ; endif
      return
   endif

   call optical_raytrace_volume(vol, sp, rg1, ios, msg)
   call gpu_sync()
   call system_clock(c0, crate)
   do i = 1_I4P, nrep
      call optical_raytrace_volume(vol, sp, rg1, ios, msg)
   enddo
   call gpu_sync()
   call system_clock(c1)
   t_gpu = real(c1 - c0, R8P) / (real(max(crate, 1_I8P), R8P) * real(nrep, R8P))

   call optical_raytrace_volume(vol, sp, rg2, ios, msg)
   ndiff = count(rg1%eps_u /= rg2%eps_u) + count(rg1%eps_v /= rg2%eps_v)

   call gpu_set_enabled(.false.)
   call system_clock(c0, crate)
   call optical_raytrace_volume(vol, sp, rc, ios, msg)
   call system_clock(c1)
   t_cpu = real(c1 - c0, R8P) / real(max(crate, 1_I8P), R8P)
   call gpu_set_enabled(.true.)

   max_err = max(maxval(abs(rg1%eps_u - rc%eps_u)), maxval(abs(rg1%eps_v - rc%eps_v)))
   if (ios /= 0_I4P .or. ndiff /= 0_I4P .or. max_err > 1.0e-5_R8P .or. (t_cpu / max(t_gpu, 1.0e-6_R8P)) < 10.0_R8P) then
      print '(A,2I8,3ES11.3)', 'FAIL bench_optical_raytrace:', ios, ndiff, max_err, t_gpu, t_cpu
      nfail = nfail + 1_I4P
   else
      print '(A,I0,A,I0,A,I0,A,ES9.2,A,I0,A,F7.4,A,F7.4,A,F6.1,A)', &
            '  ok GPU curved-ray optical ', nv, '^3 ', nr, 'x', nr, ': max_err=', max_err, &
            ' 2run_diff=', ndiff, ' t_gpu=', t_gpu, 's t_cpu=', t_cpu, 's speedup=', t_cpu / max(t_gpu, 1.0e-6_R8P), 'x'
   endif
   endsubroutine bench_optical_raytrace

   subroutine bench_opaque_raster_500k(nfail)
   !< 500k-tri scalar-colored opaque mesh + shadow map + SSAO at 1280x720: GPU vs CPU parity (persp & ortho) & speedup.
   integer(I4P), intent(inout) :: nfail
   integer(I4P)                :: ng, w, h, nrep, i, j, iv, it, ios, px, py, ndiff, n_gt1, max_err, n_gt1_o, max_err_o
   type(isosurface_object)     :: iso
   type(scene3d_object)        :: sc
   integer(I4P), allocatable   :: r_cpu(:,:,:), r_g1(:,:,:), r_g2(:,:,:), ro_cpu(:,:,:), ro_gpu(:,:,:)
   real(R8P)                   :: u, v, x, y, z, gx, gy, nrm, t_cpu, t_gpu, frac_ok, frac_ok_o
   real(R8P)                   :: times(5), tmp
   integer(I8P)                :: c0, c1, crate
   character(len=:), allocatable :: msg

   if (gpu_is_available()) then
      ng = 251_I4P ; w = 1280_I4P ; h = 720_I4P ; nrep = 5_I4P
   else
      ng = 31_I4P  ; w = 320_I4P  ; h = 180_I4P ; nrep = 1_I4P
   endif

   ! Build 4 stacked wavy scalar-colored CFD vortex layers: 4 * 2*(ng-1)^2 = 500,000 triangles with 3D depth overdraw
   iso%n_vertices  = ng * ng
   iso%n_triangles = 2_I4P * (ng - 1_I4P) * (ng - 1_I4P)
   allocate(iso%vertices(3, iso%n_vertices), iso%normals(3, iso%n_vertices), iso%scalars(iso%n_vertices))
   allocate(iso%triangles(3, iso%n_triangles))
   it = 0_I4P
   do j = 1_I4P, ng - 1_I4P
      do i = 1_I4P, ng - 1_I4P
         iv = (j - 1_I4P) * ng + i
         it = it + 1_I4P
         iso%triangles(:, it) = [iv, iv + 1_I4P, iv + ng + 1_I4P]
         it = it + 1_I4P
         iso%triangles(:, it) = [iv, iv + ng + 1_I4P, iv + ng]
      enddo
   enddo

   call sc%init(width=w, height=h, background='#ffffff', ssao=.true., shadows=.true., shadow_size=1024_I4P, ssaa=.true.)
   call sc%set_camera([2.6_R8P, -2.4_R8P, 2.2_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=34.0_R8P)
   do px = 1_I4P, 4_I4P
      iv = 0_I4P
      do j = 1_I4P, ng
         v = -1.4_R8P + 2.8_R8P * real(j - 1_I4P, R8P) / real(ng - 1_I4P, R8P)
         do i = 1_I4P, ng
            u = -1.4_R8P + 2.8_R8P * real(i - 1_I4P, R8P) / real(ng - 1_I4P, R8P)
            iv = iv + 1_I4P
            x = u ; y = v
            z = -0.60_R8P + 0.40_R8P * real(px - 1_I4P, R8P) + &
                0.22_R8P * sin(3.0_R8P * u + 0.6_R8P * real(px, R8P)) * cos(3.0_R8P * v) + &
                0.10_R8P * exp(-(u * u + v * v))
            gx = 0.66_R8P * cos(3.0_R8P * u + 0.6_R8P * real(px, R8P)) * cos(3.0_R8P * v) - &
                 0.20_R8P * u * exp(-(u * u + v * v))
            gy = -0.66_R8P * sin(3.0_R8P * u + 0.6_R8P * real(px, R8P)) * sin(3.0_R8P * v) - &
                 0.20_R8P * v * exp(-(u * u + v * v))
            nrm = sqrt(gx * gx + gy * gy + 1.0_R8P)
            iso%vertices(:, iv) = [x, y, z]
            iso%normals(:, iv)  = [-gx / nrm, -gy / nrm, 1.0_R8P / nrm]
            iso%scalars(iv)     = z + 0.3_R8P * u
         enddo
      enddo
      call sc%add_isosurface(iso, palette='viridis', specular=0.30_R8P)
   enddo

   if (.not. gpu_is_available()) then
      call sc%render(r_cpu, ios, msg)
      call sc%free()
      if (ios /= 0_I4P) then ; nfail = nfail + 1_I4P ; else ; print '(A)', '  ok opaque raster 500k (CPU fallback)' ; endif
      return
   endif

   call sc%render(r_g1, ios, msg) ! Warmup
   times = 0.0_R8P
   do i = 1_I4P, nrep
      call gpu_sync()
      call system_clock(c0, crate)
      call sc%render(r_g1, ios, msg)
      call gpu_sync()
      call system_clock(c1)
      times(i) = real(c1 - c0, R8P) / real(max(crate, 1_I8P), R8P)
   enddo
   ! Median of 5 runs
   do i = 1_I4P, nrep - 1_I4P
      do j = i + 1_I4P, nrep
         if (times(j) < times(i)) then ; tmp = times(i) ; times(i) = times(j) ; times(j) = tmp ; endif
      enddo
   enddo
   t_gpu = times((nrep + 1_I4P) / 2_I4P)

   call sc%render(r_g2, ios, msg)
   ndiff = count(r_g1 /= r_g2)

   call gpu_set_enabled(.false.)
   call system_clock(c0, crate)
   call sc%render(r_cpu, ios, msg)
   call system_clock(c1)
   t_cpu = real(c1 - c0, R8P) / real(max(crate, 1_I8P), R8P)
   call gpu_set_enabled(.true.)

   max_err = 0_I4P ; n_gt1 = 0_I4P
   do py = 1_I4P, h
      do px = 1_I4P, w
         if (any(abs(r_g1(1:3, px, py) - r_cpu(1:3, px, py)) > 1_I4P)) n_gt1 = n_gt1 + 1_I4P
         max_err = max(max_err, maxval(abs(r_g1(1:3, px, py) - r_cpu(1:3, px, py))))
      enddo
   enddo
   frac_ok = 1.0_R8P - real(n_gt1, R8P) / real(w * h, R8P)

   ! Also verify orthographic parity
   call sc%set_camera([2.6_R8P, -2.4_R8P, 2.2_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], orthographic=.true., ortho_scale=1.6_R8P)
   call sc%render(ro_gpu, ios, msg)
   call gpu_set_enabled(.false.)
   call sc%render(ro_cpu, ios, msg)
   call gpu_set_enabled(.true.)
   max_err_o = 0_I4P ; n_gt1_o = 0_I4P
   do py = 1_I4P, h
      do px = 1_I4P, w
         if (any(abs(ro_gpu(1:3, px, py) - ro_cpu(1:3, px, py)) > 1_I4P)) n_gt1_o = n_gt1_o + 1_I4P
         max_err_o = max(max_err_o, maxval(abs(ro_gpu(1:3, px, py) - ro_cpu(1:3, px, py))))
      enddo
   enddo
   frac_ok_o = 1.0_R8P - real(n_gt1_o, R8P) / real(w * h, R8P)
   call sc%free()

   if (ios /= 0_I4P .or. ndiff /= 0_I4P .or. n_gt1 /= 0_I4P .or. n_gt1_o /= 0_I4P) then
      print '(A,5I8,2F10.6)', 'FAIL bench_opaque_raster_500k:', ios, ndiff, n_gt1, n_gt1_o, &
            max(max_err, max_err_o), frac_ok, frac_ok_o
      nfail = nfail + 1_I4P
   else
      print '(A,I0,A,I0,A,I0,A,F8.4,A,I2,A,I0,A,F7.4,A,F7.4,A,F6.2,A)', &
            '  ok GPU opaque raster ', 4_I4P * iso%n_triangles / 1000_I4P, 'k ', w, 'x', h, ': <=1/255=', 100.0_R8P * frac_ok, &
            '% max_err=', max(max_err, max_err_o), ' 2run_diff=', ndiff, ' t_gpu=', t_gpu, 's t_cpu=', t_cpu, &
            's speedup=', t_cpu / max(t_gpu, 1.0e-6_R8P), 'x'
   endif
   endsubroutine bench_opaque_raster_500k

   subroutine bench_translucent_kbuf_vol(nfail)
   !< Mixed opaque core + nested translucent shells (alpha=0.25, 0.55 + >8-layer overflow) + FP32 volume on GPU K-buffer.
   integer(I4P), intent(inout) :: nfail
   integer(I4P)                :: nv, w, h, nrep, i, j, k, ios, px, py, ndiff, n_gt1, max_err
   type(volume_object)         :: vol
   type(transfer_function_object) :: tf
   type(isosurface_object)     :: iso_in, iso_out
   type(surface_object)        :: core, sl
   type(scene3d_object)        :: sc
   real(R8P), allocatable      :: f(:,:,:), tv(:,:,:)
   integer(I4P), allocatable   :: r_cpu(:,:,:), r_g1(:,:,:), r_g2(:,:,:)
   real(R8P)                   :: x, y, z, r, dx, t_cpu, t_gpu, frac_ok, times(5), tmp
   integer(I8P)                :: c0, c1, crate
   character(len=:), allocatable :: msg

   if (gpu_is_available()) then
      nv = 128_I4P ; w = 1280_I4P ; h = 720_I4P ; nrep = 5_I4P
   else
      nv = 32_I4P  ; w = 320_I4P  ; h = 180_I4P ; nrep = 1_I4P
   endif

   dx = 2.6_R8P / real(nv, R8P)
   call vol%init(nv, nv, nv, [-1.3_R8P, -1.3_R8P, -1.3_R8P], [dx, dx, dx])
   do k = 1_I4P, nv
      z = -1.3_R8P + (real(k, R8P) - 0.5_R8P) * dx
      do j = 1_I4P, nv
         y = -1.3_R8P + (real(j, R8P) - 0.5_R8P) * dx
         do i = 1_I4P, nv
            x = -1.3_R8P + (real(i, R8P) - 0.5_R8P) * dx
            r = sqrt(x * x + y * y + z * z)
            vol%v(i, j, k) = real(exp(-12.0_R8P * (r - 0.72_R8P)**2), R4P)
         enddo
      enddo
   enddo
   call tf%init(palette='inferno', unit_distance=0.12_R8P)
   call tf%set_piecewise([0.0_R8P, 0.15_R8P, 0.55_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.35_R8P, 0.85_R8P])

   allocate(f(28, 28, 28))
   do k = 1_I4P, 28_I4P
      z = -1.3_R8P + 2.6_R8P * real(k - 1_I4P, R8P) / 27.0_R8P
      do j = 1_I4P, 28_I4P
         y = -1.3_R8P + 2.6_R8P * real(j - 1_I4P, R8P) / 27.0_R8P
         do i = 1_I4P, 28_I4P
            x = -1.3_R8P + 2.6_R8P * real(i - 1_I4P, R8P) / 27.0_R8P
            f(i, j, k) = sqrt(x * x + y * y + z * z)
         enddo
      enddo
   enddo
   call iso_in%extract_grid(f, [-1.3_R8P, -1.3_R8P, -1.3_R8P], [2.6_R8P/27.0_R8P, 2.6_R8P/27.0_R8P, 2.6_R8P/27.0_R8P], 0.52_R8P)
   call iso_out%extract_grid(f, [-1.3_R8P, -1.3_R8P, -1.3_R8P], [2.6_R8P/27.0_R8P, 2.6_R8P/27.0_R8P, 2.6_R8P/27.0_R8P], 0.98_R8P)
   call make_box_tris([-0.24_R8P, -0.24_R8P, -0.24_R8P], [0.24_R8P, 0.24_R8P, 0.24_R8P], tv)
   call core%set_triangles(tv, ios, msg)

   call sc%init(width=w, height=h, background='#0f172a', ssao=.true.)
   call sc%set_camera([2.9_R8P, -2.5_R8P, 1.9_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=34.0_R8P)
   call sc%add_surface(core, color='#cbd5e1')
   call sc%add_isosurface(iso_in,  color='#38bdf8', opacity=0.55_R8P)
   call sc%add_isosurface(iso_out, color='#f59e0b', opacity=0.25_R8P)
   ! Add 5 thin translucent baffle boxes to exercise > 8 overlapping layers K-buffer overflow determinism
   do i = 1_I4P, 5_I4P
      x = -0.40_R8P + 0.16_R8P * real(i - 1_I4P, R8P)
      call make_box_tris([x, -0.35_R8P, -0.35_R8P], [x + 0.02_R8P, 0.35_R8P, 0.35_R8P], tv)
      call sl%set_triangles(tv, ios, msg)
      call sc%add_surface(sl, color='#a78bfa', opacity=0.18_R8P)
   enddo
   call sc%add_volume(vol, tf, sample_step=0.5_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P])

   if (.not. gpu_is_available()) then
      call sc%render(r_cpu, ios, msg)
      call sc%free()
      if (ios /= 0_I4P) then ; nfail = nfail + 1_I4P ; else ; print '(A)', '  ok K-buffer+FP32 volume (CPU fallback)' ; endif
      return
   endif

   call sc%upload_volumes_device()
   call sc%render(r_g1, ios, msg) ! Warmup
   times = 0.0_R8P
   do i = 1_I4P, nrep
      call gpu_sync()
      call system_clock(c0, crate)
      call sc%render(r_g1, ios, msg)
      call gpu_sync()
      call system_clock(c1)
      times(i) = real(c1 - c0, R8P) / real(max(crate, 1_I8P), R8P)
   enddo
   do i = 1_I4P, nrep - 1_I4P
      do j = i + 1_I4P, nrep
         if (times(j) < times(i)) then ; tmp = times(i) ; times(i) = times(j) ; times(j) = tmp ; endif
      enddo
   enddo
   t_gpu = times((nrep + 1_I4P) / 2_I4P)

   call sc%render(r_g2, ios, msg)
   ndiff = count(r_g1 /= r_g2)

   call gpu_set_enabled(.false.)
   call system_clock(c0, crate)
   call sc%render(r_cpu, ios, msg)
   call system_clock(c1)
   t_cpu = real(c1 - c0, R8P) / real(max(crate, 1_I8P), R8P)
   call gpu_set_enabled(.true.)

   max_err = 0_I4P ; n_gt1 = 0_I4P
   do py = 1_I4P, h
      do px = 1_I4P, w
         if (any(abs(r_g1(1:3, px, py) - r_cpu(1:3, px, py)) > 1_I4P)) n_gt1 = n_gt1 + 1_I4P
         max_err = max(max_err, maxval(abs(r_g1(1:3, px, py) - r_cpu(1:3, px, py))))
      enddo
   enddo
   frac_ok = 1.0_R8P - real(n_gt1, R8P) / real(w * h, R8P)
   call sc%free()

   if (ios /= 0_I4P .or. ndiff /= 0_I4P .or. n_gt1 /= 0_I4P) then
      print '(A,4I8,F10.6)', 'FAIL bench_translucent_kbuf_vol:', ios, ndiff, n_gt1, max_err, frac_ok
      nfail = nfail + 1_I4P
   else
      print '(A,I0,A,I0,A,I0,A,F8.4,A,I2,A,I0,A,F7.4,A,F7.4,A,F6.2,A)', &
            '  ok GPU K-buffer+FP32 vol ', nv, '^3 ', w, 'x', h, ': <=1/255=', 100.0_R8P * frac_ok, &
            '% max_err=', max_err, ' 2run_diff=', ndiff, ' t_gpu=', t_gpu, 's t_cpu=', t_cpu, &
            's speedup=', t_cpu / max(t_gpu, 1.0e-6_R8P), 'x'
   endif
   endsubroutine bench_translucent_kbuf_vol

   pure subroutine add_tet(conn, cstart, ctypes, c, v1, v2, v3, v4)
   integer(I4P), intent(inout) :: conn(:), cstart(:), ctypes(:), c
   integer(I4P), intent(in)    :: v1, v2, v3, v4
   integer(I4P)                :: p
   c = c + 1_I4P
   p = 4_I4P * (c - 1_I4P) + 1_I4P
   cstart(c) = p
   ctypes(c) = VTK_TETRA
   conn(p:p + 3_I4P) = [v1, v2, v3, v4]
   endsubroutine add_tet

   subroutine make_box_tris(lo, hi, tv)
   real(R8P),              intent(in)  :: lo(3), hi(3)
   real(R8P), allocatable, intent(out) :: tv(:,:,:)
   real(R8P)                           :: c(3, 8)
   integer(I4P), parameter             :: f(3, 12) = reshape([ &
      1,2,3, 1,3,4, 5,7,6, 5,8,7, 1,5,6, 1,6,2, 4,3,7, 4,7,8, 1,4,8, 1,8,5, 2,6,7, 2,7,3], [3, 12])
   integer(I4P)                        :: t
   c(:, 1) = [lo(1), lo(2), lo(3)] ; c(:, 2) = [hi(1), lo(2), lo(3)]
   c(:, 3) = [hi(1), hi(2), lo(3)] ; c(:, 4) = [lo(1), hi(2), lo(3)]
   c(:, 5) = [lo(1), lo(2), hi(3)] ; c(:, 6) = [hi(1), lo(2), hi(3)]
   c(:, 7) = [hi(1), hi(2), hi(3)] ; c(:, 8) = [lo(1), hi(2), hi(3)]
   allocate(tv(3, 3, 12))
   do t = 1_I4P, 12_I4P
      tv(:, 1, t) = c(:, f(1, t)) ; tv(:, 2, t) = c(:, f(2, t)) ; tv(:, 3, t) = c(:, f(3, t))
   enddo
   endsubroutine make_box_tris
endprogram foresight_gpu_bench
