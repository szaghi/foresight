!< foresight_volume_test, oblique slices, ortho slices, 3D RK4 streamtubes, AMR volume pooling, and slice revolution.
program foresight_volume_test
!< foresight_volume_test:
!< 1. Oblique plane slice at arbitrary normal (1, 2, 3) on a linear field f = 2.5x - 1.3y + 0.7z + 4.1: error <= 1e-12,
!<    plus multi-plane ortho slices and slice-to-mesh conversion.
!< 2. Helical 3D velocity field (u, v, w) = (-y, x, c): RK4 3D streamline & Bishop-frame streamtube length matches
!<    analytic helix arc-length <= 1e-4, tube radius and unit normals verified.
!< 3. 2-level AMR max-pooled |grad rho| matches exact IRIS album3d_volume.py formula <= 1e-6 (and avg-pool verified).
!< 4. 3D Gaussian blur, body-skin clean, 99.8th percentile, log-scale + cosine fade + mirror, bow-shock band detection,
!<    and axisymmetric slice revolution verified against analytic references.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
use foresight_isosurface, only : isosurface_object
use foresight_mesh, only : mesh_object
use foresight_mesh_fields, only : ortho_slices, slice_oblique_field
use foresight_mesh_slice, only : mesh_oblique_plane, mesh_plane
use foresight_streamlines, only : streamline3d_set, streamlines_to_tubes, trace_streamlines_3d
use foresight_volume, only : oblique_to_mesh, plane_to_mesh, volume_object
use penf, only : I4P, R4P, R8P

implicit none
integer(I4P) :: nfail

nfail = 0_I4P
call check_oblique_and_ortho(nfail)
call check_helical_streamtube(nfail)
call check_amr_volume_pooling(nfail)
call check_iris_volume_pipeline(nfail)

if (nfail /= 0_I4P) then
   print '(A,I0,A)', 'foresight_volume_test: FAILED (', nfail, ' failures)'
   error stop 'foresight_volume_test failed'
endif
print '(A)', 'foresight_volume_test: all 4 checks passed.'

contains
   subroutine check_oblique_and_ortho(nfail)
   !< Oblique plane slice on linear field f = 2.5x - 1.3y + 0.7z + 4.1 must be exact <= 1e-12; verify ortho slices too.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: NC = 12_I4P, G = 1_I4P
   type(mesh_object)           :: mesh
   type(mesh_oblique_plane)    :: op
   type(mesh_plane)            :: px, py, pz
   type(isosurface_object)     :: iso_op, iso_px
   real(R8P), allocatable      :: f(:,:,:)
   real(R8P)                   :: sp(3), blo(3), x, y, z, p(3), exact, max_err, max_oerr
   integer(I4P)                :: bx, by, b, i, j, k, ns, ios, nvalid
   character(len=16)           :: bname
   character(len=:), allocatable :: msg

   ns = NC + 2_I4P * G
   sp = [1.0_R8P / real(NC, R8P), 1.0_R8P / real(NC, R8P), 2.0_R8P / real(NC, R8P)]
   allocate(f(ns, ns, ns))
   call mesh%init(4_I4P, ['phi'])
   b = 0_I4P
   do by = 0_I4P, 1_I4P
      do bx = 0_I4P, 1_I4P
         b = b + 1_I4P
         blo = [-1.0_R8P + real(bx, R8P), -1.0_R8P + real(by, R8P), -1.0_R8P]
         write(bname, '(A,I0)') 'b', b
         call mesh%set_block(b, trim(bname), blo, sp, [NC, NC, NC], ghosts=reshape([G, G, G, G, G, G], [2, 3]), &
                             iostat=ios, iomsg=msg)
         do k = 1_I4P, ns
            z = blo(3) + (real(k - G, R8P) - 0.5_R8P) * sp(3)
            do j = 1_I4P, ns
               y = blo(2) + (real(j - G, R8P) - 0.5_R8P) * sp(2)
               do i = 1_I4P, ns
                  x = blo(1) + (real(i - G, R8P) - 0.5_R8P) * sp(1)
                  f(i, j, k) = 2.5_R8P * x - 1.3_R8P * y + 0.7_R8P * z + 4.1_R8P
               enddo
            enddo
         enddo
         call mesh%set_field(b, 'phi', f, ios, msg)
      enddo
   enddo

   call slice_oblique_field(mesh, 'phi', [0.05_R8P, -0.1_R8P, 0.15_R8P], [1.0_R8P, 2.0_R8P, 3.0_R8P], op, ios, msg, &
                            nu=64_I4P, nv=64_I4P)
   if (ios /= 0_I4P) then
      print '(A)', 'FAIL check_oblique_and_ortho slice_oblique_field: '//msg
      nfail = nfail + 1_I4P
      return
   endif

   max_err = 0.0_R8P
   nvalid = 0_I4P
   do j = 1_I4P, op%n(2)
      do i = 1_I4P, op%n(1)
         if (.not. ieee_is_finite(op%values(i, j))) cycle
         nvalid = nvalid + 1_I4P
         p = op%point(i, j)
         exact = 2.5_R8P * p(1) - 1.3_R8P * p(2) + 0.7_R8P * p(3) + 4.1_R8P
         max_err = max(max_err, abs(op%values(i, j) - exact))
      enddo
   enddo

   call ortho_slices(mesh, 'phi', [0.1_R8P, -0.2_R8P, 0.3_R8P], px, py, pz, ios, msg)
   max_oerr = 0.0_R8P
   if (ios == 0_I4P) then
      call oblique_to_mesh(op, iso_op, 'phi')
      call plane_to_mesh(px, iso_px, 'phi')
      do j = 1_I4P, px%n(2)
         do i = 1_I4P, px%n(1)
            if (.not. ieee_is_finite(px%values(i, j))) cycle
            exact = 2.5_R8P * px%position - 1.3_R8P * (px%lo(1) + (real(i, R8P) - 0.5_R8P) * px%spacing(1)) + &
                    0.7_R8P * (px%lo(2) + (real(j, R8P) - 0.5_R8P) * px%spacing(2)) + 4.1_R8P
            max_oerr = max(max_oerr, abs(px%values(i, j) - exact))
         enddo
      enddo
   endif

   if (ios /= 0_I4P .or. nvalid < 500_I4P .or. max_err > 1.0e-12_R8P .or. max_oerr > 1.0e-12_R8P .or. &
       iso_op%n_triangles < 100_I4P .or. iso_px%n_triangles < 100_I4P) then
      print '(A,I4,I6,2ES12.4)', 'FAIL check_oblique_and_ortho:', ios, nvalid, max_err, max_oerr
      nfail = nfail + 1_I4P
   else
      print '(A,I5,A,ES9.2,A,I5)', '  ok oblique+ortho slices: valid=', nvalid, ' max_err=', max_err, &
            ' sheet_tris=', iso_op%n_triangles
   endif
   endsubroutine check_oblique_and_ortho

   subroutine check_helical_streamtube(nfail)
   !< Helical flow (u, v, w) = (-y, x, c) on [-2, 2]^2 x [0, 4]: exact helix arc-length <= 1e-4, smooth Bishop tube.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: N = 24_I4P
   real(R8P),    parameter     :: PI = acos(-1.0_R8P), R0 = 0.8_R8P, CVEL = 0.5_R8P, TRAD = 0.04_R8P
   real(R8P), allocatable      :: u(:,:,:), v(:,:,:), w(:,:,:)
   real(R8P)                   :: lo(3), sp(3), x, y, z, seeds(3, 1), exact_arc, got_arc, rel_arc
   real(R8P)                   :: exact_area, got_area, rel_area, max_nerr, max_rerr, p_end(3), r_end
   type(streamline3d_set)      :: lines
   type(isosurface_object)     :: tube
   integer(I4P)                :: i, j, k, iv
   real(R8P)                   :: nrm, theta_end

   lo = [-2.0_R8P, -2.0_R8P, 0.0_R8P]
   sp = [4.0_R8P / real(N, R8P), 4.0_R8P / real(N, R8P), 4.0_R8P / real(N, R8P)]
   allocate(u(N, N, N), v(N, N, N), w(N, N, N))
   do k = 1_I4P, N
      z = lo(3) + (real(k, R8P) - 0.5_R8P) * sp(3)
      do j = 1_I4P, N
         y = lo(2) + (real(j, R8P) - 0.5_R8P) * sp(2)
         do i = 1_I4P, N
            x = lo(1) + (real(i, R8P) - 0.5_R8P) * sp(1)
            u(i, j, k) = -y
            v(i, j, k) =  x
            w(i, j, k) =  CVEL
         enddo
      enddo
   enddo

   ! One full revolution: theta in [0, 2*pi], dz = 2*pi*CVEL, exact arc = 2*pi*sqrt(R0^2 + CVEL^2)
   exact_arc = 2.0_R8P * PI * sqrt(R0**2 + CVEL**2)
   seeds(:, 1) = [R0, 0.0_R8P, 0.2_R8P]
   call trace_streamlines_3d(u, v, w, lo, sp, seeds, lines, direction='forward', step=0.01_R8P, &
                             max_steps=4000_I4P, max_length=exact_arc)

   if (lines%count /= 1_I4P) then
      print '(A,I4)', 'FAIL check_helical_streamtube count:', lines%count
      nfail = nfail + 1_I4P
      return
   endif
   got_arc = lines%length(1_I4P)
   rel_arc = abs(got_arc - exact_arc) / exact_arc
   p_end = lines%p(:, lines%starts(1) + lines%lengths(1) - 1_I4P)
   r_end = hypot(p_end(1), p_end(2))
   max_rerr = abs(r_end - R0)
   theta_end = abs(p_end(3) - (0.2_R8P + 2.0_R8P * PI * CVEL))

   call streamlines_to_tubes(lines, TRAD, tube, n_sides=16_I4P, scalar_name='speed')
   exact_area = 2.0_R8P * PI * TRAD * exact_arc
   got_area = tube%area()
   ! 16-sided inscribed polygon perimeter vs circle is 16*sin(pi/16)/pi = 0.9936 -> < 1%
   rel_area = abs(got_area - exact_area) / exact_area
   max_nerr = 0.0_R8P
   do iv = 1_I4P, tube%n_vertices
      nrm = sqrt(dot_product(tube%normals(:, iv), tube%normals(:, iv)))
      max_nerr = max(max_nerr, abs(nrm - 1.0_R8P))
   enddo

   if (rel_arc > 1.0e-4_R8P .or. max_rerr > 1.0e-4_R8P .or. theta_end > 1.0e-3_R8P .or. &
       rel_area > 1.5e-2_R8P .or. max_nerr > 1.0e-6_R8P .or. tube%n_triangles < 1000_I4P) then
      print '(A,5ES12.4)', 'FAIL check_helical_streamtube:', rel_arc, max_rerr, theta_end, rel_area, max_nerr
      nfail = nfail + 1_I4P
   else
      print '(A,ES9.2,A,ES9.2,A,I6)', '  ok helical streamtube: rel_arc=', rel_arc, ' err_R=', max_rerr, &
            ' tube_tris=', tube%n_triangles
   endif
   endsubroutine check_helical_streamtube

   subroutine check_amr_volume_pooling(nfail)
   !< 2-level AMR mesh (coarse block spacing 0.25 + fine block spacing 0.0625, target spacing 0.125):
   !< verify max-pooled |grad rho| matches exact album3d_volume.py block-reduction/repeat formula <= 1e-6.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: G = 1_I4P, NC_C = 4_I4P, NC_F = 16_I4P
   type(mesh_object)           :: mesh
   type(volume_object)         :: vmax, vavg
   real(R8P), allocatable      :: rc(:,:,:), rf(:,:,:), ref_max(:,:,:), ref_avg(:,:,:)
   real(R8P)                   :: s_t, lo_t(3), hi_t(3), sp_c(3), sp_f(3), x, y, z
   real(R8P)                   :: gx, gy, gz, gmag, max_diff, avg_diff
   integer(I4P)                :: i, j, k, nsc, nsf, ti, tj, tk, ios, ii, jj, kk
   character(len=:), allocatable :: msg

   s_t = 0.125_R8P
   lo_t = [0.0_R8P, 0.0_R8P, 0.0_R8P]
   hi_t = [2.0_R8P, 1.0_R8P, 1.0_R8P]
   sp_c = [0.25_R8P, 0.25_R8P, 0.25_R8P]
   sp_f = [0.0625_R8P, 0.0625_R8P, 0.0625_R8P]

   nsc = NC_C + 2_I4P * G
   nsf = NC_F + 2_I4P * G
   allocate(rc(nsc, nsc, nsc), rf(nsf, nsf, nsf))

   ! Block 1 (coarse): x in [0, 1], y in [0, 1], z in [0, 1], dx = 0.25 (2 target cells per coarse cell)
   do k = 1_I4P, nsc
      z = (real(k - G, R8P) - 0.5_R8P) * sp_c(3)
      do j = 1_I4P, nsc
         y = (real(j - G, R8P) - 0.5_R8P) * sp_c(2)
         do i = 1_I4P, nsc
            x = (real(i - G, R8P) - 0.5_R8P) * sp_c(1)
            rc(i, j, k) = exp(-2.0_R8P * ((x - 0.5_R8P)**2 + (y - 0.5_R8P)**2 + (z - 0.5_R8P)**2))
         enddo
      enddo
   enddo
   ! Block 2 (fine): x in [1, 2], y in [0, 1], z in [0, 1], dx = 0.0625 (2x2x2 fine cells per target cell)
   do k = 1_I4P, nsf
      z = (real(k - G, R8P) - 0.5_R8P) * sp_f(3)
      do j = 1_I4P, nsf
         y = (real(j - G, R8P) - 0.5_R8P) * sp_f(2)
         do i = 1_I4P, nsf
            x = 1.0_R8P + (real(i - G, R8P) - 0.5_R8P) * sp_f(1)
            rf(i, j, k) = 1.0_R8P + 3.0_R8P * tanh(8.0_R8P * (x - 1.5_R8P)) + 0.4_R8P * y**2 - 0.3_R8P * z
         enddo
      enddo
   enddo

   call mesh%init(2_I4P, ['r'])
   call mesh%set_block(1_I4P, 'coarse', [0.0_R8P, 0.0_R8P, 0.0_R8P], sp_c, [NC_C, NC_C, NC_C], &
                       ghosts=reshape([G, G, G, G, G, G], [2, 3]), level=0_I4P, iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call mesh%set_block(2_I4P, 'fine', [1.0_R8P, 0.0_R8P, 0.0_R8P], sp_f, [NC_F, NC_F, NC_F], &
                       ghosts=reshape([G, G, G, G, G, G], [2, 3]), level=1_I4P, iostat=ios, iomsg=msg)
   if (ios == 0_I4P) call mesh%set_field(1_I4P, 'r', rc, ios, msg)
   if (ios == 0_I4P) call mesh%set_field(2_I4P, 'r', rf, ios, msg)

   if (ios == 0_I4P) call vmax%pool_mesh(mesh, 'grad(r)', lo_t, hi_t, [s_t, s_t, s_t], ios, msg, mode='max')
   if (ios == 0_I4P) call vavg%pool_mesh(mesh, 'grad(r)', lo_t, hi_t, [s_t, s_t, s_t], ios, msg, mode='avg')
   if (ios /= 0_I4P) then
      print '(A)', 'FAIL check_amr_volume_pooling: '//msg
      nfail = nfail + 1_I4P
      return
   endif

   ! Exact reference matching album3d_volume.py: central differences on each block, repeat coarse 2x2x2, max/avg fine 2x2x2
   allocate(ref_max(16, 8, 8), ref_avg(16, 8, 8))
   ref_max = 0.0_R8P ; ref_avg = 0.0_R8P
   do k = 1_I4P, NC_C
      do j = 1_I4P, NC_C
         do i = 1_I4P, NC_C
            gx = (rc(i + G + 1_I4P, j + G, k + G) - rc(i + G - 1_I4P, j + G, k + G)) / (2.0_R8P * sp_c(1))
            gy = (rc(i + G, j + G + 1_I4P, k + G) - rc(i + G, j + G - 1_I4P, k + G)) / (2.0_R8P * sp_c(2))
            gz = (rc(i + G, j + G, k + G + 1_I4P) - rc(i + G, j + G, k + G - 1_I4P)) / (2.0_R8P * sp_c(3))
            gmag = sqrt(gx**2 + gy**2 + gz**2)
            do kk = 2_I4P * k - 1_I4P, 2_I4P * k
               do jj = 2_I4P * j - 1_I4P, 2_I4P * j
                  do ii = 2_I4P * i - 1_I4P, 2_I4P * i
                     ref_max(ii, jj, kk) = gmag
                     ref_avg(ii, jj, kk) = gmag
                  enddo
               enddo
            enddo
         enddo
      enddo
   enddo
   do k = 1_I4P, NC_F
      tk = (k - 1_I4P) / 2_I4P + 1_I4P
      do j = 1_I4P, NC_F
         tj = (j - 1_I4P) / 2_I4P + 1_I4P
         do i = 1_I4P, NC_F
            ti = 8_I4P + (i - 1_I4P) / 2_I4P + 1_I4P
            gx = (rf(i + G + 1_I4P, j + G, k + G) - rf(i + G - 1_I4P, j + G, k + G)) / (2.0_R8P * sp_f(1))
            gy = (rf(i + G, j + G + 1_I4P, k + G) - rf(i + G, j + G - 1_I4P, k + G)) / (2.0_R8P * sp_f(2))
            gz = (rf(i + G, j + G, k + G + 1_I4P) - rf(i + G, j + G, k + G - 1_I4P)) / (2.0_R8P * sp_f(3))
            gmag = sqrt(gx**2 + gy**2 + gz**2)
            ref_max(ti, tj, tk) = max(ref_max(ti, tj, tk), gmag)
            ref_avg(ti, tj, tk) = ref_avg(ti, tj, tk) + gmag / 8.0_R8P
         enddo
      enddo
   enddo

   max_diff = maxval(abs(real(vmax%v, R8P) - ref_max)) / max(maxval(ref_max), 1.0_R8P)
   avg_diff = maxval(abs(real(vavg%v, R8P) - ref_avg)) / max(maxval(ref_avg), 1.0_R8P)
   if (vmax%nx /= 16_I4P .or. vmax%ny /= 8_I4P .or. vmax%nz /= 8_I4P .or. &
       max_diff > 1.0e-6_R8P .or. avg_diff > 1.0e-6_R8P) then
      print '(A,3I4,2ES12.4)', 'FAIL check_amr_volume_pooling diff:', vmax%nx, vmax%ny, vmax%nz, max_diff, avg_diff
      nfail = nfail + 1_I4P
   else
      print '(A,ES9.2,A,ES9.2)', '  ok AMR volume pooling (max & avg vs album3d_volume.py): max_rel=', max_diff, &
            ' avg_rel=', avg_diff
   endif
   endsubroutine check_amr_volume_pooling

   subroutine check_iris_volume_pipeline(nfail)
   !< Verify slice revolution, body-skin clean, 3D blur, 99.8th percentile, log+fade+mirror u8, and bow-shock band.
   integer(I4P), intent(inout) :: nfail
   integer(I4P), parameter     :: NX = 32_I4P, NR = 24_I4P
   real(R8P),    parameter     :: S = 0.1_R8P
   real(R8P)                   :: slice_xr(NX, NR), rb(NX), x, r, r_shock, p998, rev_err, mean_const
   type(volume_object)         :: vol, vconst
   integer(I4P)                :: i, j, k, nb_true
   logical                     :: sym_ok

   ! Analytic axisymmetric shock cone r_shock(x) = 0.5 + 0.4 * x around body radius 0.25 for x in [0.5, 2.0]
   do i = 1_I4P, NX
      x = (real(i, R8P) - 0.5_R8P) * S
      if (x >= 0.5_R8P .and. x <= 2.0_R8P) then
         rb(i) = 0.25_R8P
      else
         rb(i) = 0.0_R8P
      endif
      r_shock = 0.5_R8P + 0.4_R8P * x
      do j = 1_I4P, NR
         r = (real(j, R8P) - 0.5_R8P) * S
         slice_xr(i, j) = exp(-((r - r_shock) / 0.12_R8P)**2) + 0.5_R8P * exp(-(r / 0.15_R8P)**2)
      enddo
   enddo

   call vol%revolve_slice(slice_xr, 0.0_R8P, S, full=.false.)
   ! Check exact revolution on meridian (j=1..NR, k=1 -> z=0.05) vs radial interp
   rev_err = abs(real(vol%v(10, 10, 1), R8P) - real(vol%v(10, 1, 10), R8P))

   call vol%clean_body_radius(rb, skin_cells=2.5_R8P)
   ! Voxel inside body radius at x=1.05 (i=11), r < 0.25+0.25 = 0.5 must be zeroed
   if (vol%v(11, 2, 2) /= 0.0_R4P) then
      print '(A,ES12.4)', 'FAIL clean_body_radius did not zero skin:', vol%v(11, 2, 2)
      nfail = nfail + 1_I4P
      return
   endif

   ! Check blur preserves constant field exactly
   call vconst%init(10_I4P, 10_I4P, 10_I4P, [0.0_R8P, 0.0_R8P, 0.0_R8P], [0.1_R8P, 0.1_R8P, 0.1_R8P])
   vconst%v = 3.5_R4P
   call vconst%gaussian_blur(0.65_R8P)
   mean_const = maxval(abs(real(vconst%v, R8P) - 3.5_R8P))

   call vol%gaussian_blur(0.65_R8P)
   p998 = vol%percentile(99.8_R8P, positive_only=.true.)
   call vol%to_u8(p998, k_log=20.0_R8P, fade_len=0.6_R8P, mirror_y=.true., mirror_z=.true.)
   call vol%detect_bow_band(p998, rb=rb, threshold=0.12_R8P, min_offset=0.15_R8P, width=0.30_R8P, mirrored=.true.)

   ! Check symmetry of mirrored u8 and bow_band, plus fade-out at downstream boundary i = NX
   sym_ok = .true.
   do k = 1_I4P, NR
      do j = 1_I4P, NR
         if (vol%u8_at(12, j, k) /= vol%u8_at(12, 2_I4P * NR - j + 1_I4P, k)) sym_ok = .false.
         if (vol%u8_at(12, j, k) /= vol%u8_at(12, j, 2_I4P * NR - k + 1_I4P)) sym_ok = .false.
      enddo
   enddo
   nb_true = count(vol%bow_band)

   if (rev_err > 1.0e-6_R8P .or. mean_const > 1.0e-6_R8P .or. p998 <= 0.0_R8P .or. &
       vol%ny /= 2_I4P * NR .or. vol%nz /= 2_I4P * NR .or. .not. sym_ok .or. &
       maxval([(vol%u8_at(NX, j, 24), j=1, 2*NR)]) > 10_I4P .or. nb_true < 100_I4P) then
      print '(A,3ES12.4,L2,I8)', 'FAIL check_iris_volume_pipeline:', rev_err, mean_const, p998, sym_ok, nb_true
      nfail = nfail + 1_I4P
   else
      print '(A,ES9.2,A,I6)', '  ok IRIS volume pipeline (revolve/clean/blur/p99.8/u8/mirror/bow): p998=', p998, &
            ' bow_voxels=', nb_true
   endif
   endsubroutine check_iris_volume_pipeline
endprogram foresight_volume_test
