!< Tests for foresight_unstructured: VTK cell types, point location, linear interpolation, BVH parity, and tet decomposition.
program foresight_unstructured_test
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use foresight, only : I4P, I8P, R8P, VTK_HEXAHEDRON, VTK_PYRAMID, VTK_QUAD, VTK_TETRA, VTK_TRIANGLE, VTK_WEDGE, &
                      cell_to_point, eval_unstructured_field, is_unstructured_vtk, is_vtk_file, isosurface_object, &
                      line_unstructured, mesh_line, mesh_oblique_plane, mesh_plane, nodal_gradient, &
                      read_vtk_unstructured, run_scene_dsl, scene3d_object, script_object, slice_oblique_unstructured, &
                      slice_unstructured, streamline3d_set, streamline_set, streamlines_to_tubes, &
                      trace_unstructured_streamlines, trace_unstructured_streamlines_3d, unstructured_mesh_object, &
                      write_pvd, write_pvtu_unstructured, write_vtk_unstructured, write_vtk_unstructured_series
use vtk_fortran_hdf5, only : is_hdf5_enabled

implicit none
integer(I4P) :: failed

failed = 0_I4P
call test_2d_mixed_cells(failed)
call test_3d_all_cell_types(failed)
call test_bvh_vs_bruteforce_1000(failed)
call test_tet_decomposition_conformity(failed)
call test_metadata_and_validation(failed)
call test_vtk_unstructured_io_roundtrip(failed)
call test_unstructured_ops_mms_and_tg(failed)
call test_unstructured_3d_streamlines_and_hooks(failed)

if (failed > 0_I4P) then
   write(error_unit, '(A,I0,A)') 'foresight_unstructured_test: ', failed, ' failure(s)'
   error stop 1
endif
write(output_unit, '(A)') 'foresight_unstructured_test: all checks passed'

contains
   pure function linear_field(p) result(val)
   real(R8P), intent(in) :: p(3)
   real(R8P)             :: val

   val = 1.5_R8P * p(1) - 2.25_R8P * p(2) + 3.125_R8P * p(3) + 4.0_R8P
   endfunction linear_field

   pure function vid3(ix, iy, iz, nx, ny) result(id)
   integer(I4P), intent(in) :: ix, iy, iz, nx, ny
   integer(I4P)             :: id

   id = 1_I4P + ix + (nx + 1_I4P) * (iy + (ny + 1_I4P) * iz)
   endfunction vid3

   function lcg_unit(st) result(u)
   integer(I4P), intent(inout) :: st
   real(R8P)                   :: u
   integer(I8P)                :: tmp

   tmp = mod(1103515245_I8P * int(st, I8P) + 12345_I8P, 2147483648_I8P)
   st = int(tmp, I4P)
   u = real(tmp, R8P) / 2147483648.0_R8P
   endfunction lcg_unit

   pure function cross(a, b) result(c)
   real(R8P), intent(in) :: a(3), b(3)
   real(R8P)             :: c(3)

   c = [a(2)*b(3) - a(3)*b(2), a(3)*b(1) - a(1)*b(3), a(1)*b(2) - a(2)*b(1)]
   endfunction cross

   subroutine assert_true(cond, label, nfail)
   logical,          intent(in)    :: cond
   character(len=*), intent(in)    :: label
   integer(I4P),     intent(inout) :: nfail

   if (.not. cond) then
      write(error_unit, '(A)') 'FAIL: '//label
      nfail = nfail + 1_I4P
   endif
   endsubroutine assert_true

   subroutine test_2d_mixed_cells(nfail)
   !< Test 2D unstructured mesh mixing VTK_QUAD (skewed) and VTK_TRIANGLE cells.
   integer(I4P), intent(inout)    :: nfail
   type(unstructured_mesh_object) :: um
   real(R8P)                      :: xyz(3, 6), pf(6), cf(3), p(3), val, exact, max_err, area_sum
   integer(I4P)                   :: conn(10), cstart(4), ctypes(3), i, ios, cell, nw
   real(R8P)                      :: w(8)
   logical                        :: found
   character(len=:), allocatable  :: msg

   ! Domain [0, 2] x [0, 1] split into 1 skewed quad (x in [0, 1.1]/[0, 0.9]) + 2 triangles
   xyz(:, 1) = [0.0_R8P, 0.0_R8P, 0.0_R8P]
   xyz(:, 2) = [1.1_R8P, 0.0_R8P, 0.0_R8P]
   xyz(:, 3) = [0.9_R8P, 1.0_R8P, 0.0_R8P]
   xyz(:, 4) = [0.0_R8P, 1.0_R8P, 0.0_R8P]
   xyz(:, 5) = [2.0_R8P, 0.0_R8P, 0.0_R8P]
   xyz(:, 6) = [2.0_R8P, 1.0_R8P, 0.0_R8P]

   conn   = [1_I4P, 2_I4P, 3_I4P, 4_I4P,  2_I4P, 5_I4P, 6_I4P,  2_I4P, 6_I4P, 3_I4P]
   cstart = [1_I4P, 5_I4P, 8_I4P, 11_I4P]
   ctypes = [VTK_QUAD, VTK_TRIANGLE, VTK_TRIANGLE]

   call um%init(xyz, conn, cstart, ctypes, iostat=ios, iomsg=msg)
   call assert_true(ios == 0_I4P, '2d mixed init', nfail)
   call assert_true(um%is_2d, '2d mixed is_2d flag', nfail)

   area_sum = um%cell_measure(1_I4P) + um%cell_measure(2_I4P) + um%cell_measure(3_I4P)
   call assert_true(abs(area_sum - 2.0_R8P) <= 1.0e-13_R8P, '2d mixed total area == 2.0', nfail)

   do i = 1_I4P, 6_I4P
      pf(i) = linear_field(xyz(:, i))
   enddo
   cf = [10.0_R8P, 20.0_R8P, 30.0_R8P]
   call um%set_point_field('f', pf, iostat=ios, iomsg=msg)
   call assert_true(ios == 0_I4P, '2d set_point_field', nfail)
   call um%set_cell_field('cid', cf, iostat=ios, iomsg=msg)
   call assert_true(ios == 0_I4P, '2d set_cell_field', nfail)

   max_err = 0.0_R8P
   do i = 1_I4P, 25_I4P
      p = [0.05_R8P + 1.9_R8P * real(mod(i * 7_I4P, 25_I4P), R8P) / 25.0_R8P, &
           0.05_R8P + 0.9_R8P * real(i - 1_I4P, R8P) / 24.0_R8P, 0.0_R8P]
      call um%eval_field('f', p, val, found)
      call assert_true(found, '2d interior point found', nfail)
      exact = linear_field(p)
      max_err = max(max_err, abs(val - exact))
   enddo
   call assert_true(max_err <= 1.0e-12_R8P, '2d tri+quad linear interpolation <= 1e-12', nfail)

   ! Outside point must miss
   call um%locate_point([2.5_R8P, 0.5_R8P, 0.0_R8P], cell, w, nw)
   call assert_true(cell == 0_I4P .and. nw == 0_I4P, '2d outside point returns cell=0', nfail)
   endsubroutine test_2d_mixed_cells

   subroutine test_3d_all_cell_types(nfail)
   !< Test all four 3D VTK cell types (hex, wedge, pyramid, tetra) in one mixed conforming mesh.
   integer(I4P), intent(inout)    :: nfail
   type(unstructured_mesh_object) :: um
   ! 4 adjacent unit cells along x:
   ! Cell 1 (hex):     [0,1]x[0,1]x[0,1] (slightly sheared top)
   ! Cell 2-3 (wedges):[1,2]x[0,1]x[0,1] split diagonally into 2 wedges
   ! Cell 4-9 (6 pyramids): [2,3]x[0,1]x[0,1] split around center point (2.5,0.5,0.5)
   ! Cell 10-14 (5 tets): [3,4]x[0,1]x[0,1] split into 5 tetrahedra
   real(R8P)                      :: xyz(3, 21), pf(21), p(3), val, exact, max_err, vol_sum
   integer(I4P)                   :: conn(70), cstart(15), ctypes(14)
   integer(I4P)                   :: i, k, ios, cell, nw, c
   real(R8P)                      :: w(8), cent(3)
   logical                        :: found
   character(len=:), allocatable  :: msg

   ! Plane x=0 (1..4), x=1 (5..8), x=2 (9..12), x=3 (13..16), x=4 (17..20), center of [2,3] cube (21)
   xyz(:,  1) = [0.0_R8P, 0.0_R8P, 0.0_R8P]
   xyz(:,  2) = [0.0_R8P, 1.0_R8P, 0.0_R8P]
   xyz(:,  3) = [0.0_R8P, 1.0_R8P, 1.0_R8P]
   xyz(:,  4) = [0.0_R8P, 0.0_R8P, 1.0_R8P]
   xyz(:,  5) = [1.0_R8P, 0.0_R8P, 0.0_R8P]
   xyz(:,  6) = [1.0_R8P, 1.0_R8P, 0.0_R8P]
   xyz(:,  7) = [1.0_R8P, 1.0_R8P, 1.0_R8P]
   xyz(:,  8) = [1.0_R8P, 0.0_R8P, 1.0_R8P]
   xyz(:,  9) = [2.0_R8P, 0.0_R8P, 0.0_R8P]
   xyz(:, 10) = [2.0_R8P, 1.0_R8P, 0.0_R8P]
   xyz(:, 11) = [2.0_R8P, 1.0_R8P, 1.0_R8P]
   xyz(:, 12) = [2.0_R8P, 0.0_R8P, 1.0_R8P]
   xyz(:, 13) = [3.0_R8P, 0.0_R8P, 0.0_R8P]
   xyz(:, 14) = [3.0_R8P, 1.0_R8P, 0.0_R8P]
   xyz(:, 15) = [3.0_R8P, 1.0_R8P, 1.0_R8P]
   xyz(:, 16) = [3.0_R8P, 0.0_R8P, 1.0_R8P]
   xyz(:, 17) = [4.0_R8P, 0.0_R8P, 0.0_R8P]
   xyz(:, 18) = [4.0_R8P, 1.0_R8P, 0.0_R8P]
   xyz(:, 19) = [4.0_R8P, 1.0_R8P, 1.0_R8P]
   xyz(:, 20) = [4.0_R8P, 0.0_R8P, 1.0_R8P]
   xyz(:, 21) = [2.5_R8P, 0.5_R8P, 0.5_R8P]

   k = 1_I4P
   ! Cell 1: Hex [0,1]^3 -> bottom z=0: (1,5,6,2), top z=1: (4,8,7,3)
   cstart(1) = k ; ctypes(1) = VTK_HEXAHEDRON
   conn(k:k + 7_I4P) = [1_I4P, 5_I4P, 6_I4P, 2_I4P, 4_I4P, 8_I4P, 7_I4P, 3_I4P] ; k = k + 8_I4P

   ! Cell 2 & 3: 2 Wedges on [1,2]x[0,1]x[0,1]
   cstart(2) = k ; ctypes(2) = VTK_WEDGE
   conn(k:k + 5_I4P) = [5_I4P, 9_I4P, 10_I4P, 8_I4P, 12_I4P, 11_I4P] ; k = k + 6_I4P
   cstart(3) = k ; ctypes(3) = VTK_WEDGE
   conn(k:k + 5_I4P) = [5_I4P, 10_I4P, 6_I4P, 8_I4P, 11_I4P, 7_I4P] ; k = k + 6_I4P

   ! Cells 4..9: 6 Pyramids partitioning [2,3]x[0,1]x[0,1] with apex 21
   cstart(4) = k ; ctypes(4) = VTK_PYRAMID
   conn(k:k + 4_I4P) = [9_I4P, 13_I4P, 14_I4P, 10_I4P, 21_I4P] ; k = k + 5_I4P  ! z=0
   cstart(5) = k ; ctypes(5) = VTK_PYRAMID
   conn(k:k + 4_I4P) = [12_I4P, 11_I4P, 15_I4P, 16_I4P, 21_I4P] ; k = k + 5_I4P ! z=1
   cstart(6) = k ; ctypes(6) = VTK_PYRAMID
   conn(k:k + 4_I4P) = [9_I4P, 12_I4P, 16_I4P, 13_I4P, 21_I4P] ; k = k + 5_I4P  ! y=0
   cstart(7) = k ; ctypes(7) = VTK_PYRAMID
   conn(k:k + 4_I4P) = [10_I4P, 14_I4P, 15_I4P, 11_I4P, 21_I4P] ; k = k + 5_I4P ! y=1
   cstart(8) = k ; ctypes(8) = VTK_PYRAMID
   conn(k:k + 4_I4P) = [9_I4P, 10_I4P, 11_I4P, 12_I4P, 21_I4P] ; k = k + 5_I4P  ! x=2
   cstart(9) = k ; ctypes(9) = VTK_PYRAMID
   conn(k:k + 4_I4P) = [13_I4P, 16_I4P, 15_I4P, 14_I4P, 21_I4P] ; k = k + 5_I4P ! x=3

   ! Cells 10..14: 5 Tetrahedra partitioning [3,4]x[0,1]x[0,1]
   ! Corners: a=13(3,0,0), b=17(4,0,0), c=18(4,1,0), d=14(3,1,0), e=16(3,0,1), f=20(4,0,1), g=19(4,1,1), h=15(3,1,1)
   cstart(10) = k ; ctypes(10) = VTK_TETRA
   conn(k:k + 3_I4P) = [13_I4P, 17_I4P, 18_I4P, 20_I4P] ; k = k + 4_I4P
   cstart(11) = k ; ctypes(11) = VTK_TETRA
   conn(k:k + 3_I4P) = [13_I4P, 18_I4P, 14_I4P, 15_I4P] ; k = k + 4_I4P
   cstart(12) = k ; ctypes(12) = VTK_TETRA
   conn(k:k + 3_I4P) = [13_I4P, 20_I4P, 15_I4P, 16_I4P] ; k = k + 4_I4P
   cstart(13) = k ; ctypes(13) = VTK_TETRA
   conn(k:k + 3_I4P) = [18_I4P, 20_I4P, 15_I4P, 19_I4P] ; k = k + 4_I4P
   cstart(14) = k ; ctypes(14) = VTK_TETRA
   conn(k:k + 3_I4P) = [13_I4P, 18_I4P, 20_I4P, 15_I4P] ; k = k + 4_I4P
   cstart(15) = k

   call um%init(xyz, conn, cstart, ctypes, iostat=ios, iomsg=msg)
   call assert_true(ios == 0_I4P, '3d mixed 4-type init', nfail)
   call assert_true(.not. um%is_2d, '3d mixed is_2d is false', nfail)

   vol_sum = 0.0_R8P
   do c = 1_I4P, 14_I4P
      vol_sum = vol_sum + um%cell_measure(c)
   enddo
   call assert_true(abs(vol_sum - 4.0_R8P) <= 1.0e-13_R8P, '3d mixed total volume == 4.0', nfail)

   do i = 1_I4P, 21_I4P
      pf(i) = linear_field(xyz(:, i))
   enddo
   call um%set_point_field('lin', pf, iostat=ios, iomsg=msg)
   call assert_true(ios == 0_I4P, '3d set_point_field', nfail)

   ! Probe centroid of every single cell + 40 interior sample points across all 4 zones
   max_err = 0.0_R8P
   do c = 1_I4P, 14_I4P
      cent = um%cell_centroid(c)
      call um%locate_point(cent, cell, w, nw)
      call assert_true(cell == c, '3d centroid locates its own cell', nfail)
      call um%eval_field('lin', cent, val, found)
      call assert_true(found, '3d centroid found', nfail)
      exact = linear_field(cent)
      max_err = max(max_err, abs(val - exact))
   enddo
   do i = 1_I4P, 40_I4P
      p = [0.05_R8P + 3.9_R8P * real(i - 1_I4P, R8P) / 39.0_R8P, &
           0.13_R8P + 0.74_R8P * real(mod(i * 11_I4P, 40_I4P), R8P) / 40.0_R8P, &
           0.17_R8P + 0.66_R8P * real(mod(i * 19_I4P, 40_I4P), R8P) / 40.0_R8P]
      call um%eval_field('lin', p, val, found)
      call assert_true(found, '3d mixed interior point found', nfail)
      max_err = max(max_err, abs(val - linear_field(p)))
   enddo
   call assert_true(max_err <= 1.0e-12_R8P, '3d hex+wedge+pyramid+tet linear interpolation <= 1e-12', nfail)

   ! Outside points must miss
   call um%eval_field('lin', [-0.1_R8P, 0.5_R8P, 0.5_R8P], val, found)
   call assert_true(.not. found, '3d outside point returns found=.false.', nfail)
   endsubroutine test_3d_all_cell_types

   subroutine test_bvh_vs_bruteforce_1000(nfail)
   !< Build a 6x6x6 unstructured mesh (648 mixed hex/wedge/tet cells) and verify 100% BVH vs brute-force match
   !< on 1,000 random points plus plane-query BVH vs brute-force equivalence.
   integer(I4P), intent(inout)    :: nfail
   type(unstructured_mesh_object) :: um
   integer(I4P), parameter        :: NX = 6_I4P, NY = 6_I4P, NZ = 6_I4P
   real(R8P), allocatable         :: xyz(:,:), pf(:)
   integer(I4P), allocatable      :: conn(:), cstart(:), ctypes(:), pcells(:)
   integer(I4P)                   :: i, j, k, np, nc, idx, v(8), ios, c_bvh, c_bf, nw_bvh, nw_bf
   integer(I4P)                   :: q, n_match, n_found, bf_plane, seed
   real(R8P)                      :: w_bvh(8), w_bf(8), p(3), v_bvh, v_bf, max_err, rx, ry, rz
   real(R8P)                      :: nrm(3), orig(3), dlo, dhi, c0(3), e0(3), pad
   logical                        :: f_bvh, f_bf, in_bvh
   character(len=:), allocatable  :: msg

   np = (NX + 1_I4P) * (NY + 1_I4P) * (NZ + 1_I4P)
   allocate(xyz(3, np), pf(np))
   idx = 0_I4P
   do k = 0_I4P, NZ
      do j = 0_I4P, NY
         do i = 0_I4P, NX
            idx = idx + 1_I4P
            xyz(:, idx) = [real(i, R8P) / real(NX, R8P), real(j, R8P) / real(NY, R8P), real(k, R8P) / real(NZ, R8P)]
            pf(idx) = linear_field(xyz(:, idx))
         enddo
      enddo
   enddo

   ! Mix: i<=2 hexes (1 cell each), i=3..4 wedges (2 cells each), i=5..6 tets (5 cells each)
   nc = (2_I4P + 2_I4P * 2_I4P + 2_I4P * 5_I4P) * NY * NZ
   allocate(ctypes(nc), cstart(nc + 1_I4P), conn(nc * 8_I4P))
   nc = 0_I4P
   idx = 1_I4P
   do k = 0_I4P, NZ - 1_I4P
      do j = 0_I4P, NY - 1_I4P
         do i = 0_I4P, NX - 1_I4P
            v(1) = vid3(i,     j,     k,     NX, NY)
            v(2) = vid3(i + 1, j,     k,     NX, NY)
            v(3) = vid3(i + 1, j + 1, k,     NX, NY)
            v(4) = vid3(i,     j + 1, k,     NX, NY)
            v(5) = vid3(i,     j,     k + 1, NX, NY)
            v(6) = vid3(i + 1, j,     k + 1, NX, NY)
            v(7) = vid3(i + 1, j + 1, k + 1, NX, NY)
            v(8) = vid3(i,     j + 1, k + 1, NX, NY)
            if (i < 2_I4P) then
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_HEXAHEDRON
               conn(idx:idx + 7_I4P) = v ; idx = idx + 8_I4P
            elseif (i < 4_I4P) then
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_WEDGE
               conn(idx:idx + 5_I4P) = [v(1), v(2), v(3), v(5), v(6), v(7)] ; idx = idx + 6_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_WEDGE
               conn(idx:idx + 5_I4P) = [v(1), v(3), v(4), v(5), v(7), v(8)] ; idx = idx + 6_I4P
            else
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [v(1), v(2), v(3), v(6)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [v(1), v(3), v(4), v(8)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [v(1), v(6), v(8), v(5)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [v(3), v(6), v(8), v(7)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [v(1), v(3), v(6), v(8)] ; idx = idx + 4_I4P
            endif
         enddo
      enddo
   enddo
   cstart(nc + 1_I4P) = idx

   call um%init(xyz, conn(1:idx - 1_I4P), cstart, ctypes, iostat=ios, iomsg=msg)
   call assert_true(ios == 0_I4P, 'bvh 6x6x6 mesh init', nfail)
   call um%set_point_field('lin', pf, iostat=ios, iomsg=msg)
   call assert_true(ios == 0_I4P, 'bvh 6x6x6 set_point_field', nfail)

   ! Deterministic LCG generating 1,000 points spanning [-0.1, 1.1]^3 (mix of interior and exterior)
   seed = 1234567_I4P
   n_match = 0_I4P
   max_err = 0.0_R8P
   do q = 1_I4P, 1000_I4P
      rx = lcg_unit(seed) * 1.2_R8P - 0.1_R8P
      ry = lcg_unit(seed) * 1.2_R8P - 0.1_R8P
      rz = lcg_unit(seed) * 1.2_R8P - 0.1_R8P
      p = [rx, ry, rz]
      call um%locate_point(p, c_bvh, w_bvh, nw_bvh, use_bvh=.true.)
      call um%locate_point(p, c_bf,  w_bf,  nw_bf,  use_bvh=.false.)
      call um%eval_point_field(p, pf, v_bvh, f_bvh, use_bvh=.true.)
      call um%eval_point_field(p, pf, v_bf,  f_bf,  use_bvh=.false.)
      if (f_bvh .eqv. f_bf) then
         if (.not. f_bvh) then
            n_match = n_match + 1_I4P
         else
            if (c_bvh == c_bf .or. abs(v_bvh - v_bf) <= 1.0e-12_R8P) n_match = n_match + 1_I4P
            max_err = max(max_err, abs(v_bvh - linear_field(p)))
         endif
      endif
   enddo
   call assert_true(n_match == 1000_I4P, 'bvh matches brute-force on 1000/1000 random points', nfail)
   call assert_true(max_err <= 1.0e-12_R8P, 'bvh 1000-point linear interpolation <= 1e-12', nfail)

   ! Plane query BVH vs brute force
   nrm  = [1.0_R8P, 0.5_R8P, -0.3_R8P]
   orig = [0.47_R8P, 0.51_R8P, 0.49_R8P]
   call um%query_plane_cells(nrm, orig, pcells, n_found)
   pad = 1.0e-12_R8P * max(norm2(um%hi - um%lo), 1.0_R8P) * norm2(nrm)
   bf_plane = 0_I4P
   do i = 1_I4P, um%n_cells
      c0 = 0.5_R8P * (um%cell_lo(:, i) + um%cell_hi(:, i))
      e0 = 0.5_R8P * (um%cell_hi(:, i) - um%cell_lo(:, i))
      dlo = abs(dot_product(c0 - orig, nrm))
      dhi = dot_product(e0, abs(nrm)) + pad
      if (dlo <= dhi) then
         bf_plane = bf_plane + 1_I4P
         in_bvh = any(pcells == i)
         call assert_true(in_bvh, 'plane BVH contains brute-force cell', nfail)
      endif
   enddo
   call assert_true(n_found == bf_plane .and. n_found > 0_I4P, 'plane BVH count matches brute-force', nfail)
   endsubroutine test_bvh_vs_bruteforce_1000

   subroutine test_tet_decomposition_conformity(nfail)
   !< Verify deterministic min-vertex-ID quad-face diagonal conformity between a hex and an adjacent wedge.
   integer(I4P), intent(inout)    :: nfail
   type(unstructured_mesh_object) :: um
   real(R8P)                      :: xyz(3, 10), pf(10), txyz(3, 4, 12), tval(4, 12), vol
   integer(I4P)                   :: conn(14), cstart(3), ctypes(2), tvid(4, 12), nt_hex, nt_wdg
   integer(I4P)                   :: ios, i, t, hex_diag, wdg_diag
   logical                        :: tcen(4, 12), has_2_7, has_3_6
   character(len=:), allocatable  :: msg

   ! Hex on [0,1]^3: bottom (1,2,3,4), top (5,6,7,8); shared face x=1 is quad (2,3,7,6).
   ! Wedge on [1,2]x[0,1]x[0,1]: bottom tri (2,9,3), top tri (6,10,7); shares quad (2,3,7,6)!
   ! Min vertex on shared quad (2,3,7,6) is 2 -> diagonal MUST be (2,7) in BOTH cells!
   xyz(:,  1) = [0.0_R8P, 0.0_R8P, 0.0_R8P]
   xyz(:,  2) = [1.0_R8P, 0.0_R8P, 0.0_R8P]
   xyz(:,  3) = [1.0_R8P, 1.0_R8P, 0.0_R8P]
   xyz(:,  4) = [0.0_R8P, 1.0_R8P, 0.0_R8P]
   xyz(:,  5) = [0.0_R8P, 0.0_R8P, 1.0_R8P]
   xyz(:,  6) = [1.0_R8P, 0.0_R8P, 1.0_R8P]
   xyz(:,  7) = [1.0_R8P, 1.0_R8P, 1.0_R8P]
   xyz(:,  8) = [0.0_R8P, 1.0_R8P, 1.0_R8P]
   xyz(:,  9) = [2.0_R8P, 0.5_R8P, 0.0_R8P]
   xyz(:, 10) = [2.0_R8P, 0.5_R8P, 1.0_R8P]

   conn   = [1_I4P, 2_I4P, 3_I4P, 4_I4P, 5_I4P, 6_I4P, 7_I4P, 8_I4P,  2_I4P, 9_I4P, 3_I4P, 6_I4P, 10_I4P, 7_I4P]
   cstart = [1_I4P, 9_I4P, 15_I4P]
   ctypes = [VTK_HEXAHEDRON, VTK_WEDGE]

   call um%init(xyz, conn, cstart, ctypes, iostat=ios, iomsg=msg)
   call assert_true(ios == 0_I4P, 'conformity mesh init', nfail)
   do i = 1_I4P, 10_I4P
      pf(i) = linear_field(xyz(:, i))
   enddo

   ! Check hex decomposition
   call um%decompose_cell_to_tets(1_I4P, txyz, tvid, tcen, nt_hex)
   call assert_true(nt_hex == 12_I4P, 'hex decomposes to 12 tets', nfail)
   has_2_7 = .false. ; has_3_6 = .false.
   do t = 1_I4P, nt_hex
      vol = dot_product(cross(txyz(:, 2, t) - txyz(:, 1, t), txyz(:, 3, t) - txyz(:, 1, t)), &
                        txyz(:, 4, t) - txyz(:, 1, t)) / 6.0_R8P
      call assert_true(vol > 0.0_R8P, 'hex sub-tet positive volume', nfail)
      if (any(tvid(:, t) == 2_I4P) .and. any(tvid(:, t) == 7_I4P)) has_2_7 = .true.
      if (any(tvid(:, t) == 3_I4P) .and. any(tvid(:, t) == 6_I4P)) has_3_6 = .true.
   enddo
   hex_diag = merge(1_I4P, 0_I4P, has_2_7 .and. .not. has_3_6)
   call assert_true(hex_diag == 1_I4P, 'hex shared quad uses min-ID diagonal (2,7)', nfail)

   ! Check wedge decomposition
   call um%decompose_cell_to_tets(2_I4P, txyz, tvid, tcen, nt_wdg)
   call assert_true(nt_wdg == 3_I4P, 'wedge decomposes to 3 tets', nfail)
   has_2_7 = .false. ; has_3_6 = .false.
   do t = 1_I4P, nt_wdg
      vol = dot_product(cross(txyz(:, 2, t) - txyz(:, 1, t), txyz(:, 3, t) - txyz(:, 1, t)), &
                        txyz(:, 4, t) - txyz(:, 1, t)) / 6.0_R8P
      call assert_true(vol > 0.0_R8P, 'wedge sub-tet positive volume', nfail)
      if (any(tvid(:, t) == 2_I4P) .and. any(tvid(:, t) == 7_I4P)) has_2_7 = .true.
      if (any(tvid(:, t) == 3_I4P) .and. any(tvid(:, t) == 6_I4P)) has_3_6 = .true.
   enddo
   wdg_diag = merge(1_I4P, 0_I4P, has_2_7 .and. .not. has_3_6)
   call assert_true(wdg_diag == 1_I4P, 'wedge shared quad uses matching min-ID diagonal (2,7)', nfail)

   ! Check linear field value at hex centroid slot
   call um%decompose_cell_tets_values(1_I4P, pf, txyz, tval, nt_hex)
   call assert_true(abs(tval(4, 1) - linear_field([0.5_R8P, 0.5_R8P, 0.5_R8P])) <= 1.0e-13_R8P, &
                    'hex centroid value exact for linear field', nfail)
   endsubroutine test_tet_decomposition_conformity

   subroutine test_metadata_and_validation(nfail)
   !< Verify constants, macros, init_vtk 0-based conversion, and error handling.
   integer(I4P), intent(inout)    :: nfail
   type(unstructured_mesh_object) :: um
   real(R8P)                      :: xyz(3, 4), lo(3), hi(3)
   integer(I4P)                   :: conn0(4), off0(1), ctypes(1), ios
   character(len=:), allocatable  :: msg

   xyz(:, 1) = [0.0_R8P, 0.0_R8P, 0.0_R8P]
   xyz(:, 2) = [1.0_R8P, 0.0_R8P, 0.0_R8P]
   xyz(:, 3) = [0.0_R8P, 1.0_R8P, 0.0_R8P]
   xyz(:, 4) = [0.0_R8P, 0.0_R8P, 1.0_R8P]
   conn0 = [0_I4P, 1_I4P, 2_I4P, 3_I4P]
   off0  = [4_I4P]
   ctypes = [VTK_TETRA]

   call um%init_vtk(xyz, conn0, off0, ctypes, time=0.25_R8P, iteration=42_I8P, iostat=ios, iomsg=msg)
   call assert_true(ios == 0_I4P, 'init_vtk 0-based tet succeeds', nfail)
   call assert_true(abs(um%time - 0.25_R8P) <= 1.0e-14_R8P .and. um%iteration == 42_I8P, 'time & iteration stored', nfail)
   call um%bounds(lo, hi)
   call assert_true(all(abs(lo) <= 1.0e-14_R8P) .and. all(abs(hi - 1.0_R8P) <= 1.0e-14_R8P), 'bounds exact', nfail)

   call um%set_constant('gamma', 1.4_R8P)
   call um%set_constant('gamma', 1.66_R8P)
   call assert_true(size(um%constant_names) == 1 .and. abs(um%constant_values(1) - 1.66_R8P) <= 1.0e-14_R8P, &
                    'constant set/overwrite', nfail)
   call um%set_macro('u', 'ru / r')
   call assert_true(size(um%macro_names) == 1 .and. trim(um%macro_exprs(1)) == 'ru / r', 'macro set', nfail)

   ! Reject unsupported VTK cell type
   ctypes = [99_I4P]
   call um%init_vtk(xyz, conn0, off0, ctypes, iostat=ios, iomsg=msg)
   call assert_true(ios /= 0_I4P, 'unsupported VTK cell type rejected', nfail)
   endsubroutine test_metadata_and_validation

   subroutine delete_if_exists(path)
   character(len=*), intent(in) :: path
   integer(I4P)                 :: u, ios
   logical                      :: ex

   inquire(file=path, exist=ex)
   if (ex) then
      open(newunit=u, file=path, status='old', iostat=ios)
      if (ios == 0_I4P) close(u, status='delete', iostat=ios)
   endif
   endsubroutine delete_if_exists

   subroutine check_roundtrip_exact(orig, loaded, label, nfail)
   type(unstructured_mesh_object), intent(in)    :: orig, loaded
   character(len=*),               intent(in)    :: label
   integer(I4P),                   intent(inout) :: nfail
   integer(I4P)                                  :: f, idx
   real(R8P)                                     :: err

   call assert_true(loaded%n_points == orig%n_points, label//': n_points exact', nfail)
   call assert_true(loaded%n_cells  == orig%n_cells,  label//': n_cells exact', nfail)
   if (loaded%n_points == orig%n_points) then
      err = maxval(abs(loaded%xyz - orig%xyz))
      call assert_true(err <= 1.0e-14_R8P, label//': xyz <= 1e-14', nfail)
   endif
   if (loaded%n_cells == orig%n_cells) then
      call assert_true(all(loaded%cell_types == orig%cell_types), label//': cell_types exact', nfail)
      call assert_true(all(loaded%cell_start == orig%cell_start), label//': cell_start exact', nfail)
      call assert_true(size(loaded%conn) == size(orig%conn), label//': conn length exact', nfail)
      if (size(loaded%conn) == size(orig%conn)) then
         call assert_true(all(loaded%conn == orig%conn), label//': conn exact', nfail)
      endif
   endif
   if (allocated(orig%point_field_names)) then
      do f = 1_I4P, size(orig%point_field_names, kind=I4P)
         idx = loaded%point_field_index(orig%point_field_names(f))
         call assert_true(idx > 0_I4P, label//': point field present', nfail)
         if (idx > 0_I4P .and. loaded%n_points == orig%n_points) then
            err = maxval(abs(loaded%point_fields(idx)%v - orig%point_fields(f)%v))
            call assert_true(err <= 1.0e-14_R8P, label//': point field <= 1e-14', nfail)
         endif
      enddo
   endif
   if (allocated(orig%cell_field_names)) then
      do f = 1_I4P, size(orig%cell_field_names, kind=I4P)
         idx = loaded%cell_field_index(orig%cell_field_names(f))
         call assert_true(idx > 0_I4P, label//': cell field present', nfail)
         if (idx > 0_I4P .and. loaded%n_cells == orig%n_cells) then
            err = maxval(abs(loaded%cell_fields(idx)%v - orig%cell_fields(f)%v))
            call assert_true(err <= 1.0e-14_R8P, label//': cell field <= 1e-14', nfail)
         endif
      enddo
   endif
   endsubroutine check_roundtrip_exact

   subroutine build_mixed_3d_fixture(um, tval, scale)
   type(unstructured_mesh_object), intent(out) :: um
   real(R8P),                      intent(in)  :: tval, scale
   real(R8P)                                   :: xyz(3, 21), pf(21), cf(14)
   integer(I4P)                                :: conn(70), cstart(15), ctypes(14), i, k, ios
   character(len=:), allocatable               :: msg

   xyz(:,  1) = [0.0_R8P, 0.0_R8P, 0.0_R8P] ; xyz(:,  2) = [0.0_R8P, 1.0_R8P, 0.0_R8P]
   xyz(:,  3) = [0.0_R8P, 1.0_R8P, 1.0_R8P] ; xyz(:,  4) = [0.0_R8P, 0.0_R8P, 1.0_R8P]
   xyz(:,  5) = [1.0_R8P, 0.0_R8P, 0.0_R8P] ; xyz(:,  6) = [1.0_R8P, 1.0_R8P, 0.0_R8P]
   xyz(:,  7) = [1.0_R8P, 1.0_R8P, 1.0_R8P] ; xyz(:,  8) = [1.0_R8P, 0.0_R8P, 1.0_R8P]
   xyz(:,  9) = [2.0_R8P, 0.0_R8P, 0.0_R8P] ; xyz(:, 10) = [2.0_R8P, 1.0_R8P, 0.0_R8P]
   xyz(:, 11) = [2.0_R8P, 1.0_R8P, 1.0_R8P] ; xyz(:, 12) = [2.0_R8P, 0.0_R8P, 1.0_R8P]
   xyz(:, 13) = [3.0_R8P, 0.0_R8P, 0.0_R8P] ; xyz(:, 14) = [3.0_R8P, 1.0_R8P, 0.0_R8P]
   xyz(:, 15) = [3.0_R8P, 1.0_R8P, 1.0_R8P] ; xyz(:, 16) = [3.0_R8P, 0.0_R8P, 1.0_R8P]
   xyz(:, 17) = [4.0_R8P, 0.0_R8P, 0.0_R8P] ; xyz(:, 18) = [4.0_R8P, 1.0_R8P, 0.0_R8P]
   xyz(:, 19) = [4.0_R8P, 1.0_R8P, 1.0_R8P] ; xyz(:, 20) = [4.0_R8P, 0.0_R8P, 1.0_R8P]
   xyz(:, 21) = [2.5_R8P, 0.5_R8P, 0.5_R8P]

   k = 1_I4P
   cstart(1) = k ; ctypes(1) = VTK_HEXAHEDRON
   conn(k:k + 7_I4P) = [1_I4P, 5_I4P, 6_I4P, 2_I4P, 4_I4P, 8_I4P, 7_I4P, 3_I4P] ; k = k + 8_I4P
   cstart(2) = k ; ctypes(2) = VTK_WEDGE
   conn(k:k + 5_I4P) = [5_I4P, 9_I4P, 10_I4P, 8_I4P, 12_I4P, 11_I4P] ; k = k + 6_I4P
   cstart(3) = k ; ctypes(3) = VTK_WEDGE
   conn(k:k + 5_I4P) = [5_I4P, 10_I4P, 6_I4P, 8_I4P, 11_I4P, 7_I4P] ; k = k + 6_I4P
   cstart(4) = k ; ctypes(4) = VTK_PYRAMID
   conn(k:k + 4_I4P) = [9_I4P, 13_I4P, 14_I4P, 10_I4P, 21_I4P] ; k = k + 5_I4P
   cstart(5) = k ; ctypes(5) = VTK_PYRAMID
   conn(k:k + 4_I4P) = [12_I4P, 11_I4P, 15_I4P, 16_I4P, 21_I4P] ; k = k + 5_I4P
   cstart(6) = k ; ctypes(6) = VTK_PYRAMID
   conn(k:k + 4_I4P) = [9_I4P, 12_I4P, 16_I4P, 13_I4P, 21_I4P] ; k = k + 5_I4P
   cstart(7) = k ; ctypes(7) = VTK_PYRAMID
   conn(k:k + 4_I4P) = [10_I4P, 14_I4P, 15_I4P, 11_I4P, 21_I4P] ; k = k + 5_I4P
   cstart(8) = k ; ctypes(8) = VTK_PYRAMID
   conn(k:k + 4_I4P) = [9_I4P, 10_I4P, 11_I4P, 12_I4P, 21_I4P] ; k = k + 5_I4P
   cstart(9) = k ; ctypes(9) = VTK_PYRAMID
   conn(k:k + 4_I4P) = [13_I4P, 16_I4P, 15_I4P, 14_I4P, 21_I4P] ; k = k + 5_I4P
   cstart(10) = k ; ctypes(10) = VTK_TETRA
   conn(k:k + 3_I4P) = [13_I4P, 17_I4P, 18_I4P, 20_I4P] ; k = k + 4_I4P
   cstart(11) = k ; ctypes(11) = VTK_TETRA
   conn(k:k + 3_I4P) = [13_I4P, 18_I4P, 14_I4P, 15_I4P] ; k = k + 4_I4P
   cstart(12) = k ; ctypes(12) = VTK_TETRA
   conn(k:k + 3_I4P) = [13_I4P, 20_I4P, 15_I4P, 16_I4P] ; k = k + 4_I4P
   cstart(13) = k ; ctypes(13) = VTK_TETRA
   conn(k:k + 3_I4P) = [18_I4P, 20_I4P, 15_I4P, 19_I4P] ; k = k + 4_I4P
   cstart(14) = k ; ctypes(14) = VTK_TETRA
   conn(k:k + 3_I4P) = [13_I4P, 18_I4P, 20_I4P, 15_I4P] ; k = k + 4_I4P
   cstart(15) = k

   call um%init(xyz, conn, cstart, ctypes, time=tval, iostat=ios, iomsg=msg)
   do i = 1_I4P, 21_I4P
      pf(i) = scale * linear_field(xyz(:, i))
   enddo
   do i = 1_I4P, 14_I4P
      cf(i) = scale * real(i, R8P) * 0.5_R8P
   enddo
   call um%set_point_field('p', pf, iostat=ios, iomsg=msg)
   call um%set_cell_field('cid', cf, iostat=ios, iomsg=msg)
   endsubroutine build_mixed_3d_fixture

   subroutine test_vtk_unstructured_io_roundtrip(nfail)
   !< Verify .vtu (binary/ASCII/zlib), .pvtu (2 pieces), .vtkhdf (static + 3-step series), and .pvd round-trips.
   integer(I4P), intent(inout)    :: nfail
   type(unstructured_mesh_object) :: um2d, um3d, loaded, pieces(2), series(3)
   real(R8P)                      :: xyz2(3, 6), pf2(6), cf2(3), times(3), pvd_times(2)
   integer(I4P)                   :: conn2(10), cs2(4), ct2(3), ios, i, s
   character(len=:), allocatable  :: msg
   character(len=64)              :: pvd_files(2)

   ! 2D mixed (tri + quad)
   xyz2(:, 1) = [0.0_R8P, 0.0_R8P, 0.0_R8P] ; xyz2(:, 2) = [1.1_R8P, 0.0_R8P, 0.0_R8P]
   xyz2(:, 3) = [0.9_R8P, 1.0_R8P, 0.0_R8P] ; xyz2(:, 4) = [0.0_R8P, 1.0_R8P, 0.0_R8P]
   xyz2(:, 5) = [2.0_R8P, 0.0_R8P, 0.0_R8P] ; xyz2(:, 6) = [2.0_R8P, 1.0_R8P, 0.0_R8P]
   conn2 = [1_I4P, 2_I4P, 3_I4P, 4_I4P,  2_I4P, 5_I4P, 6_I4P,  2_I4P, 6_I4P, 3_I4P]
   cs2   = [1_I4P, 5_I4P, 8_I4P, 11_I4P]
   ct2   = [VTK_QUAD, VTK_TRIANGLE, VTK_TRIANGLE]
   call um2d%init(xyz2, conn2, cs2, ct2, time=0.5_R8P, iostat=ios, iomsg=msg)
   do i = 1_I4P, 6_I4P
      pf2(i) = linear_field(xyz2(:, i))
   enddo
   cf2 = [1.25_R8P, 2.5_R8P, 3.75_R8P]
   call um2d%set_point_field('rho', pf2, iostat=ios, iomsg=msg)
   call um2d%set_cell_field('zone', cf2, iostat=ios, iomsg=msg)

   call build_mixed_3d_fixture(um3d, 1.25_R8P, 1.0_R8P)

   ! 1) 2D .vtu binary + ASCII
   call write_vtk_unstructured('unst_test_2d_bin.vtu', um2d, ios, msg, format='binary')
   call assert_true(ios == 0_I4P, 'write 2D .vtu binary', nfail)
   call assert_true(is_vtk_file('unst_test_2d_bin.vtu') .and. is_unstructured_vtk('unst_test_2d_bin.vtu'), &
                    'is_unstructured_vtk(.vtu)', nfail)
   call read_vtk_unstructured('unst_test_2d_bin.vtu', loaded, ios, msg)
   call assert_true(ios == 0_I4P, 'read 2D .vtu binary', nfail)
   call check_roundtrip_exact(um2d, loaded, '2D .vtu binary', nfail)

   call write_vtk_unstructured('unst_test_2d_asc.vtu', um2d, ios, msg, format='ascii')
   call assert_true(ios == 0_I4P, 'write 2D .vtu ascii', nfail)
   call read_vtk_unstructured('unst_test_2d_asc.vtu', loaded, ios, msg)
   call assert_true(ios == 0_I4P, 'read 2D .vtu ascii', nfail)
   call check_roundtrip_exact(um2d, loaded, '2D .vtu ascii', nfail)

   ! 2) 3D mixed (hex+wedge+pyramid+tet) .vtu binary + ASCII + appended raw
   call write_vtk_unstructured('unst_test_3d_bin.vtu', um3d, ios, msg, format='binary')
   call assert_true(ios == 0_I4P, 'write 3D .vtu binary', nfail)
   call read_vtk_unstructured('unst_test_3d_bin.vtu', loaded, ios, msg)
   call assert_true(ios == 0_I4P, 'read 3D .vtu binary', nfail)
   call check_roundtrip_exact(um3d, loaded, '3D .vtu binary', nfail)

   call write_vtk_unstructured('unst_test_3d_asc.vtu', um3d, ios, msg, format='ascii')
   call assert_true(ios == 0_I4P, 'write 3D .vtu ascii', nfail)
   call read_vtk_unstructured('unst_test_3d_asc.vtu', loaded, ios, msg)
   call assert_true(ios == 0_I4P, 'read 3D .vtu ascii', nfail)
   call check_roundtrip_exact(um3d, loaded, '3D .vtu ascii', nfail)

   call write_vtk_unstructured('unst_test_3d_raw.vtu', um3d, ios, msg, format='raw')
   call assert_true(ios == 0_I4P, 'write 3D .vtu raw appended', nfail)
   call read_vtk_unstructured('unst_test_3d_raw.vtu', loaded, ios, msg)
   call assert_true(ios == 0_I4P, 'read 3D .vtu raw appended', nfail)
   call check_roundtrip_exact(um3d, loaded, '3D .vtu raw appended', nfail)

   ! 3) .pvtu (2 pieces)
   call build_mixed_3d_fixture(pieces(1), 0.1_R8P, 1.0_R8P)
   call build_mixed_3d_fixture(pieces(2), 0.1_R8P, 2.0_R8P)
   pieces(2)%xyz(1, :) = pieces(2)%xyz(1, :) + 4.0_R8P
   call write_pvtu_unstructured('unst_test_2p.pvtu', pieces, ios, msg, format='binary')
   call assert_true(ios == 0_I4P, 'write 2-piece .pvtu', nfail)
   call assert_true(is_vtk_file('unst_test_2p.pvtu') .and. is_unstructured_vtk('unst_test_2p.pvtu'), &
                    'is_unstructured_vtk(.pvtu)', nfail)
   call read_vtk_unstructured('unst_test_2p.pvtu', loaded, ios, msg)
   call assert_true(ios == 0_I4P, 'read 2-piece .pvtu', nfail)
   call assert_true(loaded%n_points == 42_I4P .and. loaded%n_cells == 28_I4P, '2-piece .pvtu exact counts', nfail)
   call assert_true(maxval(abs(loaded%point_fields(loaded%point_field_index('p'))%v(22:42) - &
                               pieces(2)%point_fields(1)%v)) <= 1.0e-14_R8P, '2-piece .pvtu piece2 field exact', nfail)

   ! 4) .vtkhdf static UnstructuredGrid (including pure-Fortran HDFor zlib deflate)
   call write_vtk_unstructured('unst_test_static.vtkhdf', um3d, ios, msg, compressor='zlib')
   call assert_true(ios == 0_I4P, 'write 3D .vtkhdf static zlib', nfail)
   if (is_hdf5_enabled) then
      call assert_true(is_unstructured_vtk('unst_test_static.vtkhdf'), 'is_unstructured_vtk(.vtkhdf)', nfail)
      call read_vtk_unstructured('unst_test_static.vtkhdf', loaded, ios, msg)
      call assert_true(ios == 0_I4P, 'read 3D .vtkhdf static zlib', nfail)
      call check_roundtrip_exact(um3d, loaded, '3D .vtkhdf static zlib', nfail)
   endif

   ! 5) .vtkhdf 3-step UnstructuredGrid time series
   times = [0.1_R8P, 0.2_R8P, 0.3_R8P]
   do s = 1_I4P, 3_I4P
      call build_mixed_3d_fixture(series(s), times(s), real(s, R8P))
   enddo
   call write_vtk_unstructured_series('unst_test_series.vtkhdf', series, times, ios, msg)
   call assert_true(ios == 0_I4P, 'write 3-step .vtkhdf series', nfail)
   if (is_hdf5_enabled) then
      call assert_true(is_unstructured_vtk('unst_test_series.vtkhdf'), 'is_unstructured_vtk(.vtkhdf series)', nfail)
      do s = 1_I4P, 3_I4P
         call read_vtk_unstructured('unst_test_series.vtkhdf', loaded, ios, msg, step=s)
         call assert_true(ios == 0_I4P, 'read 3-step .vtkhdf step', nfail)
         call assert_true(abs(loaded%time - times(s)) <= 1.0e-14_R8P, '3-step .vtkhdf time exact', nfail)
         call check_roundtrip_exact(series(s), loaded, '3-step .vtkhdf', nfail)
      enddo
   endif

   ! 6) .pvd collection pointing to .vtu steps
   call write_vtk_unstructured('unst_test_pvd_1.vtu', series(1), ios, msg)
   call write_vtk_unstructured('unst_test_pvd_2.vtu', series(2), ios, msg)
   pvd_times = [0.1_R8P, 0.2_R8P]
   pvd_files(1) = 'unst_test_pvd_1.vtu'
   pvd_files(2) = 'unst_test_pvd_2.vtu'
   call write_pvd('unst_test_col.pvd', pvd_times, pvd_files, ios, msg)
   call assert_true(ios == 0_I4P, 'write unstructured .pvd', nfail)
   call assert_true(is_unstructured_vtk('unst_test_col.pvd'), 'is_unstructured_vtk(.pvd)', nfail)
   call read_vtk_unstructured('unst_test_col.pvd', loaded, ios, msg, step=2_I4P)
   call assert_true(ios == 0_I4P, 'read unstructured .pvd step=2', nfail)
   call assert_true(abs(loaded%time - 0.2_R8P) <= 1.0e-14_R8P, 'unstructured .pvd time exact', nfail)
   call check_roundtrip_exact(series(2), loaded, 'unstructured .pvd step=2', nfail)

   ! Cleanup temporary test files
   call delete_if_exists('unst_test_2d_bin.vtu')
   call delete_if_exists('unst_test_2d_asc.vtu')
   call delete_if_exists('unst_test_3d_bin.vtu')
   call delete_if_exists('unst_test_3d_asc.vtu')
   call delete_if_exists('unst_test_3d_raw.vtu')
   call delete_if_exists('unst_test_2p.pvtu')
   call delete_if_exists('unst_test_2p_p0001.vtu')
   call delete_if_exists('unst_test_2p_p0002.vtu')
   call delete_if_exists('unst_test_static.vtkhdf')
   call delete_if_exists('unst_test_series.vtkhdf')
   call delete_if_exists('unst_test_pvd_1.vtu')
   call delete_if_exists('unst_test_pvd_2.vtu')
   call delete_if_exists('unst_test_col.pvd')
   endsubroutine test_vtk_unstructured_io_roundtrip

   subroutine test_unstructured_ops_mms_and_tg(nfail)
   !< Verify MMS linear slice/oblique/line/WLS-gradient exactness and 3D Taylor-Green Q-criterion accuracy.
   use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
   integer(I4P), intent(inout)    :: nfail
   type(unstructured_mesh_object) :: um3d, tg
   type(mesh_plane)               :: pl, tg_pl
   type(mesh_oblique_plane)       :: opl
   type(mesh_line)                :: ln
   real(R8P), allocatable         :: gx(:), gy(:), gz(:), qv(:), c2p(:), xyz(:,:), u(:), v(:), w(:)
   integer(I4P), allocatable      :: conn(:), cstart(:), ctypes(:)
   integer(I4P), parameter        :: NX = 36_I4P, NY = 36_I4P, NZ = 36_I4P
   real(R8P), parameter           :: PI = acos(-1.0_R8P)
   real(R8P)                      :: p(3), exact, max_err, max_gerr, q_exact, h, x, y, z
   integer(I4P)                   :: i, j, k, np, nc, idx, vv(8), ios, n_finite
   character(len=:), allocatable  :: msg

   ! 1) MMS linear field on mixed 3D (hex + wedge + pyramid + tet) mesh
   call build_mixed_3d_fixture(um3d, 0.0_R8P, 1.0_R8P)

   ! WLS nodal gradient exactness on all 21 vertices (interior + boundary + corners)
   call nodal_gradient(um3d, um3d%point_fields(um3d%point_field_index('p'))%v, gx, gy, gz)
   max_gerr = max(maxval(abs(gx - 1.5_R8P)), maxval(abs(gy + 2.25_R8P)), maxval(abs(gz - 3.125_R8P)))
   call assert_true(max_gerr <= 1.0e-11_R8P, 'MMS WLS nodal_gradient <= 1e-11 across hex+wedge+pyr+tet', nfail)

   ! Expression ddx/ddy/ddz/grad parity
   call eval_unstructured_field(um3d, 'ddx(p)', qv, ios, msg)
   call assert_true(ios == 0_I4P .and. maxval(abs(qv - 1.5_R8P)) <= 1.0e-11_R8P, 'eval ddx(p) exact', nfail)
   call eval_unstructured_field(um3d, 'grad(p)', qv, ios, msg)
   exact = sqrt(1.5_R8P**2 + 2.25_R8P**2 + 3.125_R8P**2)
   call assert_true(ios == 0_I4P .and. maxval(abs(qv - exact)) <= 1.0e-11_R8P, 'eval grad(p) exact', nfail)

   ! cell_to_point constant preservation
   call cell_to_point(um3d, [(7.5_R8P, i = 1_I4P, um3d%n_cells)], c2p)
   call assert_true(maxval(abs(c2p - 7.5_R8P)) <= 1.0e-14_R8P, 'cell_to_point preserves constant', nfail)

   ! Axis-aligned slice on z = 0.43
   call slice_unstructured(um3d, 'p', pl, normal=3_I4P, position=0.43_R8P, points=64_I4P, iostat=ios, iomsg=msg)
   call assert_true(ios == 0_I4P, 'MMS slice_unstructured succeeds', nfail)
   max_err = 0.0_R8P
   n_finite = 0_I4P
   do j = 1_I4P, pl%n(2)
      do i = 1_I4P, pl%n(1)
         if (.not. ieee_is_finite(pl%values(i, j))) cycle
         n_finite = n_finite + 1_I4P
         p = [pl%lo(1) + (real(i, R8P) - 0.5_R8P) * pl%spacing(1), &
              pl%lo(2) + (real(j, R8P) - 0.5_R8P) * pl%spacing(2), 0.43_R8P]
         max_err = max(max_err, abs(pl%values(i, j) - linear_field(p)))
      enddo
   enddo
   call assert_true(n_finite == pl%n(1) * pl%n(2) .and. max_err <= 1.0e-12_R8P, &
                    'MMS slice_unstructured exact <= 1e-12', nfail)

   ! Oblique slice through center of mixed 3D domain
   call slice_oblique_unstructured(um3d, 'p', opl, origin=[2.0_R8P, 0.5_R8P, 0.5_R8P], &
                                   normal=[0.2_R8P, 0.5_R8P, 1.0_R8P], points=48_I4P, iostat=ios, iomsg=msg)
   call assert_true(ios == 0_I4P, 'MMS slice_oblique_unstructured succeeds', nfail)
   max_err = 0.0_R8P
   n_finite = 0_I4P
   do j = 1_I4P, opl%n(2)
      do i = 1_I4P, opl%n(1)
         if (.not. ieee_is_finite(opl%values(i, j))) cycle
         n_finite = n_finite + 1_I4P
         p = opl%point(i, j)
         max_err = max(max_err, abs(opl%values(i, j) - linear_field(p)))
      enddo
   enddo
   call assert_true(n_finite > 100_I4P .and. max_err <= 1.0e-12_R8P, &
                    'MMS slice_oblique_unstructured exact <= 1e-12', nfail)

   ! Line probe across all 4 cell zones (hex -> wedge -> pyramid -> tet)
   call line_unstructured(um3d, 'p', ln, [0.05_R8P, 0.25_R8P, 0.35_R8P], [3.95_R8P, 0.75_R8P, 0.65_R8P], &
                          points=80_I4P, iostat=ios, iomsg=msg)
   call assert_true(ios == 0_I4P, 'MMS line_unstructured succeeds', nfail)
   max_err = 0.0_R8P
   do i = 1_I4P, ln%n
      call assert_true(ieee_is_finite(ln%values(i)), 'MMS line point finite', nfail)
      max_err = max(max_err, abs(ln%values(i) - linear_field(ln%p(:, i))))
   enddo
   call assert_true(max_err <= 1.0e-12_R8P, 'MMS line_unstructured exact <= 1e-12', nfail)

   ! 2) 3D Taylor-Green vortex on refined mixed hex/wedge/tet mesh: Q-criterion accuracy <= 2.0e-2
   np = (NX + 1_I4P) * (NY + 1_I4P) * (NZ + 1_I4P)
   allocate(xyz(3, np), u(np), v(np), w(np))
   idx = 0_I4P
   do k = 0_I4P, NZ
      do j = 0_I4P, NY
         do i = 0_I4P, NX
            idx = idx + 1_I4P
            x = 2.0_R8P * PI * real(i, R8P) / real(NX, R8P)
            y = 2.0_R8P * PI * real(j, R8P) / real(NY, R8P)
            z = 2.0_R8P * PI * real(k, R8P) / real(NZ, R8P)
            xyz(:, idx) = [x, y, z]
            u(idx) =  sin(x) * cos(y) * cos(z)
            v(idx) = -cos(x) * sin(y) * cos(z)
            w(idx) =  0.0_R8P
         enddo
      enddo
   enddo
   nc = (10_I4P + 2_I4P * 10_I4P + 5_I4P * (NX - 20_I4P)) * NY * NZ
   allocate(ctypes(nc), cstart(nc + 1_I4P), conn(nc * 8_I4P))
   nc = 0_I4P ; idx = 1_I4P
   do k = 0_I4P, NZ - 1_I4P
      do j = 0_I4P, NY - 1_I4P
         do i = 0_I4P, NX - 1_I4P
            vv(1) = vid3(i,     j,     k,     NX, NY)
            vv(2) = vid3(i + 1, j,     k,     NX, NY)
            vv(3) = vid3(i + 1, j + 1, k,     NX, NY)
            vv(4) = vid3(i,     j + 1, k,     NX, NY)
            vv(5) = vid3(i,     j,     k + 1, NX, NY)
            vv(6) = vid3(i + 1, j,     k + 1, NX, NY)
            vv(7) = vid3(i + 1, j + 1, k + 1, NX, NY)
            vv(8) = vid3(i,     j + 1, k + 1, NX, NY)
            if (i < 10_I4P) then
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_HEXAHEDRON
               conn(idx:idx + 7_I4P) = vv ; idx = idx + 8_I4P
            elseif (i < 20_I4P) then
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_WEDGE
               conn(idx:idx + 5_I4P) = [vv(1), vv(2), vv(3), vv(5), vv(6), vv(7)] ; idx = idx + 6_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_WEDGE
               conn(idx:idx + 5_I4P) = [vv(1), vv(3), vv(4), vv(5), vv(7), vv(8)] ; idx = idx + 6_I4P
            else
               if (mod(i + j + k, 2_I4P) == 0_I4P) then
                  nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
                  conn(idx:idx + 3_I4P) = [vv(1), vv(2), vv(3), vv(6)] ; idx = idx + 4_I4P
                  nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
                  conn(idx:idx + 3_I4P) = [vv(1), vv(3), vv(4), vv(8)] ; idx = idx + 4_I4P
                  nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
                  conn(idx:idx + 3_I4P) = [vv(1), vv(6), vv(8), vv(5)] ; idx = idx + 4_I4P
                  nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
                  conn(idx:idx + 3_I4P) = [vv(3), vv(6), vv(8), vv(7)] ; idx = idx + 4_I4P
                  nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
                  conn(idx:idx + 3_I4P) = [vv(1), vv(3), vv(6), vv(8)] ; idx = idx + 4_I4P
               else
                  nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
                  conn(idx:idx + 3_I4P) = [vv(2), vv(3), vv(4), vv(7)] ; idx = idx + 4_I4P
                  nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
                  conn(idx:idx + 3_I4P) = [vv(1), vv(2), vv(4), vv(5)] ; idx = idx + 4_I4P
                  nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
                  conn(idx:idx + 3_I4P) = [vv(2), vv(5), vv(7), vv(6)] ; idx = idx + 4_I4P
                  nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
                  conn(idx:idx + 3_I4P) = [vv(4), vv(5), vv(7), vv(8)] ; idx = idx + 4_I4P
                  nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
                  conn(idx:idx + 3_I4P) = [vv(2), vv(4), vv(5), vv(7)] ; idx = idx + 4_I4P
               endif
            endif
         enddo
      enddo
   enddo
   cstart(nc + 1_I4P) = idx
   call tg%init(xyz, conn(1:idx - 1_I4P), cstart, ctypes, iostat=ios, iomsg=msg)
   call assert_true(ios == 0_I4P, 'Taylor-Green unstructured init', nfail)
   call tg%set_point_field('u', u, iostat=ios, iomsg=msg)
   call tg%set_point_field('v', v, iostat=ios, iomsg=msg)
   call tg%set_point_field('w', w, iostat=ios, iomsg=msg)

   call eval_unstructured_field(tg, 'q_criterion(u, v, w)', qv, ios, msg)
   call assert_true(ios == 0_I4P, 'Taylor-Green q_criterion eval', nfail)
   ! Compare against analytic Q = -0.5 * cos(z)^2 * (cos(2x) + cos(2y)) on interior nodes
   h = 2.0_R8P * PI / real(NX, R8P)
   max_err = 0.0_R8P
   do i = 1_I4P, np
      x = xyz(1, i) ; y = xyz(2, i) ; z = xyz(3, i)
      if (x < 2.0_R8P * h .or. x > 2.0_R8P * PI - 2.0_R8P * h) cycle
      if (y < 2.0_R8P * h .or. y > 2.0_R8P * PI - 2.0_R8P * h) cycle
      if (z < 2.0_R8P * h .or. z > 2.0_R8P * PI - 2.0_R8P * h) cycle
      q_exact = -0.5_R8P * (cos(z)**2) * (cos(2.0_R8P * x) + cos(2.0_R8P * y))
      max_err = max(max_err, abs(qv(i) - q_exact))
   enddo
   write(output_unit, '(A,ES12.4)') 'tg_q_max_err=', max_err
   call assert_true(max_err <= 2.0e-2_R8P, 'Taylor-Green interior Q-criterion <= 2.0e-2', nfail)

   ! Smoke-check lambda2, omega_criterion, vorticity, enstrophy, helicity, strain_rate, div, and slice
   call eval_unstructured_field(tg, 'lambda2(u, v, w)', qv, ios, msg)
   call assert_true(ios == 0_I4P .and. all(ieee_is_finite(qv)), 'Taylor-Green lambda2 finite', nfail)
   call eval_unstructured_field(tg, 'omega_criterion(u, v, w)', qv, ios, msg)
   call assert_true(ios == 0_I4P .and. minval(qv) >= 0.0_R8P .and. maxval(qv) <= 1.0_R8P + 1.0e-12_R8P, &
                    'Taylor-Green omega_criterion in [0,1]', nfail)
   call slice_unstructured(tg, 'q_criterion(u, v, w)', tg_pl, normal=3_I4P, position=PI, points=64_I4P, &
                           iostat=ios, iomsg=msg)
   call assert_true(ios == 0_I4P .and. tg_pl%n(1) == 64_I4P, 'Taylor-Green slice_unstructured', nfail)
   block
      integer(I8P) :: hbits, bits
      hbits = 0_I8P
      do j = 1_I4P, tg_pl%n(2)
         do i = 1_I4P, tg_pl%n(1)
            bits = transfer(tg_pl%values(i, j), 0_I8P)
            hbits = ieor(hbits * 1099511628211_I8P + 1469598103934665603_I8P, bits)
         enddo
      enddo
      write(output_unit, '(A,Z16.16)') 'tg_slice_hash=', hbits
   endblock
   endsubroutine test_unstructured_ops_mms_and_tg

   subroutine test_unstructured_3d_streamlines_and_hooks(nfail)
   !< Test Marching Tetrahedra (analytic sphere + .vtp round-trip), boundary extraction, 2D/3D unstructured
   !< streamlines + tubes, script `plot 'case.vtu' mesh ...`, and `scene { ... }` DSL on unstructured meshes.
   use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
   integer(I4P), intent(inout)    :: nfail
   integer(I4P), parameter        :: NS = 24_I4P
   type(unstructured_mesh_object) :: um, um2d
   type(isosurface_object)        :: iso, iso_rt, bnd, tubes
   type(streamline_set)           :: sl2d
   type(streamline3d_set)         :: sl3d
   type(scene3d_object)           :: sc
   type(script_object)            :: scr
   real(R8P), allocatable         :: xyz(:,:), phi(:), u(:), v(:), w(:), xyz2(:,:), u2(:), v2(:)
   integer(I4P), allocatable      :: conn(:), cstart(:), ctypes(:), conn2(:), cstart2(:), ctypes2(:)
   integer(I4P)                   :: np, nc, i, j, k, idx, vv(8), ios, u_io, fsize
   integer(1), allocatable        :: raw_png(:)
   real(R8P)                      :: x, y, z, r_err, n_err, c_err, rad, p(3), nexp(3), seeds2(2, 2), seeds3(3, 2)
   real(R8P)                      :: end_err, exact_area
   character(len=:), allocatable  :: msg, dsl
   character(len=*), parameter    :: VTU_FILE  = 'foresight_unst_hook_test.vtu'
   character(len=*), parameter    :: VTP_FILE  = 'foresight_unst_iso_test.vtp'
   character(len=*), parameter    :: PNG_DSL   = 'foresight_unst_dsl_test.png'
   character(len=*), parameter    :: PNG_SCR   = 'foresight_unst_scr_test.png'
   character(len=*), parameter    :: PNG_DET   = 'foresight_unst_det_test.png'
   logical                        :: exists

   ! 1) Mixed hex/wedge/tet mesh on [-1.5, 1.5]^3 with analytic sphere phi = 1 - r^2
   np = (NS + 1_I4P)**3
   allocate(xyz(3, np), phi(np), u(np), v(np), w(np))
   idx = 0_I4P
   do k = 0_I4P, NS
      do j = 0_I4P, NS
         do i = 0_I4P, NS
            idx = idx + 1_I4P
            x = -1.5_R8P + 3.0_R8P * real(i, R8P) / real(NS, R8P)
            y = -1.5_R8P + 3.0_R8P * real(j, R8P) / real(NS, R8P)
            z = -1.5_R8P + 3.0_R8P * real(k, R8P) / real(NS, R8P)
            xyz(:, idx) = [x, y, z]
            phi(idx) = 1.0_R8P - (x * x + y * y + z * z)
            u(idx)   = -y
            v(idx)   =  x
            w(idx)   =  0.5_R8P
         enddo
      enddo
   enddo

   nc = (8_I4P + 2_I4P * 8_I4P + 6_I4P * (NS - 16_I4P)) * NS * NS
   allocate(ctypes(nc), cstart(nc + 1_I4P), conn(nc * 8_I4P))
   nc = 0_I4P ; idx = 1_I4P
   do k = 0_I4P, NS - 1_I4P
      do j = 0_I4P, NS - 1_I4P
         do i = 0_I4P, NS - 1_I4P
            vv(1) = vid3(i,     j,     k,     NS, NS)
            vv(2) = vid3(i + 1, j,     k,     NS, NS)
            vv(3) = vid3(i + 1, j + 1, k,     NS, NS)
            vv(4) = vid3(i,     j + 1, k,     NS, NS)
            vv(5) = vid3(i,     j,     k + 1, NS, NS)
            vv(6) = vid3(i + 1, j,     k + 1, NS, NS)
            vv(7) = vid3(i + 1, j + 1, k + 1, NS, NS)
            vv(8) = vid3(i,     j + 1, k + 1, NS, NS)
            if (i < 8_I4P) then
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_HEXAHEDRON
               conn(idx:idx + 7_I4P) = vv ; idx = idx + 8_I4P
            elseif (i < 16_I4P) then
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_WEDGE
               conn(idx:idx + 5_I4P) = [vv(1), vv(2), vv(3), vv(5), vv(6), vv(7)] ; idx = idx + 6_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_WEDGE
               conn(idx:idx + 5_I4P) = [vv(1), vv(3), vv(4), vv(5), vv(7), vv(8)] ; idx = idx + 6_I4P
            else
               ! 6-tet Kuhn triangulation: every face diagonal matches min-vertex-ID (100% conforming with wedges)
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [vv(1), vv(2), vv(3), vv(7)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [vv(1), vv(2), vv(7), vv(6)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [vv(1), vv(3), vv(4), vv(7)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [vv(1), vv(4), vv(8), vv(7)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [vv(1), vv(5), vv(6), vv(7)] ; idx = idx + 4_I4P
               nc = nc + 1_I4P ; cstart(nc) = idx ; ctypes(nc) = VTK_TETRA
               conn(idx:idx + 3_I4P) = [vv(1), vv(5), vv(7), vv(8)] ; idx = idx + 4_I4P
            endif
         enddo
      enddo
   enddo
   cstart(nc + 1_I4P) = idx
   call um%init(xyz, conn(1:idx - 1_I4P), cstart, ctypes, iostat=ios, iomsg=msg)
   call assert_true(ios == 0_I4P, 'sphere mixed mesh init', nfail)
   call um%set_point_field('phi', phi, iostat=ios, iomsg=msg)
   call um%set_point_field('u', u, iostat=ios, iomsg=msg)
   call um%set_point_field('v', v, iostat=ios, iomsg=msg)
   call um%set_point_field('w', w, iostat=ios, iomsg=msg)

   ! Marching Tetrahedra on analytic sphere r = 1
   call iso%extract_unstructured(um, 'phi', 0.0_R8P, ios, msg, color_expr='z', color_name='zcoord')
   call assert_true(ios == 0_I4P .and. iso%n_vertices > 200_I4P .and. iso%n_triangles > 400_I4P, &
                    'Marching Tetrahedra sphere extracted', nfail)
   r_err = 0.0_R8P ; n_err = 0.0_R8P ; c_err = 0.0_R8P
   do i = 1_I4P, iso%n_vertices
      p = iso%vertices(:, i)
      rad = sqrt(dot_product(p, p))
      r_err = max(r_err, abs(rad - 1.0_R8P))
      nexp = p / max(rad, 1.0e-30_R8P)
      n_err = max(n_err, sqrt(sum((iso%normals(:, i) - nexp)**2)))
      c_err = max(c_err, abs(iso%scalars(i) - p(3)))
   enddo
   write(output_unit, '(A,ES12.4,A,ES12.4,A,ES12.4)') 'mt_sphere_r_err=', r_err, ' n_err=', n_err, ' c_err=', c_err
   call assert_true(r_err <= 1.5e-2_R8P, 'Marching Tetrahedra sphere radius error <= 1.5e-2', nfail)
   call assert_true(n_err <= 2.0e-2_R8P, 'Marching Tetrahedra sphere normal error <= 2.0e-2', nfail)
   call assert_true(c_err <= 1.0e-12_R8P, 'Marching Tetrahedra secondary scalar exact <= 1e-12', nfail)

   ! .vtp round-trip
   call iso%write_vtp(VTP_FILE, ios, msg)
   call assert_true(ios == 0_I4P, 'Marching Tetrahedra write_vtp succeeds', nfail)
   call iso_rt%read_vtp(VTP_FILE, ios, msg)
   call assert_true(ios == 0_I4P .and. iso_rt%n_vertices == iso%n_vertices .and. &
                    iso_rt%n_triangles == iso%n_triangles, 'Marching Tetrahedra read_vtp round-trip matches', nfail)

   ! Exterior boundary extraction on [-1.5, 1.5]^3 (exact area = 6 * 3^2 = 54.0)
   call bnd%extract_boundary(um, ios, msg, expr='phi')
   exact_area = 6.0_R8P * 9.0_R8P
   call assert_true(ios == 0_I4P .and. bnd%n_triangles == 12_I4P * NS * NS, &
                    'extract_boundary exterior triangle count exact', nfail)
   call assert_true(abs(bnd%area() - exact_area) <= 1.0e-11_R8P, &
                    'extract_boundary surface area exact <= 1e-11', nfail)
   call assert_true(allocated(bnd%scalars) .and. size(bnd%scalars, kind=I4P) == bnd%n_vertices, &
                    'extract_boundary optional scalar evaluated', nfail)

   ! 2D unstructured streamlines on mixed tri/quad mesh with linear velocity (u=1, v=0.5)
   allocate(xyz2(3, 9), u2(9), v2(9))
   idx = 0_I4P
   do j = 0_I4P, 2_I4P
      do i = 0_I4P, 2_I4P
         idx = idx + 1_I4P
         xyz2(:, idx) = [real(i, R8P), real(j, R8P), 0.0_R8P]
         u2(idx) = 1.0_R8P
         v2(idx) = 0.5_R8P
      enddo
   enddo
   allocate(ctypes2(6), cstart2(7), conn2(22))
   ! Left column: 2 quads; right column: 4 triangles
   ctypes2 = [VTK_QUAD, VTK_QUAD, VTK_TRIANGLE, VTK_TRIANGLE, VTK_TRIANGLE, VTK_TRIANGLE]
   cstart2 = [1_I4P, 5_I4P, 9_I4P, 12_I4P, 15_I4P, 18_I4P, 21_I4P]
   conn2(1:20) = [1, 2, 5, 4,  4, 5, 8, 7,  2, 3, 6,  2, 6, 5,  5, 6, 9,  5, 9, 8]
   call um2d%init(xyz2, conn2(1:20), cstart2, ctypes2, iostat=ios, iomsg=msg)
   call um2d%set_point_field('u', u2, iostat=ios, iomsg=msg)
   call um2d%set_point_field('v', v2, iostat=ios, iomsg=msg)
   seeds2(:, 1) = [0.1_R8P, 0.2_R8P]
   seeds2(:, 2) = [0.1_R8P, 0.8_R8P]
   call trace_unstructured_streamlines(um2d, 'u', 'v', seeds2, sl2d, ios, msg, step=0.05_R8P, max_length=1.0_R8P)
   call assert_true(ios == 0_I4P .and. sl2d%count == 2_I4P, 'trace_unstructured_streamlines 2D count', nfail)
   if (sl2d%count == 2_I4P) then
      i = sl2d%starts(1) + sl2d%lengths(1) - 1_I4P
      end_err = hypot(sl2d%x(i) - (0.1_R8P + 1.0_R8P / sqrt(1.25_R8P)), &
                      sl2d%y(i) - (0.2_R8P + 0.5_R8P / sqrt(1.25_R8P)))
      call assert_true(end_err <= 1.0e-5_R8P, 'trace_unstructured_streamlines 2D analytic endpoint', nfail)
   endif

   ! 3D unstructured streamlines + streamtubes on helical flow (-y, x, 0.5)
   seeds3(:, 1) = [0.6_R8P, 0.0_R8P, -0.8_R8P]
   seeds3(:, 2) = [-0.6_R8P, 0.0_R8P, -0.8_R8P]
   call trace_unstructured_streamlines_3d(um, 'u', 'v', 'w', seeds3, sl3d, ios, msg, step=0.04_R8P, max_length=2.5_R8P)
   call assert_true(ios == 0_I4P .and. sl3d%count == 2_I4P .and. sl3d%length(1_I4P) > 1.5_R8P, &
                    'trace_unstructured_streamlines_3d helical flow', nfail)
   call streamlines_to_tubes(sl3d, 0.03_R8P, tubes, n_sides=8_I4P)
   call assert_true(tubes%n_triangles > 100_I4P, 'unstructured streamlines_to_tubes builds mesh', nfail)

   ! Write .vtu and test both `plot 'case.vtu' mesh ...` and `scene { ... }` DSL hooks
   call write_vtk_unstructured(VTU_FILE, um, ios, msg)
   call assert_true(ios == 0_I4P, 'write_vtk_unstructured for hook tests', nfail)

   call scr%init(PNG_SCR)
   call scr%run_text('set terminal png size 320,240'//new_line('a')// &
                     'set output "'//PNG_SCR//'"'//new_line('a')// &
                     'plot "'//VTU_FILE//'" mesh field "phi" slice z 0.0 points 64 with image', ios, msg)
   call assert_true(ios == 0_I4P, 'script plot unstructured .vtu slice succeeds', nfail)
   inquire(file=PNG_SCR, exist=exists, size=fsize)
   call assert_true(exists .and. fsize > 100_I4P, 'script unstructured .vtu PNG non-empty', nfail)

   dsl = 'scene {'//new_line('a')// &
         '  size 240 180'//new_line('a')// &
         '  camera pos 3.6 -3.2 2.4 focal 0 0 0 up 0 0 1 fov 32'//new_line('a')// &
         '  isosurface mesh "'//VTU_FILE//'" field "phi" level 0.0 color_field "z" palette "viridis"'//new_line('a')// &
         '  slice mesh "'//VTU_FILE//'" field "phi" axis z pos 0.0 palette "magma"'//new_line('a')// &
         '  boundary mesh "'//VTU_FILE//'" color "#808080"'//new_line('a')// &
         '  output "'//PNG_DSL//'"'//new_line('a')// &
         '}'
   call run_scene_dsl(dsl, ios, msg)
   call assert_true(ios == 0_I4P, 'scene DSL unstructured isosurface+slice succeeds', nfail)
   inquire(file=PNG_DSL, exist=exists, size=fsize)
   call assert_true(exists .and. fsize > 100_I4P, 'scene DSL unstructured PNG non-empty', nfail)

   ! Deterministic hash of rendered unstructured 3D scene PNG (checked 1T vs 8T)
   call sc%init(width=240_I4P, height=180_I4P, background='#f6f7f9', ssao=.true.)
   call sc%set_camera([3.6_R8P, -3.2_R8P, 2.4_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=32.0_R8P)
   call sc%add_isosurface(iso, palette='viridis')
   call sc%add_isosurface(tubes, palette='magma')
   call sc%save(PNG_DET, ios, msg)
   call assert_true(ios == 0_I4P, 'scene3d unstructured render succeeds', nfail)
   inquire(file=PNG_DET, exist=exists, size=fsize)
   if (exists .and. fsize > 8_I4P) then
      allocate(raw_png(fsize))
      open(newunit=u_io, file=PNG_DET, access='stream', form='unformatted', status='old', action='read')
      read(u_io) raw_png
      close(u_io)
      block
         integer(I8P) :: phash
         phash = 1469598103934665603_I8P
         do i = 1_I4P, fsize
            phash = ieor(phash, int(iand(int(raw_png(i), I4P), 255_I4P), I8P)) * 1099511628211_I8P
         enddo
         write(output_unit, '(A,Z16.16)') 'unst_render_png_hash=', phash
      endblock
   else
      call assert_true(.false., 'scene3d unstructured PNG exists', nfail)
   endif

   ! Clean temporary test files
   call remove_tmp(VTU_FILE)
   call remove_tmp(VTP_FILE)
   call remove_tmp(PNG_DSL)
   call remove_tmp(PNG_SCR)
   call remove_tmp(PNG_DET)
   endsubroutine test_unstructured_3d_streamlines_and_hooks

   subroutine remove_tmp(path)
   character(len=*), intent(in) :: path
   integer(I4P)                 :: u, ios
   logical                      :: ex

   inquire(file=path, exist=ex)
   if (ex) then
      open(newunit=u, file=path, status='old', iostat=ios)
      if (ios == 0_I4P) close(u, status='delete', iostat=ios)
   endif
   endsubroutine remove_tmp
endprogram foresight_unstructured_test
