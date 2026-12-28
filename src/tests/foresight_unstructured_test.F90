!< Tests for foresight_unstructured: VTK cell types, point location, linear interpolation, BVH parity, and tet decomposition.
program foresight_unstructured_test
use, intrinsic :: iso_fortran_env, only : error_unit, output_unit
use foresight, only : I4P, I8P, R8P, VTK_HEXAHEDRON, VTK_PYRAMID, VTK_QUAD, VTK_TETRA, VTK_TRIANGLE, VTK_WEDGE, &
                      unstructured_mesh_object

implicit none
integer(I4P) :: failed

failed = 0_I4P
call test_2d_mixed_cells(failed)
call test_3d_all_cell_types(failed)
call test_bvh_vs_bruteforce_1000(failed)
call test_tet_decomposition_conformity(failed)
call test_metadata_and_validation(failed)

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
endprogram foresight_unstructured_test
