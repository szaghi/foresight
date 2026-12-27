!< foresight_surface_test: ASCII/binary STL, 2D .loop, plane cuts, meridian profiles, BVH vs brute-force distance (10k pts),
!< inside/outside masks, and ADAM IRIS fig-256..261 assets when present.
program foresight_surface_test
!< foresight_surface_test: verifies foresight_surface (D3=B).
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight_surface, only : surface_object
use penf, only : I2P, I4P, I8P, R4P, R8P

implicit none
logical      :: ok(7)
integer(I4P) :: i

ok = .false.
ok(1) = test_ascii_stl_cube()
ok(2) = test_binary_stl_bvh_10k()
ok(3) = test_2d_loop_and_mask()
ok(4) = test_cone_cylinder_meridian()
ok(5) = test_adam_iris_assets()
ok(6) = test_projected_silhouette()
ok(7) = test_error_handling()

do i = 1_I4P, size(ok, kind=I4P)
   if (.not. ok(i)) write(output_unit, '(A,I0,A)') 'foresight_surface_test: check ', i, ' failed'
enddo
write(output_unit, '(A,7L2)') 'foresight_surface checks:', ok
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(ok)
if (.not. all(ok)) error stop 'foresight_surface_test failed'

contains
   subroutine delete_file(path)
   character(len=*), intent(in) :: path
   integer(I4P)                 :: u, ios

   open(newunit=u, file=path, status='old', iostat=ios)
   if (ios == 0_I4P) close(u, status='delete')
   endsubroutine delete_file

   pure function brute_distance(surf, p) result(d)
   type(surface_object), intent(in) :: surf
   real(R8P),            intent(in) :: p(3)
   real(R8P)                        :: d, best2, d2
   integer(I4P)                     :: t

   best2 = huge(1.0_R8P)
   do t = 1_I4P, surf%n_triangles
      d2 = tri_dist2(p, surf%v(:, 1, t), surf%v(:, 2, t), surf%v(:, 3, t))
      if (d2 < best2) best2 = d2
   enddo
   d = sqrt(max(best2, 0.0_R8P))
   endfunction brute_distance

   pure function tri_dist2(p, a, b, c) result(d2)
   real(R8P), intent(in) :: p(3), a(3), b(3), c(3)
   real(R8P)             :: d2, ab(3), ac(3), ap(3), bp(3), cp(3)
   real(R8P)             :: d1, d2v, d3, d4, d5, d6, vc, vb, va, v, w, denom, cl(3), df(3)

   ab = b - a ; ac = c - a ; ap = p - a
   d1 = dot_product(ab, ap) ; d2v = dot_product(ac, ap)
   if (d1 <= 0.0_R8P .and. d2v <= 0.0_R8P) then
      cl = a
   else
      bp = p - b
      d3 = dot_product(ab, bp) ; d4 = dot_product(ac, bp)
      if (d3 >= 0.0_R8P .and. d4 <= d3) then
         cl = b
      else
         vc = d1 * d4 - d3 * d2v
         if (vc <= 0.0_R8P .and. d1 >= 0.0_R8P .and. d3 <= 0.0_R8P) then
            cl = a + (d1 / (d1 - d3)) * ab
         else
            cp = p - c
            d5 = dot_product(ab, cp) ; d6 = dot_product(ac, cp)
            if (d6 >= 0.0_R8P .and. d5 <= d6) then
               cl = c
            else
               vb = d5 * d2v - d1 * d6
               if (vb <= 0.0_R8P .and. d2v >= 0.0_R8P .and. d6 <= 0.0_R8P) then
                  cl = a + (d2v / (d2v - d6)) * ac
               else
                  va = d3 * d6 - d5 * d4
                  if (va <= 0.0_R8P .and. (d4 - d3) >= 0.0_R8P .and. (d5 - d6) >= 0.0_R8P) then
                     cl = b + ((d4 - d3) / ((d4 - d3) + (d5 - d6))) * (c - b)
                  else
                     denom = 1.0_R8P / (va + vb + vc)
                     v = vb * denom ; w = vc * denom
                     cl = a + ab * v + ac * w
                  endif
               endif
            endif
         endif
      endif
   endif
   df = p - cl
   d2 = dot_product(df, df)
   endfunction tri_dist2

   subroutine write_binary_stl(path, v)
   character(len=*), intent(in) :: path
   real(R8P),        intent(in) :: v(:,:,:)
   integer(I4P)                 :: u, n, t
   character(len=80)            :: hdr
   real(R4P)                    :: fn(3), fv(3, 3)
   integer(I2P)                 :: attr

   hdr = 'foresight binary stl test'
   n = size(v, 3, kind=I4P)
   fn = 0.0_R4P
   attr = 0_I2P
   open(newunit=u, file=path, access='stream', form='unformatted', action='write', status='replace')
   write(u) hdr, n
   do t = 1_I4P, n
      fv = real(v(:, :, t), R4P)
      write(u) fn, fv, attr
   enddo
   close(u)
   endsubroutine write_binary_stl

   logical function test_ascii_stl_cube()
   type(surface_object)          :: s
   integer(I4P)                  :: u, ios, k
   character(len=:), allocatable :: msg
   real(R8P),        allocatable :: segs(:,:,:)
   real(R8P)                     :: perim
   real(R8P), parameter          :: CUBE(3, 3, 12) = reshape([ &
      0.0_R8P,0.0_R8P,0.0_R8P, 1.0_R8P,1.0_R8P,0.0_R8P, 1.0_R8P,0.0_R8P,0.0_R8P, &
      0.0_R8P,0.0_R8P,0.0_R8P, 0.0_R8P,1.0_R8P,0.0_R8P, 1.0_R8P,1.0_R8P,0.0_R8P, &
      0.0_R8P,0.0_R8P,1.0_R8P, 1.0_R8P,0.0_R8P,1.0_R8P, 1.0_R8P,1.0_R8P,1.0_R8P, &
      0.0_R8P,0.0_R8P,1.0_R8P, 1.0_R8P,1.0_R8P,1.0_R8P, 0.0_R8P,1.0_R8P,1.0_R8P, &
      0.0_R8P,0.0_R8P,0.0_R8P, 1.0_R8P,0.0_R8P,0.0_R8P, 1.0_R8P,0.0_R8P,1.0_R8P, &
      0.0_R8P,0.0_R8P,0.0_R8P, 1.0_R8P,0.0_R8P,1.0_R8P, 0.0_R8P,0.0_R8P,1.0_R8P, &
      0.0_R8P,1.0_R8P,0.0_R8P, 1.0_R8P,1.0_R8P,1.0_R8P, 1.0_R8P,1.0_R8P,0.0_R8P, &
      0.0_R8P,1.0_R8P,0.0_R8P, 0.0_R8P,1.0_R8P,1.0_R8P, 1.0_R8P,1.0_R8P,1.0_R8P, &
      0.0_R8P,0.0_R8P,0.0_R8P, 0.0_R8P,0.0_R8P,1.0_R8P, 0.0_R8P,1.0_R8P,1.0_R8P, &
      0.0_R8P,0.0_R8P,0.0_R8P, 0.0_R8P,1.0_R8P,1.0_R8P, 0.0_R8P,1.0_R8P,0.0_R8P, &
      1.0_R8P,0.0_R8P,0.0_R8P, 1.0_R8P,1.0_R8P,1.0_R8P, 1.0_R8P,0.0_R8P,1.0_R8P, &
      1.0_R8P,0.0_R8P,0.0_R8P, 1.0_R8P,1.0_R8P,0.0_R8P, 1.0_R8P,1.0_R8P,1.0_R8P ], [3, 3, 12])

   test_ascii_stl_cube = .false.
   open(newunit=u, file='surf_cube.stl', action='write', status='replace')
   write(u, '(A)') 'solid cube'
   do k = 1_I4P, 12_I4P
      write(u, '(A)') '  facet normal 0 0 0'
      write(u, '(A)') '    outer loop'
      write(u, '(A,3ES22.14)') '      vertex ', CUBE(:, 1, k)
      write(u, '(A,3ES22.14)') '      vertex ', CUBE(:, 2, k)
      write(u, '(A,3ES22.14)') '      vertex ', CUBE(:, 3, k)
      write(u, '(A)') '    endloop'
      write(u, '(A)') '  endfacet'
   enddo
   write(u, '(A)') 'endsolid cube'
   close(u)

   call s%load('surf_cube.stl', ios, msg)
   call delete_file('surf_cube.stl')
   if (ios /= 0_I4P) return
   call s%plane_cut(3_I4P, 0.5_R8P, segs)
   perim = 0.0_R8P
   do k = 1_I4P, size(segs, 3, kind=I4P)
      perim = perim + norm2(segs(:, 2, k) - segs(:, 1, k))
   enddo
   test_ascii_stl_cube = s%n_triangles == 12_I4P .and. s%inside([0.5_R8P, 0.5_R8P, 0.5_R8P]) .and. &
                         .not. s%inside([1.5_R8P, 0.5_R8P, 0.5_R8P]) .and. &
                         abs(s%signed_distance([0.5_R8P, 0.5_R8P, 0.5_R8P]) + 0.5_R8P) <= 1.0e-14_R8P .and. &
                         abs(s%signed_distance([1.25_R8P, 0.5_R8P, 0.5_R8P]) - 0.25_R8P) <= 1.0e-14_R8P .and. &
                         abs(s%unsigned_distance([2.0_R8P, 2.0_R8P, 2.0_R8P]) - sqrt(3.0_R8P)) <= 1.0e-14_R8P .and. &
                         abs(perim - 4.0_R8P) <= 1.0e-12_R8P
   endfunction test_ascii_stl_cube

   logical function test_binary_stl_bvh_10k()
   ! Build a triangulated sphere (~512 triangles), save as binary STL, reload, and compare BVH distance vs brute force
   ! on 10,000 deterministic points!
   type(surface_object)          :: s
   integer(I4P), parameter       :: NTH = 16_I4P, NPH = 16_I4P
   real(R8P),    parameter       :: PI = acos(-1.0_R8P)
   real(R8P)                     :: v(3, 3, 2 * NTH * NPH), th0, th1, ph0, ph1
   real(R8P)                     :: p00(3), p10(3), p01(3), p11(3), q(3), dbvh, dbr, worst
   integer(I4P)                  :: it, ip, t, k, ios
   integer(I8P)                  :: seed
   character(len=:), allocatable :: msg

   test_binary_stl_bvh_10k = .false.
   t = 0_I4P
   do it = 1_I4P, NTH
      th0 = PI * real(it - 1_I4P, R8P) / real(NTH, R8P)
      th1 = PI * real(it, R8P) / real(NTH, R8P)
      do ip = 1_I4P, NPH
         ph0 = 2.0_R8P * PI * real(ip - 1_I4P, R8P) / real(NPH, R8P)
         ph1 = 2.0_R8P * PI * real(ip, R8P) / real(NPH, R8P)
         p00 = [sin(th0) * cos(ph0), sin(th0) * sin(ph0), cos(th0)]
         p10 = [sin(th1) * cos(ph0), sin(th1) * sin(ph0), cos(th1)]
         p01 = [sin(th0) * cos(ph1), sin(th0) * sin(ph1), cos(th0)]
         p11 = [sin(th1) * cos(ph1), sin(th1) * sin(ph1), cos(th1)]
         t = t + 1_I4P ; v(:, 1, t) = p00 ; v(:, 2, t) = p10 ; v(:, 3, t) = p11
         t = t + 1_I4P ; v(:, 1, t) = p00 ; v(:, 2, t) = p11 ; v(:, 3, t) = p01
      enddo
   enddo
   call write_binary_stl('surf_sphere.stl', v)
   call s%load('surf_sphere.stl', ios, msg)
   call delete_file('surf_sphere.stl')
   if (ios /= 0_I4P) return

   worst = 0.0_R8P
   seed = 1234567_I8P
   do k = 1_I4P, 10000_I4P
      seed = mod(1103515245_I8P * seed + 12345_I8P, 2147483647_I8P)
      q(1) = -2.0_R8P + 4.0_R8P * real(seed, R8P) / 2147483647.0_R8P
      seed = mod(1103515245_I8P * seed + 12345_I8P, 2147483647_I8P)
      q(2) = -2.0_R8P + 4.0_R8P * real(seed, R8P) / 2147483647.0_R8P
      seed = mod(1103515245_I8P * seed + 12345_I8P, 2147483647_I8P)
      q(3) = -2.0_R8P + 4.0_R8P * real(seed, R8P) / 2147483647.0_R8P
      dbvh = s%unsigned_distance(q)
      dbr = brute_distance(s, q)
      worst = max(worst, abs(dbvh - dbr))
   enddo
   test_binary_stl_bvh_10k = s%n_triangles == 2_I4P * NTH * NPH .and. worst <= 1.0e-14_R8P .and. &
                             s%inside([0.0_R8P, 0.0_R8P, 0.0_R8P]) .and. .not. s%inside([1.5_R8P, 0.0_R8P, 0.0_R8P])
   endfunction test_binary_stl_bvh_10k

   logical function test_2d_loop_and_mask()
   type(surface_object)          :: s
   integer(I4P)                  :: u, ios, i
   character(len=:), allocatable :: msg
   real(R8P)                     :: gx(5), gy(5)
   logical                       :: msk(5, 5)

   test_2d_loop_and_mask = .false.
   open(newunit=u, file='surf_box.loop', action='write', status='replace')
   write(u, '(A)') '# unit square'
   write(u, '(A)') '0.0 0.0'
   write(u, '(A)') '1.0 0.0'
   write(u, '(A)') '1.0 1.0'
   write(u, '(A)') '0.0 1.0'
   close(u)

   call s%load('surf_box.loop', ios, msg)
   call delete_file('surf_box.loop')
   if (ios /= 0_I4P) return
   gx = [-0.5_R8P, 0.05_R8P, 0.5_R8P, 1.05_R8P, 1.5_R8P]
   gy = gx
   call s%mask_grid(gx, gy, 3_I4P, 0.0_R8P, 0.1_R8P, msk)
   test_2d_loop_and_mask = s%is_2d .and. s%n_loops == 1_I4P .and. &
                           s%inside([0.5_R8P, 0.5_R8P, 0.0_R8P]) .and. .not. s%inside([1.5_R8P, 0.5_R8P, 0.0_R8P]) .and. &
                           abs(s%signed_distance([0.5_R8P, 0.2_R8P, 0.0_R8P]) + 0.2_R8P) <= 1.0e-14_R8P .and. &
                           abs(s%signed_distance([1.3_R8P, 0.5_R8P, 0.0_R8P]) - 0.3_R8P) <= 1.0e-14_R8P .and. &
                           msk(3, 3) .and. msk(4, 3) .and. .not. msk(5, 3) .and. .not. msk(1, 1)
   i = count(msk)
   test_2d_loop_and_mask = test_2d_loop_and_mask .and. i == 9_I4P
   endfunction test_2d_loop_and_mask

   logical function test_cone_cylinder_meridian()
   ! Revolved cone-cylinder (semi-angle 12.5 deg, R=0.5, x in [0, 4.695]): verify plane_cut(z=0) recovers exact radius
   ! to <= 1e-6!
   type(surface_object)          :: s
   integer(I4P), parameter       :: NPH = 64_I4P
   real(R8P),    parameter       :: PI = acos(-1.0_R8P), R = 0.5_R8P
   real(R8P)                     :: lc, xe, ph0, ph1, v(3, 3, 4 * NPH), worst, x, y, r_exact
   real(R8P),    allocatable     :: segs(:,:,:)
   integer(I4P)                  :: ip, t, k, ios
   character(len=:), allocatable :: msg

   test_cone_cylinder_meridian = .false.
   lc = R / tan(12.5_R8P * PI / 180.0_R8P)
   xe = lc + 2.44_R8P
   t = 0_I4P
   do ip = 1_I4P, NPH
      ph0 = 2.0_R8P * PI * real(ip - 1_I4P, R8P) / real(NPH, R8P)
      ph1 = 2.0_R8P * PI * real(ip, R8P) / real(NPH, R8P)
      ! Cone tip -> shoulder
      t = t + 1_I4P
      v(:, 1, t) = [0.0_R8P, 0.0_R8P, 0.0_R8P]
      v(:, 2, t) = [lc, R * cos(ph0), R * sin(ph0)]
      v(:, 3, t) = [lc, R * cos(ph1), R * sin(ph1)]
      ! Cylinder body (2 tris)
      t = t + 1_I4P
      v(:, 1, t) = [lc, R * cos(ph0), R * sin(ph0)]
      v(:, 2, t) = [xe, R * cos(ph0), R * sin(ph0)]
      v(:, 3, t) = [xe, R * cos(ph1), R * sin(ph1)]
      t = t + 1_I4P
      v(:, 1, t) = [lc, R * cos(ph0), R * sin(ph0)]
      v(:, 2, t) = [xe, R * cos(ph1), R * sin(ph1)]
      v(:, 3, t) = [lc, R * cos(ph1), R * sin(ph1)]
      ! Flat base
      t = t + 1_I4P
      v(:, 1, t) = [xe, 0.0_R8P, 0.0_R8P]
      v(:, 2, t) = [xe, R * cos(ph1), R * sin(ph1)]
      v(:, 3, t) = [xe, R * cos(ph0), R * sin(ph0)]
   enddo
   call s%set_triangles(v, ios, msg)
   if (ios /= 0_I4P) return
   call s%plane_cut(3_I4P, 0.0_R8P, segs)
   if (size(segs, 3) < 4) return
   worst = 0.0_R8P
   do k = 1_I4P, size(segs, 3, kind=I4P)
      x = 0.5_R8P * (segs(1, 1, k) + segs(1, 2, k))
      y = abs(0.5_R8P * (segs(2, 1, k) + segs(2, 2, k)))
      if (abs(x - xe) < 1.0e-9_R8P) cycle ! flat base
      if (x <= lc) then
         r_exact = R * x / lc
      else
         r_exact = R
      endif
      worst = max(worst, abs(y - r_exact))
   enddo
   test_cone_cylinder_meridian = worst <= 1.0e-6_R8P
   endfunction test_cone_cylinder_meridian

   logical function test_adam_iris_assets()
   ! Verify ADAM's actual fig-256 .loop and fig-257..261 binary STLs when ~/fortran/adam is present locally.
   type(surface_object)          :: s
   logical                       :: ex
   integer(I4P)                  :: ios, f, k
   integer(I8P)                  :: seed
   character(len=:), allocatable :: msg
   real(R8P),        allocatable :: segs(:,:,:)
   real(R8P)                     :: q(3), worst, dbvh, dbr, x, y, r_ref, lc
   real(R8P), parameter          :: PI = acos(-1.0_R8P), R = 0.5_R8P
   character(len=*), parameter   :: BASE = '/home/stefano/fortran/adam/iris/figures/'
   character(len=7), parameter   :: FIGS(5) = ['fig-257', 'fig-258', 'fig-259', 'fig-260', 'fig-261']

   test_adam_iris_assets = .true.
   inquire(file=BASE//'fig-256/inputs/wedge-plate.loop', exist=ex)
   if (.not. ex) return ! CI without ~/fortran/adam: self-contained checks 1-4 already verified everything

   ! fig-256 .loop
   call s%load(BASE//'fig-256/inputs/wedge-plate.loop', ios, msg)
   if (ios /= 0_I4P .or. .not. s%is_2d .or. s%n_loops /= 1_I4P .or. size(s%loop_xy, 2) /= 5) then
      test_adam_iris_assets = .false.
      return
   endif
   if (.not. s%inside([10.0_R8P, 0.0_R8P, 0.0_R8P]) .or. s%inside([-1.0_R8P, 0.0_R8P, 0.0_R8P])) then
      test_adam_iris_assets = .false.
      return
   endif

   ! fig-257..261 binary STLs
   do f = 1_I4P, 5_I4P
      call s%load(BASE//FIGS(f)//'/inputs/body.stl', ios, msg)
      if (ios /= 0_I4P .or. s%n_triangles < 100_I4P) then
         test_adam_iris_assets = .false.
         return
      endif
      call s%plane_cut(3_I4P, 0.0_R8P, segs)
      if (size(segs, 3) < 4) then
         test_adam_iris_assets = .false.
         return
      endif
      ! Check fig-259 cone-cylinder meridian radius exactness (semi-vertex 12.5 deg, R = 0.5)
      if (f == 3_I4P) then
         lc = R / tan(12.5_R8P * PI / 180.0_R8P)
         worst = 0.0_R8P
         do k = 1_I4P, size(segs, 3, kind=I4P)
            x = 0.5_R8P * (segs(1, 1, k) + segs(1, 2, k))
            y = abs(0.5_R8P * (segs(2, 1, k) + segs(2, 2, k)))
            if (x > 0.05_R8P .and. x < lc - 0.05_R8P) then
               r_ref = R * x / lc
               worst = max(worst, abs(y - r_ref))
            elseif (x > lc + 0.05_R8P .and. x < s%hi(1) - 0.05_R8P) then
               worst = max(worst, abs(y - R))
            endif
         enddo
         if (worst > 1.0e-5_R8P) then
            write(output_unit, '(A,ES12.4)') 'fig-259 meridian error: ', worst
            test_adam_iris_assets = .false.
            return
         endif
      endif
      ! Verify BVH vs brute-force on fig-260 (4,032 triangles) across 1,000 points (10k already done in check 2)
      if (f == 4_I4P) then
         worst = 0.0_R8P
         seed = 98765_I8P
         do k = 1_I4P, 1000_I4P
            seed = mod(1103515245_I8P * seed + 12345_I8P, 2147483647_I8P)
            q(1) = s%lo(1) - 0.5_R8P + (s%hi(1) - s%lo(1) + 1.0_R8P) * real(seed, R8P) / 2147483647.0_R8P
            seed = mod(1103515245_I8P * seed + 12345_I8P, 2147483647_I8P)
            q(2) = s%lo(2) - 0.5_R8P + (s%hi(2) - s%lo(2) + 1.0_R8P) * real(seed, R8P) / 2147483647.0_R8P
            seed = mod(1103515245_I8P * seed + 12345_I8P, 2147483647_I8P)
            q(3) = s%lo(3) - 0.5_R8P + (s%hi(3) - s%lo(3) + 1.0_R8P) * real(seed, R8P) / 2147483647.0_R8P
            dbvh = s%unsigned_distance(q)
            dbr = brute_distance(s, q)
            worst = max(worst, abs(dbvh - dbr))
         enddo
         if (worst > 1.0e-13_R8P) then
            write(output_unit, '(A,ES12.4)') 'fig-260 BVH diff: ', worst
            test_adam_iris_assets = .false.
            return
         endif
      endif
   enddo
   endfunction test_adam_iris_assets

   logical function test_projected_silhouette()
   type(surface_object)          :: s
   real(R8P)                     :: v(3, 3, 1)
   real(R8P), allocatable        :: t2(:,:,:)
   integer(I4P)                  :: ios
   character(len=:), allocatable :: msg

   v(:, 1, 1) = [0.0_R8P, 1.0_R8P, 2.0_R8P]
   v(:, 2, 1) = [3.0_R8P, 4.0_R8P, 5.0_R8P]
   v(:, 3, 1) = [6.0_R8P, 7.0_R8P, 8.0_R8P]
   call s%set_triangles(v, ios, msg)
   call s%projected_triangles([1_I4P, 3_I4P], t2)
   test_projected_silhouette = ios == 0_I4P .and. all(shape(t2) == [2, 3, 1]) .and. &
                               abs(t2(1, 2, 1) - 3.0_R8P) == 0.0_R8P .and. abs(t2(2, 2, 1) - 5.0_R8P) == 0.0_R8P
   endfunction test_projected_silhouette

   logical function test_error_handling()
   type(surface_object)          :: s
   integer(I4P)                  :: ios1, ios2
   character(len=:), allocatable :: msg1, msg2

   call s%load('does_not_exist.stl', ios1, msg1)
   call s%load('does_not_exist.loop', ios2, msg2)
   test_error_handling = ios1 /= 0_I4P .and. index(msg1, 'no such file') > 0 .and. &
                         ios2 /= 0_I4P .and. index(msg2, 'no such file') > 0
   endfunction test_error_handling
endprogram foresight_surface_test
