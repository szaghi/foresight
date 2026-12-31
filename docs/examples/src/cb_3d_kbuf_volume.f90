!run cb_3d_kbuf_volume cb_3d_kbuf_volume
program cb_3d_kbuf_volume
!< Cookbook: nested translucent isosurface shells + embedded FP32 shock volume + opaque body via K-buffer compositing.
use foresight, only : I4P, R4P, R8P, isosurface_object, scene3d_object, surface_object, transfer_function_object, volume_object

implicit none
integer(I4P), parameter       :: N = 64_I4P, NG = 36_I4P
type(volume_object)           :: vol
type(transfer_function_object):: tf
type(isosurface_object)       :: iso_in, iso_out
type(surface_object)          :: core
type(scene3d_object)          :: sc
real(R8P), allocatable        :: f(:,:,:), tv(:,:,:)
real(R8P)                     :: x, y, z, r, dx
integer(I4P)                  :: i, j, k, ios
character(len=:), allocatable :: msg

dx = 2.6_R8P / real(N, R8P)
call vol%init(N, N, N, [-1.3_R8P, -1.3_R8P, -1.3_R8P], [dx, dx, dx])
do k = 1_I4P, N
   z = -1.3_R8P + (real(k, R8P) - 0.5_R8P) * dx
   do j = 1_I4P, N
      y = -1.3_R8P + (real(j, R8P) - 0.5_R8P) * dx
      do i = 1_I4P, N
         x = -1.3_R8P + (real(i, R8P) - 0.5_R8P) * dx
         r = sqrt(x * x + y * y + z * z)
         vol%v(i, j, k) = real(exp(-14.0_R8P * (r - 0.72_R8P)**2), R4P)
      enddo
   enddo
enddo
call tf%init(palette='inferno', unit_distance=0.10_R8P)
call tf%set_piecewise([0.0_R8P, 0.12_R8P, 0.55_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.40_R8P, 0.90_R8P])

allocate(f(NG, NG, NG))
do k = 1_I4P, NG
   z = -1.3_R8P + 2.6_R8P * real(k - 1_I4P, R8P) / real(NG - 1_I4P, R8P)
   do j = 1_I4P, NG
      y = -1.3_R8P + 2.6_R8P * real(j - 1_I4P, R8P) / real(NG - 1_I4P, R8P)
      do i = 1_I4P, NG
         x = -1.3_R8P + 2.6_R8P * real(i - 1_I4P, R8P) / real(NG - 1_I4P, R8P)
         f(i, j, k) = sqrt(x * x + y * y + z * z) - 0.08_R8P * sin(3.0_R8P * x) * cos(3.0_R8P * y)
      enddo
   enddo
enddo
call iso_in%extract_grid(f, [-1.3_R8P, -1.3_R8P, -1.3_R8P], &
                         [2.6_R8P / real(NG - 1_I4P, R8P), 2.6_R8P / real(NG - 1_I4P, R8P), 2.6_R8P / real(NG - 1_I4P, R8P)], &
                         0.48_R8P)
call iso_out%extract_grid(f, [-1.3_R8P, -1.3_R8P, -1.3_R8P], &
                          [2.6_R8P / real(NG - 1_I4P, R8P), 2.6_R8P / real(NG - 1_I4P, R8P), 2.6_R8P / real(NG - 1_I4P, R8P)], &
                          1.02_R8P)
call make_box_tris([-0.24_R8P, -0.24_R8P, -0.24_R8P], [0.24_R8P, 0.24_R8P, 0.24_R8P], tv)
call core%set_triangles(tv, ios, msg)

!region scene
call sc%init(width=800_I4P, height=560_I4P, background='#0f172a', ssao=.true., ssaa=.true.)
call sc%set_camera([2.9_R8P, -2.5_R8P, 1.9_R8P], [0.0_R8P, 0.0_R8P, 0.0_R8P], fov_deg=34.0_R8P)
call sc%add_surface(core, color='#cbd5e1')
call sc%add_isosurface(iso_in,  color='#38bdf8', opacity=0.52_R8P)
call sc%add_isosurface(iso_out, color='#f59e0b', opacity=0.22_R8P)
call sc%add_volume(vol, tf, sample_step=0.45_R8P, use_fp32=.true., v_range=[0.0_R8P, 1.0_R8P], &
                   cutaway=.true., cutaway_angle=85.0_R8P, cutaway_bow_only=.false.)
call sc%set_triad(on=.true., corner='bl', size_px=54.0_R8P)
call sc%save('cb_3d_kbuf_volume.png', ios, msg)
!endregion scene
call sc%free()
if (ios /= 0_I4P) error stop msg

contains
   subroutine make_box_tris(lo, hi, tv)
   real(R8P),              intent(in)  :: lo(3), hi(3)
   real(R8P), allocatable, intent(out) :: tv(:,:,:)
   real(R8P)                           :: c(3, 8)
   integer(I4P), parameter             :: idx(3, 12) = reshape([ &
      1,2,3, 1,3,4, 5,7,6, 5,8,7, 1,5,6, 1,6,2, 4,3,7, 4,7,8, 1,4,8, 1,8,5, 2,6,7, 2,7,3], [3, 12])
   integer(I4P)                        :: t
   c(:, 1) = [lo(1), lo(2), lo(3)] ; c(:, 2) = [hi(1), lo(2), lo(3)]
   c(:, 3) = [hi(1), hi(2), lo(3)] ; c(:, 4) = [lo(1), hi(2), lo(3)]
   c(:, 5) = [lo(1), lo(2), hi(3)] ; c(:, 6) = [hi(1), lo(2), hi(3)]
   c(:, 7) = [hi(1), hi(2), hi(3)] ; c(:, 8) = [lo(1), hi(2), hi(3)]
   allocate(tv(3, 3, 12))
   do t = 1_I4P, 12_I4P
      tv(:, 1, t) = c(:, idx(1, t)) ; tv(:, 2, t) = c(:, idx(2, t)) ; tv(:, 3, t) = c(:, idx(3, t))
   enddo
   endsubroutine make_box_tris
endprogram cb_3d_kbuf_volume
