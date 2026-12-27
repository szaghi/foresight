program cb_transient
!run cb_transient cb_transient
use foresight, only : batch_manifest_object, discover_checkpoints, encode_animation, ensure_directory, frame_filename, &
                      mesh_object, render_transient_script, write_vtk, I4P, I8P, R8P
use foresight_mesh_xh5f, only : FILE_NAME_LEN
implicit none
integer(I4P), parameter :: NX = 48_I4P, NY = 32_I4P, NZ = 2_I4P, NF = 20_I4P
real(R8P),    parameter :: PI = acos(-1.0_R8P)
type(mesh_object)       :: mesh
real(R8P), allocatable  :: vor(:,:,:)
character(len=FILE_NAME_LEN), allocatable :: files(:)
integer(I8P), allocatable :: iters(:)
real(R8P),    allocatable :: times(:)
type(batch_manifest_object) :: man
integer(I4P)            :: s, i, j, k, ios
real(R8P)               :: t, x, y, v1, v2, v3, xc1, xc2, xc3
character(len=:), allocatable :: msg, script
character(len=1), parameter :: nl = new_line('a')

call ensure_directory('cb_transient_ckpts', ios, msg)
if (ios /= 0_I4P) error stop msg
allocate(vor(NX, NY, NZ))
do s = 1_I4P, NF
   t = 0.25_R8P * real(s - 1_I4P, R8P)
   xc1 = mod(0.4_R8P * t + 0.5_R8P, 4.0_R8P) - 1.5_R8P
   xc2 = mod(0.4_R8P * t + 1.8_R8P, 4.0_R8P) - 1.5_R8P
   xc3 = mod(0.4_R8P * t + 3.1_R8P, 4.0_R8P) - 1.5_R8P
   do k = 1_I4P, NZ
      do j = 1_I4P, NY
         y = -1.2_R8P + 2.4_R8P * (real(j, R8P) - 0.5_R8P) / real(NY, R8P)
         do i = 1_I4P, NX
            x = -1.5_R8P + 4.0_R8P * (real(i, R8P) - 0.5_R8P) / real(NX, R8P)
            v1 =  1.0_R8P * exp(-((x - xc1)**2 + (y - 0.32_R8P)**2) / 0.14_R8P)
            v2 = -1.0_R8P * exp(-((x - xc2)**2 + (y + 0.32_R8P)**2) / 0.14_R8P)
            v3 =  0.9_R8P * exp(-((x - xc3)**2 + (y - 0.28_R8P)**2) / 0.14_R8P)
            vor(i, j, k) = v1 + v2 + v3
         enddo
      enddo
   enddo
   call mesh%init(1_I4P, ['omega_z'], time=t, iteration=int(s * 50_I4P, I8P))
   call mesh%set_block(1_I4P, 'b1', [-1.5_R8P, -1.2_R8P, -0.1_R8P], &
                       [4.0_R8P / real(NX, R8P), 2.4_R8P / real(NY, R8P), 0.2_R8P / real(NZ, R8P)], &
                       [NX, NY, NZ], iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) error stop msg
   call mesh%set_field(1_I4P, 'omega_z', vor, ios, msg)
   if (ios /= 0_I4P) error stop msg
   call write_vtk(frame_filename('cb_transient_ckpts', 'wake', s * 50_I4P, 'vti'), mesh, ios, msg)
   if (ios /= 0_I4P) error stop msg
enddo

call discover_checkpoints('cb_transient_ckpts/wake', files, iters, times, ios, msg)
if (ios /= 0_I4P) error stop msg
do s = 1_I4P, size(times)
   times(s) = 0.25_R8P * real(s - 1_I4P, R8P)
enddo

script = 'set terminal png size 420,260'//nl// &
         'set palette vik'//nl// &
         'set cbrange [-1:1]'//nl// &
         'set xlabel "x / D"'//nl// &
         'set ylabel "y / D"'//nl// &
         'set title "Von Karman wake  step {{ITERATION}}  t = {{TIME}}"'//nl// &
         'plot "{{FILE}}" mesh field "omega_z" slice z 0.0 with image'
call render_transient_script(script, 'cb_transient_frames', 'frame', files, iters, times, man, ios, msg)
if (ios /= 0_I4P) error stop msg
call encode_animation('cb_transient_frames', 'frame', 'cb_transient.gif', ios, msg, fps=10_I4P)
if (ios /= 0_I4P) error stop msg
call execute_command_line('rm -rf cb_transient_ckpts cb_transient_frames')
endprogram cb_transient
