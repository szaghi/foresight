!< Cookbook example: zero-copy CPU field views, ADAM-layout device slicing, and 4-partition sort-last 3D compositing.
!run cb_insitu_composite cb_insitu_composite
program cb_insitu_composite
use foresight, only : I4P, INSITU_OP_GRAD, R4P, R8P, isosurface_object, mesh_object, mesh_plane, &
                      scene3d_object, slice_adam_device_blocks
use foresight_png, only : png_write
use foresight_render3d_annot, only : draw_scene3d_annotations
implicit none

integer(I4P), parameter :: NB = 4_I4P, NI = 20_I4P, NJ = 20_I4P, NK = 24_I4P, NGC = 1_I4P, NV = 4_I4P
integer(I4P), parameter :: W = 960_I4P, H = 640_I4P
real(R8P),    parameter :: PI = acos(-1.0_R8P)
real(R8P),    parameter :: BMIN(3, 4) = reshape([0.0_R8P, 0.0_R8P, 0.0_R8P, &
                                                 PI,      0.0_R8P, 0.0_R8P, &
                                                 0.0_R8P, PI,      0.0_R8P, &
                                                 PI,      PI,      0.0_R8P], [3, 4])
character(len=7), parameter :: RANK_COL(4) = ['#2a9d8f', '#e76f51', '#457b9d', '#e9c46a']

real(R8P), allocatable, target :: q(:,:,:,:,:)
real(R8P),              target :: dxyz(3, 4), bmin_t(3, 4)
real(R8P), allocatable         :: s2d(:,:)
integer(I4P), allocatable      :: v2d(:,:)
type(mesh_object)              :: m_view
type(mesh_plane)               :: floor_pl
type(isosurface_object)        :: iso
type(scene3d_object)           :: sc_r, sc_g
real(R4P),    allocatable      :: lrgb(:,:,:), lzbuf(:,:), grgb(:,:,:), gzbuf(:,:)
integer(I4P), allocatable      :: rgba(:,:,:)
real(R8P)                      :: dx, dy, dz, x, y, z
integer(I4P)                   :: b, i, j, k, px, py, ios
character(len=:), allocatable  :: msg
character(len=8)               :: bname

dx = PI / real(NI, R8P) ; dy = PI / real(NJ, R8P) ; dz = 2.0_R8P * PI / real(NK, R8P)
bmin_t = BMIN
do b = 1_I4P, NB
   dxyz(:, b) = [dx, dy, dz]
enddo

allocate(q(NB, NI + 2*NGC, NJ + 2*NGC, NK + 2*NGC, NV))
do b = 1_I4P, NB
   do k = 1_I4P, NK + 2*NGC
      z = BMIN(3, b) + (real(k - NGC, R8P) - 0.5_R8P) * dz
      do j = 1_I4P, NJ + 2*NGC
         y = BMIN(2, b) + (real(j - NGC, R8P) - 0.5_R8P) * dy
         do i = 1_I4P, NI + 2*NGC
            x = BMIN(1, b) + (real(i - NGC, R8P) - 0.5_R8P) * dx
            q(b, i, j, k, 1) =  sin(x) * cos(y) * cos(z)
            q(b, i, j, k, 2) = -cos(x) * sin(y) * cos(z)
            q(b, i, j, k, 3) =  0.22_R8P * sin(2.0_R8P * z) * sin(x) * sin(y)
            q(b, i, j, k, 4) =  1.0_R8P + 0.5_R8P * sin(2.0_R8P * x) * sin(2.0_R8P * y) * cos(z)
         enddo
      enddo
   enddo
enddo

!region insitu
! 1. ADAM-layout direct device/CPU block slicing (|grad(rho)| schlieren floor, zero 3D D2H copy on GPU)
allocate(s2d(128, 128), v2d(128, 128))
call slice_adam_device_blocks(NB, NI, NJ, NK, NGC, NV, q, bmin_t, dxyz, normal=3_I4P, position=0.18_R8P, &
                              lo2=[0.0_R8P, 0.0_R8P], hi2=[2.0_R8P * PI, 2.0_R8P * PI], nu=128_I4P, nv_pix=128_I4P, &
                              vals_2d=s2d, valid_2d=v2d, var_id=4_I4P, op_id=INSITU_OP_GRAD, q_on_device=.false.)
floor_pl%normal = 3_I4P ; floor_pl%axes = [1_I4P, 2_I4P] ; floor_pl%position = 0.08_R8P ; floor_pl%flat = .false.
floor_pl%lo = [0.0_R8P, 0.0_R8P] ; floor_pl%spacing = [2.0_R8P * PI / 128.0_R8P, 2.0_R8P * PI / 128.0_R8P]
floor_pl%n = [128_I4P, 128_I4P] ; floor_pl%values = s2d

! 2. Sort-last Z-buffer compositing across 4 rank-owned partitions (zero-copy set_field_view per rank)
call sc_g%init(width=W, height=H, background='#f6f8fa', ssao=.true., ssao_strength=0.35_R8P)
call sc_g%set_camera([14.2_R8P, -12.6_R8P, 9.2_R8P], [PI, PI, PI], fov_deg=34.0_R8P)
call sc_g%add_plane(floor_pl, palette='cividis', clim=[0.0_R8P, 1.8_R8P])
call sc_g%set_axes_box(.true., xlabel='x [m]', ylabel='y [m]', zlabel='z [m]')
call sc_g%set_triad(.true., corner='bottom-left', size_px=44.0_R8P)
call sc_g%set_scalebar(.true., length=2.0_R8P, unit='m', corner='bottom-right')
call sc_g%render_opaque(W, H, grgb, gzbuf)

do b = 1_I4P, NB
   call m_view%init(1_I4P, ['u', 'v', 'w'])
   write(bname, '(A,I0)') 'rank', b - 1_I4P
   call m_view%set_block(1_I4P, trim(bname), BMIN(:, b), [dx, dy, dz], [NI, NJ, NK], &
                         ghosts=reshape([NGC, NGC, NGC, NGC, NGC, NGC], [2, 3]), iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) error stop msg
   ! Zero-copy pointer views directly into the solver's block-structured 5D array q(b, :, :, :, v)
   call m_view%set_field_view(1_I4P, 'u', q(b, :, :, :, 1), iostat=ios, iomsg=msg)
   call m_view%set_field_view(1_I4P, 'v', q(b, :, :, :, 2), iostat=ios, iomsg=msg)
   call m_view%set_field_view(1_I4P, 'w', q(b, :, :, :, 3), iostat=ios, iomsg=msg)
   call iso%extract_mesh(m_view, 'q_criterion(u,v,w)', level=0.22_R8P, iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) error stop msg

   call sc_r%init(width=W, height=H, background='#f6f8fa', ssao=.true., ssao_strength=0.35_R8P)
   call sc_r%set_camera([14.2_R8P, -12.6_R8P, 9.2_R8P], [PI, PI, PI], fov_deg=34.0_R8P)
   call sc_r%add_isosurface(iso, color=RANK_COL(b), specular=0.35_R8P)
   call sc_r%render_opaque(W, H, lrgb, lzbuf)
   do py = 1_I4P, H
      do px = 1_I4P, W
         if (lzbuf(px, py) < gzbuf(px, py)) then
            gzbuf(px, py) = lzbuf(px, py)
            grgb(:, px, py) = lrgb(:, px, py)
         endif
      enddo
   enddo
   call sc_r%free()
enddo
!endregion insitu

allocate(rgba(4, W, H))
do py = 1_I4P, H
   do px = 1_I4P, W
      rgba(1, px, py) = min(255_I4P, max(0_I4P, nint(255.0_R4P * grgb(1, px, py), I4P)))
      rgba(2, px, py) = min(255_I4P, max(0_I4P, nint(255.0_R4P * grgb(2, px, py), I4P)))
      rgba(3, px, py) = min(255_I4P, max(0_I4P, nint(255.0_R4P * grgb(3, px, py), I4P)))
      rgba(4, px, py) = 255_I4P
   enddo
enddo
call draw_scene3d_annotations(rgba, W, H, sc_g%camera%position, sc_g%camera%focal, sc_g%camera%right, &
                              sc_g%camera%cam_up, sc_g%camera%forward, sc_g%camera%fov_deg, sc_g%camera%orthographic, &
                              sc_g%camera%eff_ortho, sc_g%camera%eff_near, sc_g%background, &
                              [0.0_R8P, 0.0_R8P, 0.0_R8P], [2.0_R8P * PI, 2.0_R8P * PI, 2.0_R8P * PI], &
                              sc_g%axes_box, sc_g%triad, sc_g%scalebar)
call png_write('cb_insitu_composite.png', rgba, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
print '(A)', 'cb_insitu_composite: 4-rank sort-last composite written'
endprogram cb_insitu_composite
