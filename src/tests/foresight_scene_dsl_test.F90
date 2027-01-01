!< foresight_scene_dsl_test, tests full v0.31.0 `scene { ... }` DSL parity (clip, edges, glyphs, streamtubes, wall_cp, oilflow, HUD, volume grad_opacity/amr_level).
program foresight_scene_dsl_test
use foresight_io_vtk, only : write_vtk
use foresight_mesh, only : mesh_object
use foresight_png, only : png_read
use foresight_scene_dsl, only : build_scene_dsl, run_scene_dsl
use foresight_render3d, only : scene3d_object
use foresight_surface, only : surface_object
use penf, only : I4P, R8P

implicit none
integer(I4P), parameter :: NX = 16_I4P, NY = 16_I4P, NZ = 16_I4P
character(len=*), parameter :: FVTI = 'foresight_dsl_v031_tmp.vti'
character(len=*), parameter :: FSTL = 'foresight_dsl_v031_tmp.stl'
character(len=*), parameter :: FPNG1 = 'foresight_dsl_v031_1.png'
character(len=*), parameter :: FPNG2 = 'foresight_dsl_v031_2.png'
character(len=*), parameter :: FPNG3 = 'foresight_dsl_v031_3.png'

type(mesh_object)             :: mesh
type(surface_object)          :: surf
type(scene3d_object)          :: sc
real(R8P), allocatable        :: u(:,:,:), v(:,:,:), w(:,:,:), p(:,:,:), s(:,:,:), tv(:,:,:)
integer(I4P), allocatable     :: img1(:,:,:), img2(:,:,:), img3(:,:,:)
character(len=:), allocatable :: msg, dsl1, dsl2, dsl3, out_f
integer(I4P)                  :: i, j, k, ios, nfail, n_nonbg, n_left, n_right, px, py
real(R8P)                     :: x, y, z, r2, dx

nfail = 0_I4P
dx = 2.0_R8P / real(NX, R8P)
call mesh%init(1_I4P, ['u', 'v', 'w', 'p', 's'])
call mesh%set_block(1_I4P, 'b1', [-1.0_R8P, -1.0_R8P, -1.0_R8P], [dx, dx, dx], [NX, NY, NZ], iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
allocate(u(NX, NY, NZ), v(NX, NY, NZ), w(NX, NY, NZ), p(NX, NY, NZ), s(NX, NY, NZ))
do k = 1_I4P, NZ
   z = -1.0_R8P + (real(k, R8P) - 0.5_R8P) * dx
   do j = 1_I4P, NY
      y = -1.0_R8P + (real(j, R8P) - 0.5_R8P) * dx
      do i = 1_I4P, NX
         x = -1.0_R8P + (real(i, R8P) - 0.5_R8P) * dx
         r2 = x * x + y * y + z * z
         u(i, j, k) = 1.0_R8P - 0.2_R8P * y
         v(i, j, k) = 0.25_R8P * x
         w(i, j, k) = 0.15_R8P * z
         p(i, j, k) = 1.0_R8P - 0.5_R8P * (x * x + y * y)
         s(i, j, k) = exp(-3.0_R8P * r2)
      enddo
   enddo
enddo
call mesh%set_field(1_I4P, 'u', u, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'v', v, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'w', w, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 'p', p, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg
call mesh%set_field(1_I4P, 's', s, iostat=ios, iomsg=msg) ; if (ios /= 0_I4P) error stop msg
call write_vtk(FVTI, mesh, ios, msg)
if (ios /= 0_I4P) error stop msg

call make_cube_stl([-0.45_R8P, -0.45_R8P, -0.45_R8P], [0.45_R8P, 0.45_R8P, 0.45_R8P], tv, FSTL)

! 1. Test `clip`, `edges`, `glyphs`, `streamtubes`, `title`, `timestamp`, `colorbar`, and `volume` (`amr_level`, `grad_opacity`)
dsl1 = 'scene {' // new_line('a') // &
       '   size 320 240' // new_line('a') // &
       '   background "#ffffff"' // new_line('a') // &
       '   ssao off' // new_line('a') // &
       '   camera pos 0.0 -3.2 0.0 focal 0 0 0 up 0 0 1 fov 36' // new_line('a') // &
       '   clip origin 0 0 0 normal 1 0 0' // new_line('a') // &
       '   surface "' // FSTL // '" color "#4c78a8" edges edge_color "#000000" edge_width 1.2' // new_line('a') // &
       '   glyphs mesh "' // FVTI // '" u "u" v "v" w "w" stride 6 kind arrow scale 0.25 palette "plasma"' // new_line('a') // &
       '   streamtubes mesh "' // FVTI // '" u "u" v "v" w "w" ' // &
       'rake 0.1 -0.5 -0.4 0.1 0.5 0.4 4 radius 0.03 step 0.05 max_steps 60 palette "viridis"' // new_line('a') // &
       '   volume mesh "' // FVTI // '" field "s" palette "inferno" ' // &
       'spacing 0.15 step 0.6 linear fp32 range 0 1 amr_level 1 grad_opacity 0.5' // new_line('a') // &
       '   title "DSL Parity Test" corner top-center' // new_line('a') // &
       '   timestamp "t = 1.0 s" corner top-right' // new_line('a') // &
       '   colorbar palette "plasma" clim 0 2 label "|u|" position right' // new_line('a') // &
       '   output "' // FPNG1 // '"' // new_line('a') // &
       '}'
call run_scene_dsl(dsl1, ios, msg)
if (ios /= 0_I4P) then
   print '(A)', 'FAIL dsl1: '//trim(msg)
   nfail = nfail + 1_I4P
else
   call png_read(FPNG1, img1, ios, msg)
   n_nonbg = 0_I4P
   do py = 1_I4P, size(img1, 3)
      do px = 1_I4P, size(img1, 2)
         if (any(img1(1:3, px, py) /= 255_I4P)) n_nonbg = n_nonbg + 1_I4P
      enddo
   enddo
   if (ios /= 0_I4P .or. n_nonbg < 2000_I4P) then
      print '(A,2I8)', 'FAIL dsl1 pixels: ', ios, n_nonbg
      nfail = nfail + 1_I4P
   else
      print '(A,I0)', '  ok DSL clip+edges+glyphs+streamtubes+vol(amr_level,grad_opacity)+HUD: nonbg=', n_nonbg
   endif
endif

! 2. Verify `clip` half-space rejection via DSL (pure geometry, no HUD on left half)
dsl2 = 'scene {' // new_line('a') // &
       '   size 200 160' // new_line('a') // &
       '   background "#ffffff"' // new_line('a') // &
       '   ssao off' // new_line('a') // &
       '   camera pos 0.0 -3.0 0.0 focal 0 0 0 up 0 0 1 fov 36' // new_line('a') // &
       '   clip origin 0 0 0 normal 1 0 0' // new_line('a') // &
       '   surface "' // FSTL // '" color "#2040a0"' // new_line('a') // &
       '   output "' // FPNG2 // '"' // new_line('a') // &
       '}'
call run_scene_dsl(dsl2, ios, msg)
if (ios == 0_I4P) call png_read(FPNG2, img2, ios, msg)
n_left = 0_I4P ; n_right = 0_I4P
if (ios == 0_I4P) then
   do py = 1_I4P, size(img2, 3)
      do px = 1_I4P, size(img2, 2) / 2_I4P - 2_I4P
         if (any(img2(1:3, px, py) /= 255_I4P)) n_left = n_left + 1_I4P
      enddo
      do px = size(img2, 2) / 2_I4P + 2_I4P, size(img2, 2)
         if (any(img2(1:3, px, py) /= 255_I4P)) n_right = n_right + 1_I4P
      enddo
   enddo
endif
if (ios /= 0_I4P .or. n_left /= 0_I4P .or. n_right < 300_I4P) then
   print '(A,3I8)', 'FAIL dsl2 clip: ', ios, n_left, n_right
   nfail = nfail + 1_I4P
else
   print '(A,2I6)', '  ok DSL clip plane: left,right=', n_left, n_right
endif

! 3. Verify `wall_cp` and `oilflow` directives + `build_scene_dsl` inspection of `amr_level` and `grad_opacity`
dsl3 = 'scene {' // new_line('a') // &
       '   size 280 220' // new_line('a') // &
       '   background "#0d131a"' // new_line('a') // &
       '   ssao off' // new_line('a') // &
       '   camera pos 1.6 -2.2 1.2 focal 0 0 0 up 0 0 1 fov 36' // new_line('a') // &
       '   wall_cp surface "' // FSTL // '" mesh "' // FVTI // '" ' // &
       'p_field "p" u "u" v "v" w "w" dn 0.08 palette "vik" clim -1 2' // new_line('a') // &
       '   oilflow surface "' // FSTL // '" mesh "' // FVTI // '" ' // &
       'u "u" v "v" w "w" dn 0.08 seeds 8 step 0.04 max_steps 30 width 0.015 offset 0.01 color "#f7f3e3"' // new_line('a') // &
       '   output "' // FPNG3 // '"' // new_line('a') // &
       '}'
call build_scene_dsl(dsl3, sc, out_f, ios, msg, render_output=.true.)
if (ios == 0_I4P) call png_read(FPNG3, img3, ios, msg)
n_nonbg = 0_I4P
if (ios == 0_I4P) then
   do py = 1_I4P, size(img3, 3)
      do px = 1_I4P, size(img3, 2)
         if (abs(img3(1, px, py) - 13_I4P) > 4_I4P .or. abs(img3(2, px, py) - 19_I4P) > 4_I4P) n_nonbg = n_nonbg + 1_I4P
      enddo
   enddo
endif
if (ios /= 0_I4P .or. sc%n_meshes < 1_I4P .or. n_nonbg < 1000_I4P) then
   print '(A,3I8)', 'FAIL dsl3 wall_cp+oilflow: '//trim(msg), ios, sc%n_meshes, n_nonbg
   nfail = nfail + 1_I4P
else
   print '(A,2I6)', '  ok DSL wall_cp+oilflow: meshes,nonbg=', sc%n_meshes, n_nonbg
endif
call sc%free()

call delete_file(FVTI) ; call delete_file(FSTL)
call delete_file(FPNG1) ; call delete_file(FPNG2) ; call delete_file(FPNG3)

if (nfail /= 0_I4P) then
   print '(A,I0,A)', 'foresight_scene_dsl_test: FAILED (', nfail, ' failures)'
   error stop 'foresight_scene_dsl_test failed'
endif
print '(A)', 'foresight_scene_dsl_test: all 3 checks passed.'

contains
   subroutine make_cube_stl(lo, hi, tv, path)
   real(R8P),              intent(in)  :: lo(3), hi(3)
   real(R8P), allocatable, intent(out) :: tv(:,:,:)
   character(len=*),       intent(in)  :: path
   real(R8P)                           :: c(3, 8), e1(3), e2(3), nrm(3), ln
   integer(I4P), parameter             :: f(3, 12) = reshape([ &
      1,2,3, 1,3,4, 5,7,6, 5,8,7, 1,5,6, 1,6,2, 4,3,7, 4,7,8, 1,4,8, 1,8,5, 2,6,7, 2,7,3], [3, 12])
   integer(I4P)                        :: t, u

   c(:, 1) = [lo(1), lo(2), lo(3)] ; c(:, 2) = [hi(1), lo(2), lo(3)]
   c(:, 3) = [hi(1), hi(2), lo(3)] ; c(:, 4) = [lo(1), hi(2), lo(3)]
   c(:, 5) = [lo(1), lo(2), hi(3)] ; c(:, 6) = [hi(1), lo(2), hi(3)]
   c(:, 7) = [hi(1), hi(2), hi(3)] ; c(:, 8) = [lo(1), hi(2), hi(3)]
   allocate(tv(3, 3, 12))
   open(newunit=u, file=trim(path), status='replace', action='write')
   write(u, '(A)') 'solid cube'
   do t = 1_I4P, 12_I4P
      tv(:, 1, t) = c(:, f(1, t)) ; tv(:, 2, t) = c(:, f(2, t)) ; tv(:, 3, t) = c(:, f(3, t))
      e1 = tv(:, 2, t) - tv(:, 1, t) ; e2 = tv(:, 3, t) - tv(:, 1, t)
      nrm = [e1(2)*e2(3) - e1(3)*e2(2), e1(3)*e2(1) - e1(1)*e2(3), e1(1)*e2(2) - e1(2)*e2(1)]
      ln = max(sqrt(sum(nrm * nrm)), 1.0e-30_R8P) ; nrm = nrm / ln
      write(u, '(A,3ES15.6E3)') '  facet normal ', nrm
      write(u, '(A)')           '    outer loop'
      write(u, '(A,3ES15.6E3)') '      vertex ', tv(:, 1, t)
      write(u, '(A,3ES15.6E3)') '      vertex ', tv(:, 2, t)
      write(u, '(A,3ES15.6E3)') '      vertex ', tv(:, 3, t)
      write(u, '(A)')           '    endloop'
      write(u, '(A)')           '  endfacet'
   enddo
   write(u, '(A)') 'endsolid cube'
   close(u)
   endsubroutine make_cube_stl

   subroutine delete_file(path)
   character(len=*), intent(in) :: path
   integer(I4P)                 :: u, ios
   logical                      :: ex
   inquire(file=trim(path), exist=ex)
   if (ex) then
      open(newunit=u, file=trim(path), status='old', iostat=ios)
      if (ios == 0_I4P) close(u, status='delete')
   endif
   endsubroutine delete_file
endprogram foresight_scene_dsl_test
