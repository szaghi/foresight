!< foresight_render3d, headless OpenMP-tiled 3D Z-buffer mesh rasterizer (Blinn-Phong + SSAO + 2x2 SSAA) and scene DSL.
module foresight_render3d
!< foresight_render3d, headless OpenMP-tiled 3D Z-buffer mesh rasterizer (Blinn-Phong + SSAO + 2x2 SSAA) and scene DSL.
!<
!< Renders multi-million-triangle CFD scenes (STL bodies, Q-criterion isosurfaces, oblique/ortho slices, 3D streamtubes)
!< headlessly on CPU to standalone PNG (`png_write`) or `figure_object` panels (`embed_in_figure`) with zero OpenGL/EGL:
!< - Perspective and orthographic cameras (`camera3d_object`) with view-space near-plane clipping.
!< - Deterministic 32x32 screen-space tile binning in ascending triangle order (100% bit-identical across 1..N threads).
!< - Deferred tile rasterization in FP32 (`R4P`) with perspective-correct depth, smooth normals, and colormap LUTs.
!< - Studio Blinn-Phong lighting (key + fill + rim) + deterministic hemisphere Screen-Space Ambient Occlusion (SSAO).
!< - Optional 2x2 supersampling anti-aliasing (SSAA).
!< - Exposes linear view-space depth buffer `zbuf` and camera basis for seamless Z-buffer interop with direct volume
!<   raycasting (`foresight_volume_render`, step 6.4).
!< - Declarative `scene { ... }` DSL (`run_scene_dsl`, per #16 decision D4) wired into `foresight_script`.
use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
use foresight_figure, only : figure_object
use foresight_format, only : int_str, real_from_decimal
use foresight_gpu, only : gpu_is_available
use foresight_io_vtk, only : is_unstructured_vtk, is_vtk_file, read_vtk, read_vtk_unstructured
use foresight_isosurface, only : isosurface_object
use foresight_mesh, only : mesh_object
use foresight_mesh_fields, only : slice_field, slice_oblique_field
use foresight_mesh_slice, only : mesh_oblique_plane, mesh_plane
use foresight_mesh_xh5f, only : STEP_LAST, xh5f_object
use foresight_optical, only : bos_background_pattern, bos_from_deflections, interferogram_filter, schlieren_filter
use foresight_optical_ray, only : optical_ray_result, optical_ray_spec, optical_raytrace_volume
use foresight_palette, only : gnuplot_color, palette_object, palette_words
use foresight_png, only : png_write
use foresight_render3d_annot, only : axes_box3d_object, draw_scene3d_annotations, scalebar3d_object, triad3d_object
use foresight_render3d_kernels, only : render3d_gpu_cache, render_opaque_gpu, render_translucent_gpu, shade_deferred_gpu
use foresight_surface, only : surface_object
use foresight_unstructured, only : unstructured_mesh_object
use foresight_unstructured_ops, only : slice_oblique_unstructured, slice_unstructured
use foresight_volume, only : oblique_to_mesh, plane_to_mesh, volume_object
use foresight_volume_render, only : MAX_VOLUMES, hg_phase, raycast_multivolume_composite, raycast_multivolume_ray, &
                                    raycast_volume_composite, raycast_volume_ray, transfer_function_object, volume_render_item
use penf, only : I4P, R4P, R8P
#ifdef _OPENMP
use omp_lib, only : omp_get_max_threads
#endif

implicit none
private
public :: axes_box3d_object
public :: build_scene_dsl
public :: camera3d_object
public :: hg_phase
public :: material3d_object
public :: mesh3d_item
public :: parse_hex_rgb
public :: run_scene_dsl
public :: scalebar3d_object
public :: scene3d_object
public :: transfer_function_object
public :: triad3d_object

integer(I4P), parameter :: TILE_SIZE     = 32_I4P !< Screen tile size in pixels (L1-cache resident on CPU).
integer(I4P), parameter :: GPU_TILE_SIZE = 16_I4P !< Fine tile bin size in pixels on GPU (L1-resident bins).
integer(I4P), parameter :: K_TRANS   = 8_I4P  !< Max depth-sorted translucent fragments per pixel (per-tile K-buffer).
real(R8P),    parameter :: PI_R8     = acos(-1.0_R8P)
real(R4P),    parameter :: Z_INF     = 1.0e30_R4P !< Empty Z-buffer sentinel.

type :: camera3d_object
   !< Perspective or orthographic 3D camera.
   real(R8P) :: position(3)  = [3.0_R8P, -3.0_R8P, 2.0_R8P] !< Eye position in world space.
   real(R8P) :: focal(3)     = [0.0_R8P,  0.0_R8P, 0.0_R8P] !< Look-at target in world space.
   real(R8P) :: up(3)        = [0.0_R8P,  0.0_R8P, 1.0_R8P] !< World up hint vector.
   real(R8P) :: fov_deg      = 30.0_R8P  !< Vertical field of view [deg] (perspective).
   logical   :: orthographic = .false.   !< Orthographic projection if `.true.`.
   real(R8P) :: ortho_scale  = 0.0_R8P   !< Vertical half-height in world units (<=0: auto from focal distance & fov).
   real(R8P) :: near_plane   = 0.0_R8P   !< Near clip distance (>0; <=0: auto `1e-3 * dist`).
   real(R8P) :: far_plane    = 0.0_R8P   !< Far clip distance (<=0: auto `1e3 * dist`).
   ! Cached orthonormal camera basis (populated by `compute_basis`)
   real(R8P) :: right(3)     = [1.0_R8P, 0.0_R8P, 0.0_R8P]
   real(R8P) :: cam_up(3)    = [0.0_R8P, 0.0_R8P, 1.0_R8P]
   real(R8P) :: forward(3)   = [0.0_R8P, 1.0_R8P, 0.0_R8P]
   real(R8P) :: eff_near     = 1.0e-3_R8P
   real(R8P) :: eff_far      = 1.0e3_R8P
   real(R8P) :: eff_ortho    = 1.0_R8P
   contains
      procedure, pass(self) :: compute_basis !< Build orthonormal `(right, cam_up, forward)` and clip planes.
endtype camera3d_object

type :: material3d_object
   !< Blinn-Phong material with optional 256-entry colormap LUT for scalar-colored surfaces.
   real(R4P) :: color(3)    = [0.72_R4P, 0.72_R4P, 0.74_R4P] !< Base RGB color (`0..1`).
   real(R4P) :: ambient     = 0.28_R4P !< Ambient reflection coefficient.
   real(R4P) :: diffuse     = 0.68_R4P !< Diffuse reflection coefficient.
   real(R4P) :: specular    = 0.25_R4P !< Specular highlight intensity.
   real(R4P) :: shininess   = 32.0_R4P !< Blinn-Phong specular exponent.
   logical   :: use_scalar  = .false.  !< Map per-vertex scalar through `lut`.
   real(R4P) :: clim(2)     = [0.0_R4P, 1.0_R4P] !< Scalar colormap range `[vmin, vmax]`.
   real(R4P) :: lut(3, 0:255) = 0.7_R4P !< Precomputed 256-color RGB LUT (`0..1`).
   logical   :: two_sided   = .true.   !< Flip normal toward viewer for open isosurfaces/slices.
   real(R4P) :: opacity     = 1.0_R4P  !< Surface opacity in `[0, 1]` (`1.0` opaque; `< 1.0` alpha-blended translucent).
endtype material3d_object

type :: mesh3d_item
   !< One indexed triangle mesh + material inside a 3D scene.
   integer(I4P)                  :: n_vertices  = 0_I4P
   integer(I4P)                  :: n_triangles = 0_I4P
   real(R4P),        allocatable :: vertices(:,:)  !< World positions `(3, nv)`.
   real(R4P),        allocatable :: normals(:,:)   !< Unit world normals `(3, nv)`.
   integer(I4P),     allocatable :: triangles(:,:) !< 1-based vertex indices `(3, nt)`.
   real(R4P),        allocatable :: scalars(:)     !< Optional per-vertex scalar `(nv)`.
   type(material3d_object)       :: mat
endtype mesh3d_item

type :: proj_tris_soa
   !< Structure-of-Arrays for near-clipped, screen-projected triangles (L1/L2 cache friendly).
   integer(I4P)              :: n = 0_I4P
   integer(I4P)              :: cap = 0_I4P
   real(R4P),    allocatable :: sx0(:), sy0(:), sx1(:), sy1(:), sx2(:), sy2(:)
   real(R4P),    allocatable :: iz0(:), iz1(:), iz2(:) !< `1 / z_view` (or `z_view` if ortho).
   real(R4P),    allocatable :: n0x(:), n0y(:), n0z(:), n1x(:), n1y(:), n1z(:), n2x(:), n2y(:), n2z(:)
   real(R4P),    allocatable :: s0(:), s1(:), s2(:)    !< Per-vertex scalar (if scalar-colored).
   real(R4P),    allocatable :: inv_area(:)            !< `1 / (2 * signed screen area)`.
   integer(I4P), allocatable :: tx0(:), tx1(:), ty0(:), ty1(:) !< Overlapping tile range.
   integer(I4P), allocatable :: mat_id(:)              !< 1-based material index.
endtype proj_tris_soa

type :: scene3d_object
   !< Complete headless 3D CFD scene (camera, lights, triangle meshes, SSAO/SSAA settings).
   integer(I4P)                    :: width  = 1280_I4P !< Output image width [px].
   integer(I4P)                    :: height = 720_I4P  !< Output image height [px].
   real(R4P)                       :: background(3) = [1.0_R4P, 1.0_R4P, 1.0_R4P] !< Background RGB (`0..1`).
   logical                         :: ssao = .true.     !< Enable Screen-Space Ambient Occlusion.
   real(R4P)                       :: ssao_radius = 0.0_R4P !< SSAO world radius (<=0: auto from scene extent).
   real(R4P)                       :: ssao_strength = 0.55_R4P !< SSAO darkening weight (`0..1`).
   logical                         :: ssaa = .false.    !< Enable 2x2 supersampling anti-aliasing.
   logical                         :: shadows = .false. !< Enable directional key-light shadow map (3x3 PCF).
   integer(I4P)                    :: shadow_size = 1024_I4P !< Shadow map resolution [px] (`N x N`).
   real(R4P)                       :: shadow_bias = 0.004_R4P !< Shadow depth bias (fraction of scene diagonal).
   real(R4P)                       :: shadow_strength = 0.65_R4P !< Shadow attenuation strength (`0..1`).
   logical                         :: custom_light = .false. !< Override studio key light with `custom_light_dir`.
   real(R4P)                       :: custom_light_dir(3) = [0.0_R4P, 0.0_R4P, 1.0_R4P] !< World vector toward light.
   type(camera3d_object)           :: camera
   integer(I4P)                    :: n_meshes = 0_I4P
   type(mesh3d_item),  allocatable :: meshes(:)
   integer(I4P)                    :: n_volumes = 0_I4P
   type(volume_render_item), allocatable :: volumes(:)
   type(render3d_gpu_cache)        :: gpu_cache
   type(axes_box3d_object)         :: axes_box
   type(triad3d_object)            :: triad
   type(scalebar3d_object)         :: scalebar
   ! Last rendered G-buffer (exposed for volume raycaster Z-buffer interop in step 6.4)
   real(R4P),          allocatable :: last_zbuf(:,:)    !< Linear view-space depth `(W, H)` (`Z_INF` on bg).
   real(R4P),          allocatable :: last_rgb(:,:,:)   !< Opaque shaded RGB `(3, W, H)` in `0..1`.
   ! Last opaque key-light shadow map (reused for opaque-to-volume shadows)
   logical                         :: has_last_smap = .false.
   real(R4P),          allocatable :: last_smap(:,:)
   real(R4P)                       :: last_sm_lr(3) = 0.0_R4P, last_sm_lu(3) = 0.0_R4P, last_sm_lf(3) = 0.0_R4P
   real(R4P)                       :: last_sm_umin = 0.0_R4P, last_sm_vmin = 0.0_R4P
   real(R4P)                       :: last_sm_inv_s = 1.0_R4P, last_sm_bias = 0.0_R4P
   contains
      procedure, pass(self) :: free               !< Release all meshes and cached buffers.
      procedure, pass(self) :: init               !< Configure canvas size, background, SSAO, SSAA, shadows.
      procedure, pass(self) :: set_camera         !< Set camera position, focal point, up vector, FOV/ortho.
      procedure, pass(self) :: set_key_light      !< Override world-space key-light direction (unit vector toward light).
      procedure, pass(self) :: set_shadows        !< Configure directional key-light shadow map (3x3 PCF).
      procedure, pass(self) :: set_axes_box       !< Configure 3D bounding-box wireframe axes and automatic ticks.
      procedure, pass(self) :: set_triad          !< Configure corner XYZ orientation triad gizmo.
      procedure, pass(self) :: set_scalebar       !< Configure focal-plane physical scale bar.
      procedure, pass(self) :: add_surface     !< Add an opaque STL `surface_object` mesh.
      procedure, pass(self) :: add_isosurface  !< Add an `isosurface_object` (solid or scalar-colored).
      procedure, pass(self) :: add_plane       !< Add an axis-aligned `mesh_plane` as a colored 3D sheet.
      procedure, pass(self) :: add_oblique     !< Add an arbitrary `mesh_oblique_plane` as a colored 3D sheet.
      procedure, pass(self) :: add_volume            !< Attach a 3D translucent `volume_object` (up to `MAX_VOLUMES`).
      procedure, pass(self) :: upload_volumes_device !< Upload all active volumes to GPU via FUNDAL (no-op on CPU).
      procedure, pass(self) :: render_opaque      !< Rasterize opaque meshes into `rgb(3,w,h)` and `zbuf(w,h)`.
      procedure, pass(self) :: render_translucent !< Composite translucent meshes (K-buffer) & optional volume over `rgb`.
      procedure, pass(self) :: render             !< Render full scene into 8-bit `rgba(4, width, height)`.
      procedure, pass(self) :: save            !< Render scene and write standalone PNG via `png_write`.
      procedure, pass(self) :: embed_in_figure !< Render scene and embed into a `figure_object` panel.
      final                 :: scene3d_finalize !< Automatic GPU and buffer cleanup on scope exit.
endtype scene3d_object

contains
   pure subroutine compute_basis(self)
   !< Compute orthonormal camera basis `(right, cam_up, forward)` and effective clip planes.
   class(camera3d_object), intent(inout) :: self !< Camera.
   real(R8P)                             :: d(3), dist, r(3), nrm, fov_rad !< Scratch.

   d = self%focal - self%position
   dist = sqrt(dot_product(d, d))
   if (dist <= 1.0e-30_R8P) then
      self%forward = [0.0_R8P, 1.0_R8P, 0.0_R8P]
      dist = 1.0_R8P
   else
      self%forward = d / dist
   endif

   r = cross3_r8(self%forward, self%up)
   nrm = sqrt(dot_product(r, r))
   if (nrm <= 1.0e-12_R8P) then
      if (abs(self%forward(3)) < 0.9_R8P) then
         r = cross3_r8(self%forward, [0.0_R8P, 0.0_R8P, 1.0_R8P])
      else
         r = cross3_r8(self%forward, [0.0_R8P, 1.0_R8P, 0.0_R8P])
      endif
      nrm = sqrt(dot_product(r, r))
   endif
   self%right = r / max(nrm, 1.0e-30_R8P)
   self%cam_up = cross3_r8(self%right, self%forward)
   self%cam_up = self%cam_up / max(sqrt(dot_product(self%cam_up, self%cam_up)), 1.0e-30_R8P)

   if (self%near_plane > 0.0_R8P) then
      self%eff_near = self%near_plane
   else
      self%eff_near = max(1.0e-4_R8P, 1.0e-3_R8P * dist)
   endif
   if (self%far_plane > self%eff_near) then
      self%eff_far = self%far_plane
   else
      self%eff_far = max(1.0e3_R8P, 1.0e3_R8P * dist)
   endif
   fov_rad = min(max(self%fov_deg, 1.0_R8P), 170.0_R8P) * PI_R8 / 180.0_R8P
   if (self%ortho_scale > 0.0_R8P) then
      self%eff_ortho = self%ortho_scale
   else
      self%eff_ortho = dist * tan(0.5_R8P * fov_rad)
   endif
   endsubroutine compute_basis

   subroutine free(self)
   !< Release all scene meshes, volumes, annotations, and cached G-buffers.
   class(scene3d_object), intent(inout) :: self !< Scene.
   integer(I4P)                         :: iv   !< Volume counter.

   self%n_meshes = 0_I4P
   if (allocated(self%volumes)) then
      do iv = 1_I4P, self%n_volumes
         call self%volumes(iv)%free()
      enddo
      deallocate(self%volumes)
   endif
   self%n_volumes = 0_I4P
   call self%gpu_cache%release()
   self%axes_box = axes_box3d_object()
   self%triad = triad3d_object()
   self%scalebar = scalebar3d_object()
   if (allocated(self%meshes)) deallocate(self%meshes)
   if (allocated(self%last_zbuf)) deallocate(self%last_zbuf)
   if (allocated(self%last_rgb)) deallocate(self%last_rgb)
   if (allocated(self%last_smap)) deallocate(self%last_smap)
   self%has_last_smap = .false.
   self%custom_light = .false.
   endsubroutine free

   impure elemental subroutine scene3d_finalize(self)
   !< Automatic finalizer ensuring all persistent GPU volume/cache buffers are released on scope exit.
   type(scene3d_object), intent(inout) :: self

   call self%free()
   endsubroutine scene3d_finalize

   subroutine init(self, width, height, background, ssao, ssao_radius, ssao_strength, ssaa, shadows, shadow_size, &
                   shadow_bias, shadow_strength)
   !< Initialize scene canvas dimensions, background color, SSAO, 2x2 SSAA, and directional shadow options.
   class(scene3d_object), intent(inout)        :: self            !< Scene.
   integer(I4P),          intent(in), optional :: width, height   !< Output resolution [px] (default `1280x720`).
   character(len=*),      intent(in), optional :: background      !< Hex/named background color (default `'#ffffff'`).
   logical,               intent(in), optional :: ssao            !< Enable SSAO (default `.true.`).
   real(R8P),             intent(in), optional :: ssao_radius     !< World-space SSAO radius (<=0 auto).
   real(R8P),             intent(in), optional :: ssao_strength   !< SSAO strength `0..1` (default `0.55`).
   logical,               intent(in), optional :: ssaa            !< Enable 2x2 SSAA (default `.false.`).
   logical,               intent(in), optional :: shadows         !< Enable directional shadow map (default `.false.`).
   integer(I4P),          intent(in), optional :: shadow_size     !< Shadow map resolution [px] (default `1024`).
   real(R8P),             intent(in), optional :: shadow_bias     !< Depth bias fraction of scene diag (default `0.004`).
   real(R8P),             intent(in), optional :: shadow_strength !< Shadow attenuation strength `0..1` (default `0.65`).

   call self%free()
   self%width = 1280_I4P ; if (present(width)) self%width = max(width, 1_I4P)
   self%height = 720_I4P ; if (present(height)) self%height = max(height, 1_I4P)
   self%background = [1.0_R4P, 1.0_R4P, 1.0_R4P]
   if (present(background)) self%background = parse_hex_rgb(background)
   self%ssao = .true. ; if (present(ssao)) self%ssao = ssao
   self%ssao_radius = 0.0_R4P ; if (present(ssao_radius)) self%ssao_radius = real(max(ssao_radius, 0.0_R8P), R4P)
   self%ssao_strength = 0.55_R4P
   if (present(ssao_strength)) self%ssao_strength = real(min(max(ssao_strength, 0.0_R8P), 1.0_R8P), R4P)
   self%ssaa = .false. ; if (present(ssaa)) self%ssaa = ssaa
   self%shadows = .false.
   self%shadow_size = 1024_I4P
   self%shadow_bias = 0.004_R4P
   self%shadow_strength = 0.65_R4P
   call self%set_shadows(on=shadows, size=shadow_size, bias=shadow_bias, strength=shadow_strength)
   endsubroutine init

   pure subroutine set_key_light(self, dir, reset)
   !< Set a custom world-space key-light direction `dir` (pointing toward the light), or pass `reset=.true.` for studio default.
   class(scene3d_object), intent(inout)        :: self
   real(R8P),             intent(in), optional :: dir(3)
   logical,               intent(in), optional :: reset
   real(R8P)                                   :: nrm

   if (present(reset)) then
      if (reset) then
         self%custom_light = .false.
         return
      endif
   endif
   if (present(dir)) then
      nrm = sqrt(dot_product(dir, dir))
      if (nrm > 1.0e-20_R8P) then
         self%custom_light_dir = real(dir / nrm, R4P)
         self%custom_light = .true.
      endif
   endif
   endsubroutine set_key_light

   pure subroutine set_shadows(self, on, size, bias, strength)
   !< Configure directional key-light orthographic shadow map with 3x3 PCF soft shadows.
   class(scene3d_object), intent(inout)        :: self     !< Scene.
   logical,               intent(in), optional :: on       !< Enable shadows.
   integer(I4P),          intent(in), optional :: size     !< Shadow map resolution `N x N` (clamped `128..4096`).
   real(R8P),             intent(in), optional :: bias     !< Slope-scaled depth bias fraction (default `0.004`).
   real(R8P),             intent(in), optional :: strength !< Shadow darkening strength `0..1` (default `0.65`).

   if (present(on)) self%shadows = on
   if (present(size)) self%shadow_size = min(max(size, 128_I4P), 4096_I4P)
   if (present(bias)) self%shadow_bias = real(max(bias, 0.0_R8P), R4P)
   if (present(strength)) self%shadow_strength = real(min(max(strength, 0.0_R8P), 1.0_R8P), R4P)
   endsubroutine set_shadows

   pure subroutine set_axes_box(self, on, bmin, bmax, xlabel, ylabel, zlabel, color, font_size, line_width, ticks)
   !< Configure 3D bounding-box wireframe axes with automatic tick placement (`foresight_ticks`).
   class(scene3d_object), intent(inout)        :: self       !< Scene.
   logical,               intent(in), optional :: on         !< Enable/disable axes box (default `.true.`).
   real(R8P),             intent(in), optional :: bmin(3)    !< Explicit min corner `(x0, y0, z0)`.
   real(R8P),             intent(in), optional :: bmax(3)    !< Explicit max corner `(x1, y1, z1)`.
   character(len=*),      intent(in), optional :: xlabel     !< X-axis label.
   character(len=*),      intent(in), optional :: ylabel     !< Y-axis label.
   character(len=*),      intent(in), optional :: zlabel     !< Z-axis label.
   character(len=*),      intent(in), optional :: color      !< Ink color (empty = auto contrast).
   real(R8P),             intent(in), optional :: font_size  !< Font size [px].
   real(R8P),             intent(in), optional :: line_width !< Wireframe stroke width [px].
   logical,               intent(in), optional :: ticks      !< Draw tick marks and labels.

   self%axes_box%active = .true.
   if (present(on)) self%axes_box%active = on
   if (present(bmin) .and. present(bmax)) then
      self%axes_box%auto_bounds = .false.
      self%axes_box%bmin = bmin
      self%axes_box%bmax = bmax
   endif
   if (present(xlabel)) self%axes_box%xlabel = trim(xlabel)
   if (present(ylabel)) self%axes_box%ylabel = trim(ylabel)
   if (present(zlabel)) self%axes_box%zlabel = trim(zlabel)
   if (present(color)) self%axes_box%color = trim(color)
   if (present(font_size)) self%axes_box%font_size = max(font_size, 8.0_R8P)
   if (present(line_width)) self%axes_box%line_width = max(line_width, 0.5_R8P)
   if (present(ticks)) self%axes_box%ticks = ticks
   endsubroutine set_axes_box

   pure subroutine set_triad(self, on, corner, size_px, labels, colors)
   !< Configure corner XYZ orientation triad gizmo.
   class(scene3d_object), intent(inout)        :: self      !< Scene.
   logical,               intent(in), optional :: on        !< Enable/disable triad (default `.true.`).
   character(len=*),      intent(in), optional :: corner    !< Corner (`bottom-left`, `bottom-right`, `top-left`, `top-right`).
   real(R8P),             intent(in), optional :: size_px   !< Arrow length [px].
   character(len=*),      intent(in), optional :: labels(3) !< Axis labels (`['X', 'Y', 'Z']`).
   character(len=*),      intent(in), optional :: colors(3) !< Axis colors.
   integer(I4P)                                :: k

   self%triad%active = .true.
   if (present(on)) self%triad%active = on
   if (present(corner)) self%triad%corner = trim(corner)
   if (present(size_px)) self%triad%size_px = max(size_px, 16.0_R8P)
   if (present(labels)) then
      do k = 1_I4P, 3_I4P
         self%triad%labels(k) = trim(labels(k))
      enddo
   endif
   if (present(colors)) then
      do k = 1_I4P, 3_I4P
         self%triad%colors(k) = trim(colors(k))
      enddo
   endif
   endsubroutine set_triad

   pure subroutine set_scalebar(self, on, length, unit, corner, color, font_size)
   !< Configure focal-plane physical scale bar.
   class(scene3d_object), intent(inout)        :: self      !< Scene.
   logical,               intent(in), optional :: on        !< Enable/disable scale bar (default `.true.`).
   real(R8P),             intent(in), optional :: length    !< Physical length in world units (`<= 0`: auto).
   character(len=*),      intent(in), optional :: unit      !< Unit suffix (e.g. `'m'`, `'mm'`).
   character(len=*),      intent(in), optional :: corner    !< Corner (`bottom-right`, `bottom-left`, `top-right`, `top-left`).
   character(len=*),      intent(in), optional :: color     !< Ink color (empty = auto contrast).
   real(R8P),             intent(in), optional :: font_size !< Label font size [px].

   self%scalebar%active = .true.
   if (present(on)) self%scalebar%active = on
   if (present(length)) self%scalebar%length = max(length, 0.0_R8P)
   if (present(unit)) self%scalebar%unit = trim(unit)
   if (present(corner)) self%scalebar%corner = trim(corner)
   if (present(color)) self%scalebar%color = trim(color)
   if (present(font_size)) self%scalebar%font_size = max(font_size, 8.0_R8P)
   endsubroutine set_scalebar

   pure subroutine set_camera(self, position, focal, up, fov_deg, orthographic, ortho_scale, near_plane, far_plane)
   !< Configure camera position, focal target, up vector, vertical FOV, and projection mode.
   class(scene3d_object), intent(inout)        :: self         !< Scene.
   real(R8P),             intent(in)           :: position(3)  !< Eye position.
   real(R8P),             intent(in)           :: focal(3)     !< Look-at target.
   real(R8P),             intent(in), optional :: up(3)        !< Up vector (default `[0, 0, 1]`).
   real(R8P),             intent(in), optional :: fov_deg      !< Vertical FOV [deg] (default `30.0`).
   logical,               intent(in), optional :: orthographic !< Orthographic mode (default `.false.`).
   real(R8P),             intent(in), optional :: ortho_scale  !< Ortho half-height.
   real(R8P),             intent(in), optional :: near_plane   !< Near clip plane.
   real(R8P),             intent(in), optional :: far_plane    !< Far clip plane.

   self%camera%position = position
   self%camera%focal = focal
   if (present(up)) self%camera%up = up
   if (present(fov_deg)) self%camera%fov_deg = fov_deg
   if (present(orthographic)) self%camera%orthographic = orthographic
   if (present(ortho_scale)) self%camera%ortho_scale = ortho_scale
   if (present(near_plane)) self%camera%near_plane = near_plane
   if (present(far_plane)) self%camera%far_plane = far_plane
   call self%camera%compute_basis()
   endsubroutine set_camera

   subroutine add_surface(self, surf, color, ambient, diffuse, specular, shininess, two_sided, opacity)
   !< Add a triangulated STL `surface_object` to the scene (opaque by default, or alpha-blended if `opacity < 1`).
   class(scene3d_object), intent(inout)        :: self      !< Scene.
   type(surface_object),  intent(in)           :: surf      !< 3D STL surface.
   character(len=*),      intent(in), optional :: color     !< Hex/named color (default `'#5a5a5a'`).
   real(R8P),             intent(in), optional :: ambient, diffuse, specular, shininess !< Blinn-Phong params.
   logical,               intent(in), optional :: two_sided !< Two-sided lighting (default `.true.`).
   real(R8P),             intent(in), optional :: opacity   !< Surface opacity `0..1` (default `1.0`).
   type(mesh3d_item)                           :: item      !< Scene mesh item.
   integer(I4P)                                :: nt, t, iv !< Counters.

   nt = surf%n_triangles
   if (nt < 1_I4P) return
   item%n_vertices = 3_I4P * nt
   item%n_triangles = nt
   allocate(item%vertices(3, 3_I4P * nt), item%normals(3, 3_I4P * nt), item%triangles(3, nt))
   do t = 1_I4P, nt
      iv = 3_I4P * (t - 1_I4P)
      item%vertices(:, iv + 1_I4P) = real(surf%v(:, 1, t), R4P)
      item%vertices(:, iv + 2_I4P) = real(surf%v(:, 2, t), R4P)
      item%vertices(:, iv + 3_I4P) = real(surf%v(:, 3, t), R4P)
      item%normals(:, iv + 1_I4P)  = real(surf%normals(:, t), R4P)
      item%normals(:, iv + 2_I4P)  = real(surf%normals(:, t), R4P)
      item%normals(:, iv + 3_I4P)  = real(surf%normals(:, t), R4P)
      item%triangles(:, t) = [iv + 1_I4P, iv + 2_I4P, iv + 3_I4P]
   enddo
   item%mat%color = parse_hex_rgb('#5a5a5a')
   if (present(color)) item%mat%color = parse_hex_rgb(color)
   item%mat%use_scalar = .false.
   if (present(ambient)) item%mat%ambient = real(ambient, R4P)
   if (present(diffuse)) item%mat%diffuse = real(diffuse, R4P)
   if (present(specular)) item%mat%specular = real(specular, R4P)
   if (present(shininess)) item%mat%shininess = real(shininess, R4P)
   if (present(two_sided)) item%mat%two_sided = two_sided
   if (present(opacity)) item%mat%opacity = real(min(max(opacity, 0.0_R8P), 1.0_R8P), R4P)
   call push_mesh(self, item)
   endsubroutine add_surface

   subroutine add_isosurface(self, iso, color, palette, clim, ambient, diffuse, specular, shininess, two_sided, opacity)
   !< Add an indexed `isosurface_object` (Q-isosurface, streamtubes, slice sheet) to the scene.
   class(scene3d_object),   intent(inout)        :: self    !< Scene.
   type(isosurface_object), intent(in)           :: iso     !< Indexed triangle mesh.
   character(len=*),        intent(in), optional :: color   !< Solid color (used if no scalars or no palette).
   character(len=*),        intent(in), optional :: palette !< Named foresight palette for `iso%scalars`.
   real(R8P),               intent(in), optional :: clim(2) !< Scalar color range `[vmin, vmax]` (auto if omitted).
   real(R8P),               intent(in), optional :: ambient, diffuse, specular, shininess !< Blinn-Phong params.
   logical,                 intent(in), optional :: two_sided !< Two-sided lighting (default `.true.`).
   real(R8P),               intent(in), optional :: opacity !< Surface opacity `0..1` (default `1.0`).
   type(mesh3d_item)                             :: item    !< Scene mesh item.
   real(R8P)                                     :: lo, hi  !< Auto clim bounds.
   integer(I4P)                                  :: nv, nt  !< Counts.
   character(len=:), allocatable                 :: pname   !< Palette name.

   nv = iso%n_vertices ; nt = iso%n_triangles
   if (nv < 1_I4P .or. nt < 1_I4P) return
   item%n_vertices = nv
   item%n_triangles = nt
   allocate(item%vertices(3, nv), item%normals(3, nv), item%triangles(3, nt))
   item%vertices = real(iso%vertices(:, 1:nv), R4P)
   item%normals  = real(iso%normals(:, 1:nv), R4P)
   item%triangles = iso%triangles(:, 1:nt)

   item%mat%color = parse_hex_rgb('#4c78a8')
   if (present(color)) item%mat%color = parse_hex_rgb(color)
   if (present(ambient)) item%mat%ambient = real(ambient, R4P)
   if (present(diffuse)) item%mat%diffuse = real(diffuse, R4P)
   if (present(specular)) item%mat%specular = real(specular, R4P)
   if (present(shininess)) item%mat%shininess = real(shininess, R4P)
   if (present(two_sided)) item%mat%two_sided = two_sided
   if (present(opacity)) item%mat%opacity = real(min(max(opacity, 0.0_R8P), 1.0_R8P), R4P)

   if (allocated(iso%scalars) .and. (present(palette) .or. .not. present(color))) then
      allocate(item%scalars(nv))
      item%scalars = real(iso%scalars(1:nv), R4P)
      item%mat%use_scalar = .true.
      pname = 'viridis'
      if (present(palette)) then
         if (len_trim(palette) > 0) pname = trim(palette)
      endif
      call build_palette_lut(pname, item%mat%lut)
      if (present(clim)) then
         lo = clim(1) ; hi = clim(2)
      else
         lo = minval(iso%scalars(1:nv))
         hi = maxval(iso%scalars(1:nv))
      endif
      if (hi <= lo) hi = lo + 1.0_R8P
      item%mat%clim = [real(lo, R4P), real(hi, R4P)]
   else
      item%mat%use_scalar = .false.
   endif
   call push_mesh(self, item)
   endsubroutine add_isosurface

   subroutine add_plane(self, plane, palette, clim, ambient, diffuse, specular, opacity)
   !< Convert an axis-aligned `mesh_plane` into a 3D sheet and add it to the scene.
   class(scene3d_object), intent(inout)        :: self    !< Scene.
   type(mesh_plane),      intent(in)           :: plane   !< Axis-aligned slice.
   character(len=*),      intent(in), optional :: palette !< Named palette (default `'magma'`).
   real(R8P),             intent(in), optional :: clim(2) !< Scalar color range.
   real(R8P),             intent(in), optional :: ambient, diffuse, specular !< Material params.
   real(R8P),             intent(in), optional :: opacity !< Sheet opacity `0..1` (default `1.0`).
   type(isosurface_object)                     :: sheet   !< Triangulated sheet.
   real(R8P)                                   :: amb, dif, spc

   call plane_to_mesh(plane, sheet)
   amb = 0.65_R8P ; if (present(ambient)) amb = ambient
   dif = 0.35_R8P ; if (present(diffuse)) dif = diffuse
   spc = 0.05_R8P ; if (present(specular)) spc = specular
   if (present(palette)) then
      call self%add_isosurface(sheet, palette=palette, clim=clim, ambient=amb, diffuse=dif, specular=spc, opacity=opacity)
   else
      call self%add_isosurface(sheet, palette='magma', clim=clim, ambient=amb, diffuse=dif, specular=spc, opacity=opacity)
   endif
   endsubroutine add_plane

   subroutine add_oblique(self, oplane, palette, clim, ambient, diffuse, specular, opacity)
   !< Convert an arbitrary `mesh_oblique_plane` into a 3D sheet and add it to the scene.
   class(scene3d_object),    intent(inout)        :: self    !< Scene.
   type(mesh_oblique_plane), intent(in)           :: oplane  !< Oblique slice.
   character(len=*),         intent(in), optional :: palette !< Named palette (default `'magma'`).
   real(R8P),                intent(in), optional :: clim(2) !< Scalar color range.
   real(R8P),                intent(in), optional :: ambient, diffuse, specular !< Material params.
   real(R8P),                intent(in), optional :: opacity !< Sheet opacity `0..1` (default `1.0`).
   type(isosurface_object)                        :: sheet   !< Triangulated sheet.
   real(R8P)                                      :: amb, dif, spc

   call oblique_to_mesh(oplane, sheet)
   amb = 0.65_R8P ; if (present(ambient)) amb = ambient
   dif = 0.35_R8P ; if (present(diffuse)) dif = diffuse
   spc = 0.05_R8P ; if (present(specular)) spc = specular
   if (present(palette)) then
      call self%add_isosurface(sheet, palette=palette, clim=clim, ambient=amb, diffuse=dif, specular=spc, opacity=opacity)
   else
      call self%add_isosurface(sheet, palette='magma', clim=clim, ambient=amb, diffuse=dif, specular=spc, opacity=opacity)
   endif
   endsubroutine add_oblique

   subroutine add_volume(self, vol, tf, sample_step, shade, ambient, diffuse, specular, shininess, jitter, &
                         cutaway, cutaway_axis, cutaway_angle, cutaway_bow_only, use_fp32, v_range, &
                         vol_shadows, vol_shadow_strength, scattering_g, amr_level)
   !< Attach a 3D translucent `volume_object` (8-bit `u8` or direct FP32 `v` via `use_fp32=.true.`) for raycasting.
   !< Multiple calls append up to `MAX_VOLUMES` simultaneous overlapping volumes with additive Beer-Lambert mixing.
   class(scene3d_object),          intent(inout)        :: self
   type(volume_object),            intent(in)           :: vol
   type(transfer_function_object), intent(in)           :: tf
   real(R8P),                      intent(in), optional :: sample_step
   logical,                        intent(in), optional :: shade
   real(R8P),                      intent(in), optional :: ambient, diffuse, specular, shininess
   logical,                        intent(in), optional :: jitter
   logical,                        intent(in), optional :: cutaway
   integer(I4P),                   intent(in), optional :: cutaway_axis
   real(R8P),                      intent(in), optional :: cutaway_angle
   logical,                        intent(in), optional :: cutaway_bow_only
   logical,                        intent(in), optional :: use_fp32
   real(R8P),                      intent(in), optional :: v_range(2)
   logical,                        intent(in), optional :: vol_shadows
   real(R8P),                      intent(in), optional :: vol_shadow_strength
   real(R8P),                      intent(in), optional :: scattering_g
   integer(I4P),                   intent(in), optional :: amr_level
   integer(I4P)                                         :: slot

   if (.not. allocated(self%volumes)) allocate(self%volumes(MAX_VOLUMES))
   if (self%n_volumes < MAX_VOLUMES) then
      self%n_volumes = self%n_volumes + 1_I4P
      slot = self%n_volumes
   else
      slot = MAX_VOLUMES
   endif
   call self%volumes(slot)%setup(vol, tf, sample_step=sample_step, shade=shade, ambient=ambient, diffuse=diffuse, &
                                 specular=specular, shininess=shininess, jitter=jitter, cutaway=cutaway, &
                                 cutaway_axis=cutaway_axis, cutaway_angle=cutaway_angle, cutaway_bow_only=cutaway_bow_only, &
                                 use_fp32=use_fp32, v_range=v_range, vol_shadows=vol_shadows, &
                                 vol_shadow_strength=vol_shadow_strength, scattering_g=scattering_g, amr_level=amr_level)
   endsubroutine add_volume

   subroutine upload_volumes_device(self)
   !< Pre-upload all active volumes in `self` to GPU via FUNDAL (no-op on CPU builds).
   class(scene3d_object), intent(inout) :: self
   integer(I4P)                         :: iv

   if (.not. allocated(self%volumes)) return
   do iv = 1_I4P, self%n_volumes
      if (self%volumes(iv)%active) call self%volumes(iv)%upload_device()
   enddo
   endsubroutine upload_volumes_device

   subroutine render_opaque(self, w, h, rgb, zbuf)
   !< Rasterize all opaque triangle meshes at resolution `(w, h)` into `rgb(3, w, h)` (`0..1`) and `zbuf(w, h)`.
   !<
   !< Deterministic across OpenMP thread counts: tiles are binned in ascending `(mesh, triangle)` order,
   !< tile rasterization writes disjoint `(TILE_SIZE x TILE_SIZE)` blocks, and deferred SSAO+Blinn-Phong shading
   !< writes disjoint scanlines.
   class(scene3d_object),  intent(inout) :: self      !< Scene.
   integer(I4P),           intent(in)    :: w, h      !< Render resolution [px].
   real(R4P), allocatable, intent(out)   :: rgb(:,:,:) !< Shaded RGB `(3, w, h)` in `0..1`.
   real(R4P), allocatable, intent(out)   :: zbuf(:,:)  !< Linear view-space depth `(w, h)` (`Z_INF` on bg).
   type(proj_tris_soa)                   :: pt        !< Projected triangles SoA.
   real(R4P),    allocatable             :: nbuf(:,:,:), abuf(:,:,:) !< View-space normals & albedo G-buffer.
   integer(I4P), allocatable             :: mbuf(:,:) !< Material index per pixel (0 = bg).
   integer(I4P), allocatable             :: tile_cnt(:), tile_off(:), tile_cur(:), tile_tris(:) !< Tile bins.
   integer(I4P)                          :: ntx, nty, ntiles, it, tx, ty, tid, k, n_est, ts !< Tile dims.
   integer(I4P)                          :: px, py, x0, x1, y0, y1, m, t0, t1, t_idx !< Loop vars.
   integer(I4P)                          :: bx0, bx1, by0, by1, lx, ly, mid !< Local raster vars.
   real(R4P)                             :: tz(TILE_SIZE, TILE_SIZE), tn(3, TILE_SIZE, TILE_SIZE)
   real(R4P)                             :: ta(3, TILE_SIZE, TILE_SIZE)
   integer(I4P)                          :: tm(TILE_SIZE, TILE_SIZE)
   real(R4P)                             :: sx0, sy0, sx1, sy1, sx2, sy2, inv_a, px_c, py_c
   real(R4P)                             :: w0, w1, w2, iz, zv, nxv, nyv, nzv, nrm, sc, fidx
   real(R4P)                             :: ao_rad, bg(3), fy_p, sc_o, inv_fy
   real(R4P)                             :: lkey(3), lfill(3), lrim(3), vdir(3), hvec(3), nvec(3)
   real(R4P)                             :: ndl1, ndl2, ndh, rim, ao, amb, dif, spc, shi, spec_v, r_c, g_c, b_c
   integer(I4P)                          :: lut_i, i_m, s_k, sx_o, sy_o
   real(R4P)                             :: z0_s, z_s, dz_s, rad_px, ang_off, rr_s, ox, oy, occ, range_w
   logical                               :: is_ortho, do_ssao, do_shad, need_smap, need_smap_host
   real(R4P),    allocatable             :: smap(:,:)
   integer(I4P)                          :: sm_n, pcf_dx, pcf_dy, sm_ix, sm_iy, sm_vis
   integer(I4P)                          :: sm_ntx, sm_ntiles, sm_ntri, sm_n_ttris, n_ttris
   real(R4P)                             :: lr_w(3), lu_w(3), lf_w(3), sm_umin, sm_vmin, sm_inv_s, sm_tex_w, sm_diag
   real(R4P)                             :: cpos(3), cr(3), cu(3), cf(3), hw, hh, inv_so, xv_p, yv_p, pw(3)
   real(R4P)                             :: su_f, sv_f, sd_f, sh_slope, sh_bias, sh_f
   real(R4P),    allocatable             :: mat_props(:,:), mat_col(:,:), mat_clim(:,:), mat_lut(:,:,:)
   integer(I4P), allocatable             :: mat_usesc(:), sm_toff(:), sm_ttris(:)
   real(R4P),    allocatable             :: tri_xy(:,:), tri_attr(:,:), sm_tri(:,:)
   logical                               :: shaded_gpu
   real(R4P), parameter                  :: SSAO_ANG(12) = [ &
      0.000_R4P, 0.524_R4P, 1.047_R4P, 1.571_R4P, 2.094_R4P, 2.618_R4P, &
      3.142_R4P, 3.665_R4P, 4.189_R4P, 4.712_R4P, 5.236_R4P, 5.760_R4P]
   real(R4P), parameter                  :: SSAO_RAD(12) = [ &
      0.30_R4P, 0.55_R4P, 0.85_R4P, 0.40_R4P, 0.70_R4P, 1.00_R4P, &
      0.35_R4P, 0.65_R4P, 0.90_R4P, 0.45_R4P, 0.75_R4P, 0.95_R4P]

   call self%camera%compute_basis()
   self%gpu_cache%has_dev_frame = .false.
   self%gpu_cache%has_dev_smap  = .false.
   allocate(rgb(3, w, h), zbuf(w, h))
   bg = self%background
   is_ortho = self%camera%orthographic
   do_ssao = self%ssao
   fy_p = real(0.5_R8P * real(h, R8P) / tan(0.5_R8P * min(max(self%camera%fov_deg, 1.0_R8P), 170.0_R8P) * PI_R8 / 180.0_R8P), R4P)
   sc_o = real(0.5_R8P * real(h, R8P) / max(self%camera%eff_ortho, 1.0e-12_R8P), R4P)
   inv_fy = 1.0_R4P / max(fy_p, 1.0e-12_R4P)

   if (self%n_meshes < 1_I4P) then
      !$omp parallel do default(none) shared(w, h, rgb, zbuf, bg) private(px, py) schedule(static)
      do py = 1_I4P, h
         do px = 1_I4P, w
            rgb(1, px, py) = bg(1) ; rgb(2, px, py) = bg(2) ; rgb(3, px, py) = bg(3)
            zbuf(px, py) = Z_INF
         enddo
      enddo
      !$omp end parallel do
      return
   endif

   ! 1. Project & near-clip all triangles into compact SoA
   ts = merge(GPU_TILE_SIZE, TILE_SIZE, gpu_is_available())
   ntx = (w + ts - 1_I4P) / ts
   nty = (h + ts - 1_I4P) / ts
   ntiles = ntx * nty
   n_est = 0_I4P
   do m = 1_I4P, self%n_meshes
      if (self%meshes(m)%mat%opacity >= 0.999_R4P) n_est = n_est + self%meshes(m)%n_triangles
   enddo
   if (n_est < 1_I4P) then
      !$omp parallel do default(none) shared(w, h, rgb, zbuf, bg) private(px, py) schedule(static)
      do py = 1_I4P, h
         do px = 1_I4P, w
            rgb(1, px, py) = bg(1) ; rgb(2, px, py) = bg(2) ; rgb(3, px, py) = bg(3)
            zbuf(px, py) = Z_INF
         enddo
      enddo
      !$omp end parallel do
      return
   endif

   call project_scene_triangles(self, w, h, ts, ntx, nty, fy_p, sc_o, pt, ao_rad, translucent_only=.false.)
   if (pt%n < 1_I4P) then
      !$omp parallel do default(none) shared(w, h, rgb, zbuf, bg) private(px, py) schedule(static)
      do py = 1_I4P, h
         do px = 1_I4P, w
            rgb(1, px, py) = bg(1) ; rgb(2, px, py) = bg(2) ; rgb(3, px, py) = bg(3)
            zbuf(px, py) = Z_INF
         enddo
      enddo
      !$omp end parallel do
      return
   endif
   if (self%ssao_radius > 0.0_R4P) ao_rad = self%ssao_radius

   ! 2. Deterministic tile binning (ascending triangle index order)
   allocate(tile_cnt(ntiles), tile_off(ntiles + 1_I4P), tile_cur(ntiles))
   tile_cnt = 0_I4P
   do it = 1_I4P, pt%n
      do ty = pt%ty0(it), pt%ty1(it)
         do tx = pt%tx0(it), pt%tx1(it)
            tid = (ty - 1_I4P) * ntx + tx
            tile_cnt(tid) = tile_cnt(tid) + 1_I4P
         enddo
      enddo
   enddo
   tile_off(1) = 1_I4P
   do tid = 1_I4P, ntiles
      tile_off(tid + 1_I4P) = tile_off(tid) + tile_cnt(tid)
      tile_cur(tid) = tile_off(tid)
   enddo
   n_ttris = tile_off(ntiles + 1_I4P) - 1_I4P
   allocate(tile_tris(max(n_ttris, 1_I4P)))
   do it = 1_I4P, pt%n
      do ty = pt%ty0(it), pt%ty1(it)
         do tx = pt%tx0(it), pt%tx1(it)
            tid = (ty - 1_I4P) * ntx + tx
            tile_tris(tile_cur(tid)) = it
            tile_cur(tid) = tile_cur(tid) + 1_I4P
         enddo
      enddo
   enddo

   ! Studio view-space lights & shadow-map setup (shared by GPU and CPU paths)
   cpos = real(self%camera%position, R4P)
   cr = real(self%camera%right, R4P) ; cu = real(self%camera%cam_up, R4P) ; cf = real(self%camera%forward, R4P)
   if (self%custom_light) then
      lkey = [dot_product(self%custom_light_dir, cr), dot_product(self%custom_light_dir, cu), &
              dot_product(self%custom_light_dir, cf)]
      lkey = lkey / max(sqrt(sum(lkey * lkey)), 1.0e-20_R4P)
   else
      lkey = [ 0.42_R4P,  0.55_R4P, -0.72_R4P]
      lkey = lkey / sqrt(sum(lkey * lkey))
   endif
   lfill = [-0.65_R4P, -0.25_R4P, -0.72_R4P]
   lfill = lfill / sqrt(sum(lfill * lfill))
   lrim  = [ 0.00_R4P,  0.70_R4P,  0.71_R4P]
   lrim  = lrim / sqrt(sum(lrim * lrim))

   hw = 0.5_R4P * real(w, R4P) ; hh = 0.5_R4P * real(h, R4P)
   inv_so = 1.0_R4P / max(sc_o, 1.0e-12_R4P)
   do_shad = self%shadows .and. self%shadow_strength > 1.0e-5_R4P
   self%has_last_smap = .false.
   if (allocated(self%last_smap)) deallocate(self%last_smap)
   sm_n = 1_I4P ; sm_umin = 0.0_R4P ; sm_vmin = 0.0_R4P ; sm_inv_s = 1.0_R4P ; sm_tex_w = 0.0_R4P ; sm_diag = 1.0_R4P
   lr_w = 0.0_R4P ; lu_w = 0.0_R4P ; lf_w = 0.0_R4P
   need_smap_host = .false.
   if (allocated(self%volumes)) then
      if (self%n_volumes > 0_I4P) need_smap_host = any(self%volumes(1:self%n_volumes)%vol_shadows)
   endif
   need_smap = do_shad .or. need_smap_host

   ! 2b. Full GPU path: rasterize tiles + optional shadow map + deferred shade entirely on device
   shaded_gpu = .false.
   if (gpu_is_available() .and. self%n_meshes > 0_I4P) then
      allocate(tri_xy(7, pt%n), tri_attr(15, pt%n))
      !$omp parallel do default(none) shared(pt, tri_xy, tri_attr) private(it) schedule(static)
      do it = 1_I4P, pt%n
         tri_xy(1, it) = pt%sx0(it)      ; tri_xy(2, it) = pt%sy0(it)
         tri_xy(3, it) = pt%sx1(it)      ; tri_xy(4, it) = pt%sy1(it)
         tri_xy(5, it) = pt%sx2(it)      ; tri_xy(6, it) = pt%sy2(it)
         tri_xy(7, it) = pt%inv_area(it)
         tri_attr(1, it)  = pt%iz0(it) ; tri_attr(2, it)  = pt%iz1(it) ; tri_attr(3, it)  = pt%iz2(it)
         tri_attr(4, it)  = pt%n0x(it) ; tri_attr(5, it)  = pt%n0y(it) ; tri_attr(6, it)  = pt%n0z(it)
         tri_attr(7, it)  = pt%n1x(it) ; tri_attr(8, it)  = pt%n1y(it) ; tri_attr(9, it)  = pt%n1z(it)
         tri_attr(10, it) = pt%n2x(it) ; tri_attr(11, it) = pt%n2y(it) ; tri_attr(12, it) = pt%n2z(it)
         tri_attr(13, it) = pt%s0(it)  ; tri_attr(14, it) = pt%s1(it)  ; tri_attr(15, it) = pt%s2(it)
      enddo
      !$omp end parallel do

      allocate(mat_props(6, self%n_meshes), mat_col(3, self%n_meshes), mat_clim(2, self%n_meshes), &
               mat_usesc(self%n_meshes), mat_lut(3, 256, self%n_meshes))
      do m = 1_I4P, self%n_meshes
         mat_props(1, m) = self%meshes(m)%mat%ambient
         mat_props(2, m) = self%meshes(m)%mat%diffuse
         mat_props(3, m) = self%meshes(m)%mat%specular
         mat_props(4, m) = self%meshes(m)%mat%shininess
         mat_props(5, m) = merge(1.0_R4P, 0.0_R4P, self%meshes(m)%mat%two_sided)
         mat_props(6, m) = self%meshes(m)%mat%opacity
         mat_col(:, m)   = self%meshes(m)%mat%color
         mat_clim(:, m)  = self%meshes(m)%mat%clim
         mat_usesc(m)    = merge(1_I4P, 0_I4P, self%meshes(m)%mat%use_scalar)
         mat_lut(:, 1:256, m) = self%meshes(m)%mat%lut(:, 0:255)
      enddo

      sm_ntx = 1_I4P ; sm_ntiles = 1_I4P ; sm_ntri = 0_I4P ; sm_n_ttris = 0_I4P
      if (need_smap) then
         sm_n = self%shadow_size
         call project_shadow_map_tiles(self, lkey, sm_n, ts, sm_ntx, sm_ntiles, sm_ntri, sm_n_ttris, &
                                       sm_tri, sm_toff, sm_ttris, lr_w, lu_w, lf_w, sm_umin, sm_vmin, &
                                       sm_inv_s, sm_tex_w, sm_diag)
      endif
      if (.not. allocated(sm_tri))   allocate(sm_tri(10, 1))
      if (.not. allocated(sm_toff))  allocate(sm_toff(2))
      if (.not. allocated(sm_ttris)) allocate(sm_ttris(1))
      if (need_smap_host .and. sm_ntri > 0_I4P) then
         allocate(smap(sm_n, sm_n))
      else
         allocate(smap(1, 1))
      endif

      call render_opaque_gpu(self%gpu_cache, w, h, ts, ntx, ntiles, pt%n, n_ttris, self%n_meshes, bg, &
                             tri_xy, tri_attr, pt%mat_id(1:pt%n), tile_off, tile_tris, &
                             mat_props, mat_col, mat_clim, mat_usesc, mat_lut, &
                             need_smap, sm_n, ts, sm_ntx, sm_ntiles, sm_ntri, sm_n_ttris, sm_tri, sm_toff, sm_ttris, &
                             need_smap_host .and. sm_ntri > 0_I4P, smap, &
                             SSAO_ANG, SSAO_RAD, do_ssao, ao_rad, self%ssao_strength, fy_p, sc_o, inv_fy, inv_so, &
                             hw, hh, is_ortho, lkey, lfill, lrim, do_shad, self%shadow_bias, self%shadow_strength, &
                             lr_w, lu_w, lf_w, sm_umin, sm_vmin, sm_inv_s, sm_tex_w, sm_diag, cpos, cr, cu, cf, &
                             rgb, zbuf, shaded_gpu)
      if (shaded_gpu) then
         if (need_smap .and. sm_ntri > 0_I4P) then
            self%last_sm_lr = lr_w ; self%last_sm_lu = lu_w ; self%last_sm_lf = lf_w
            self%last_sm_umin = sm_umin ; self%last_sm_vmin = sm_vmin ; self%last_sm_inv_s = sm_inv_s
            self%last_sm_bias = max(self%shadow_bias * sm_diag, 1.5_R4P * sm_tex_w)
            if (need_smap_host) then
               allocate(self%last_smap(sm_n, sm_n))
               self%last_smap = smap
               self%has_last_smap = .true.
            endif
         endif
         return
      endif
      if (allocated(smap)) deallocate(smap)
      deallocate(tri_xy, tri_attr, mat_props, mat_col, mat_clim, mat_usesc, mat_lut)
   endif

   ! 3. OpenMP-parallel CPU tile rasterization into G-buffer (disjoint 32x32 tiles -> zero races, bit-identical)
   allocate(nbuf(3, w, h), abuf(3, w, h), mbuf(w, h))
   !$omp parallel do default(none) shared(w, h, rgb, zbuf, mbuf, bg) private(px, py) schedule(static)
   do py = 1_I4P, h
      do px = 1_I4P, w
         rgb(1, px, py) = bg(1) ; rgb(2, px, py) = bg(2) ; rgb(3, px, py) = bg(3)
         zbuf(px, py) = Z_INF
         mbuf(px, py) = 0_I4P
      enddo
   enddo
   !$omp end parallel do
   !$omp parallel do default(none) &
   !$omp shared(ntiles, ntx, w, h, tile_off, tile_tris, pt, self, is_ortho, zbuf, nbuf, abuf, mbuf) &
   !$omp private(tid, tx, ty, x0, x1, y0, y1, tz, tn, ta, tm, t0, t1, k, t_idx, &
   !$omp         sx0, sy0, sx1, sy1, sx2, sy2, inv_a, bx0, bx1, by0, by1, px, py, lx, ly, &
   !$omp         px_c, py_c, w0, w1, w2, iz, zv, nxv, nyv, nzv, nrm, mid, sc, fidx, lut_i) &
   !$omp schedule(dynamic, 1)
   do tid = 1_I4P, ntiles
      t0 = tile_off(tid)
      t1 = tile_off(tid + 1_I4P) - 1_I4P
      if (t1 < t0) cycle
      ty = (tid - 1_I4P) / ntx + 1_I4P
      tx = tid - (ty - 1_I4P) * ntx
      x0 = (tx - 1_I4P) * TILE_SIZE + 1_I4P ; x1 = min(tx * TILE_SIZE, w)
      y0 = (ty - 1_I4P) * TILE_SIZE + 1_I4P ; y1 = min(ty * TILE_SIZE, h)

      do ly = 1_I4P, y1 - y0 + 1_I4P
         do lx = 1_I4P, x1 - x0 + 1_I4P
            tz(lx, ly) = Z_INF
            tm(lx, ly) = 0_I4P
         enddo
      enddo

      do k = t0, t1
         t_idx = tile_tris(k)
         sx0 = pt%sx0(t_idx) ; sy0 = pt%sy0(t_idx)
         sx1 = pt%sx1(t_idx) ; sy1 = pt%sy1(t_idx)
         sx2 = pt%sx2(t_idx) ; sy2 = pt%sy2(t_idx)
         inv_a = pt%inv_area(t_idx)
         mid = pt%mat_id(t_idx)

         bx0 = max(x0, int(floor(min(sx0, min(sx1, sx2))), I4P) + 1_I4P)
         bx1 = min(x1, int(ceiling(max(sx0, max(sx1, sx2))), I4P))
         by0 = max(y0, int(floor(min(sy0, min(sy1, sy2))), I4P) + 1_I4P)
         by1 = min(y1, int(ceiling(max(sy0, max(sy1, sy2))), I4P))
         if (bx1 < bx0 .or. by1 < by0) cycle

         do py = by0, by1
            ly = py - y0 + 1_I4P
            py_c = real(py, R4P) - 0.5_R4P
            do px = bx0, bx1
               px_c = real(px, R4P) - 0.5_R4P
               w0 = (sx2 - sx1) * (py_c - sy1) - (sy2 - sy1) * (px_c - sx1)
               if (w0 < 0.0_R4P) cycle
               w1 = (sx0 - sx2) * (py_c - sy2) - (sy0 - sy2) * (px_c - sx2)
               if (w1 < 0.0_R4P) cycle
               w2 = (sx1 - sx0) * (py_c - sy0) - (sy1 - sy0) * (px_c - sx0)
               if (w2 < 0.0_R4P) cycle

               w0 = w0 * inv_a ; w1 = w1 * inv_a ; w2 = w2 * inv_a
               if (is_ortho) then
                  zv = w0 * pt%iz0(t_idx) + w1 * pt%iz1(t_idx) + w2 * pt%iz2(t_idx)
               else
                  iz = w0 * pt%iz0(t_idx) + w1 * pt%iz1(t_idx) + w2 * pt%iz2(t_idx)
                  if (iz <= 1.0e-20_R4P) cycle
                  zv = 1.0_R4P / iz
               endif
               lx = px - x0 + 1_I4P
               if (zv >= tz(lx, ly)) cycle

               tz(lx, ly) = zv
               tm(lx, ly) = mid
               if (is_ortho) then
                  nxv = w0 * pt%n0x(t_idx) + w1 * pt%n1x(t_idx) + w2 * pt%n2x(t_idx)
                  nyv = w0 * pt%n0y(t_idx) + w1 * pt%n1y(t_idx) + w2 * pt%n2y(t_idx)
                  nzv = w0 * pt%n0z(t_idx) + w1 * pt%n1z(t_idx) + w2 * pt%n2z(t_idx)
               else
                  nxv = (w0 * pt%n0x(t_idx) + w1 * pt%n1x(t_idx) + w2 * pt%n2x(t_idx)) * zv
                  nyv = (w0 * pt%n0y(t_idx) + w1 * pt%n1y(t_idx) + w2 * pt%n2y(t_idx)) * zv
                  nzv = (w0 * pt%n0z(t_idx) + w1 * pt%n1z(t_idx) + w2 * pt%n2z(t_idx)) * zv
               endif
               nrm = sqrt(nxv * nxv + nyv * nyv + nzv * nzv)
               if (nrm > 1.0e-20_R4P) then
                  tn(1, lx, ly) = nxv / nrm
                  tn(2, lx, ly) = nyv / nrm
                  tn(3, lx, ly) = nzv / nrm
               else
                  tn(1, lx, ly) = 0.0_R4P ; tn(2, lx, ly) = 0.0_R4P ; tn(3, lx, ly) = -1.0_R4P
               endif
               if (self%meshes(mid)%mat%use_scalar) then
                  if (is_ortho) then
                     sc = w0 * pt%s0(t_idx) + w1 * pt%s1(t_idx) + w2 * pt%s2(t_idx)
                  else
                     sc = (w0 * pt%s0(t_idx) + w1 * pt%s1(t_idx) + w2 * pt%s2(t_idx)) * zv
                  endif
                  fidx = (sc - self%meshes(mid)%mat%clim(1)) / &
                         max(self%meshes(mid)%mat%clim(2) - self%meshes(mid)%mat%clim(1), 1.0e-20_R4P)
                  lut_i = min(255_I4P, max(0_I4P, nint(255.0_R4P * min(1.0_R4P, max(0.0_R4P, fidx)), I4P)))
                  ta(:, lx, ly) = self%meshes(mid)%mat%lut(:, lut_i)
               else
                  ta(:, lx, ly) = self%meshes(mid)%mat%color
               endif
            enddo
         enddo
      enddo

      ! Flush local tile buffers to frame G-buffer
      do ly = 1_I4P, y1 - y0 + 1_I4P
         py = y0 + ly - 1_I4P
         do lx = 1_I4P, x1 - x0 + 1_I4P
            px = x0 + lx - 1_I4P
            if (tm(lx, ly) > 0_I4P) then
               zbuf(px, py) = tz(lx, ly)
               nbuf(:, px, py) = tn(:, lx, ly)
               abuf(:, px, py) = ta(:, lx, ly)
               mbuf(px, py) = tm(lx, ly)
            endif
         enddo
      enddo
   enddo
   !$omp end parallel do

   ! 4. Deferred Blinn-Phong studio lighting + deterministic SSAO + optional 3x3 PCF shadows (CPU path)
   if (need_smap) then
      sm_n = self%shadow_size
      call build_shadow_map(self, lkey, sm_n, smap, lr_w, lu_w, lf_w, sm_umin, sm_vmin, sm_inv_s, sm_tex_w, sm_diag)
      if (allocated(smap)) then
         allocate(self%last_smap(sm_n, sm_n))
         self%last_smap = smap
         self%last_sm_lr = lr_w ; self%last_sm_lu = lu_w ; self%last_sm_lf = lf_w
         self%last_sm_umin = sm_umin ; self%last_sm_vmin = sm_vmin ; self%last_sm_inv_s = sm_inv_s
         self%last_sm_bias = max(self%shadow_bias * sm_diag, 1.5_R4P * sm_tex_w)
         self%has_last_smap = .true.
      else
         do_shad = .false.
      endif
   endif
   if (.not. allocated(smap)) allocate(smap(1, 1))

   !$omp parallel do default(none) &
   !$omp shared(w, h, rgb, zbuf, nbuf, abuf, mbuf, self, do_ssao, ao_rad, fy_p, sc_o, inv_fy, inv_so, hw, hh, &
   !$omp        is_ortho, lkey, lfill, lrim, do_shad, smap, sm_n, lr_w, lu_w, lf_w, sm_umin, sm_vmin, sm_inv_s, &
   !$omp        sm_tex_w, sm_diag, cpos, cr, cu, cf) &
   !$omp private(px, py, i_m, z0_s, nvec, vdir, hvec, ndl1, ndl2, ndh, rim, ao, amb, dif, spc, shi, spec_v, &
   !$omp         rad_px, ang_off, occ, s_k, rr_s, ox, oy, sx_o, sy_o, z_s, dz_s, range_w, r_c, g_c, b_c, &
   !$omp         xv_p, yv_p, pw, su_f, sv_f, sd_f, sh_slope, sh_bias, sh_f, pcf_dx, pcf_dy, sm_ix, sm_iy, sm_vis) &
   !$omp schedule(dynamic, 8)
   do py = 1_I4P, h
      do px = 1_I4P, w
         i_m = mbuf(px, py)
         if (i_m == 0_I4P) cycle
         z0_s = zbuf(px, py)
         nvec = nbuf(:, px, py)
         if (is_ortho) then
            vdir = [0.0_R4P, 0.0_R4P, -1.0_R4P]
         else
            vdir = [-(real(px, R4P) - 0.5_R4P - hw) * inv_fy, &
                     (real(py, R4P) - 0.5_R4P - hh) * inv_fy, -1.0_R4P]
            vdir = vdir / sqrt(sum(vdir * vdir))
         endif
         if (self%meshes(i_m)%mat%two_sided) then
            if (dot_product(nvec, vdir) < 0.0_R4P) nvec = -nvec
         endif

         ! Deterministic screen-space ambient occlusion
         ao = 1.0_R4P
         if (do_ssao .and. ao_rad > 1.0e-6_R4P) then
            if (is_ortho) then
               rad_px = ao_rad * sc_o
            else
               rad_px = ao_rad * fy_p / max(z0_s, 1.0e-6_R4P)
            endif
            rad_px = min(max(rad_px, 2.0_R4P), 24.0_R4P)
            ! Deterministic per-pixel rotation angle from integer hash (independent of threads)
            ang_off = real(mod(iand(px * 73856093_I4P + py * 19349663_I4P, 1023_I4P), 360_I4P), R4P) * 0.017453292_R4P
            occ = 0.0_R4P
            do s_k = 1_I4P, 12_I4P
               rr_s = rad_px * SSAO_RAD(s_k)
               ox = rr_s * cos(SSAO_ANG(s_k) + ang_off)
               oy = rr_s * sin(SSAO_ANG(s_k) + ang_off)
               sx_o = min(max(px + nint(ox, I4P), 1_I4P), w)
               sy_o = min(max(py + nint(oy, I4P), 1_I4P), h)
               z_s = zbuf(sx_o, sy_o)
               if (z_s < Z_INF * 0.5_R4P) then
                  dz_s = z0_s - z_s
                  if (dz_s > 0.04_R4P * ao_rad .and. dz_s < 2.0_R4P * ao_rad) then
                     range_w = 1.0_R4P - dz_s / (2.0_R4P * ao_rad)
                     occ = occ + range_w
                  endif
               endif
            enddo
            ao = max(0.20_R4P, 1.0_R4P - self%ssao_strength * (occ / 12.0_R4P))
         endif

         amb = self%meshes(i_m)%mat%ambient
         dif = self%meshes(i_m)%mat%diffuse
         spc = self%meshes(i_m)%mat%specular
         shi = self%meshes(i_m)%mat%shininess

         ndl1 = max(0.0_R4P, dot_product(nvec, lkey))
         ndl2 = max(0.0_R4P, dot_product(nvec, lfill))
         rim  = max(0.0_R4P, dot_product(nvec, lrim))
         hvec = lkey + vdir
         hvec = hvec / max(sqrt(sum(hvec * hvec)), 1.0e-20_R4P)
         ndh = max(0.0_R4P, dot_product(nvec, hvec))
         if (ndl1 > 0.0_R4P .and. ndh > 1.0e-3_R4P) then
            spec_v = spc * (ndh**shi)
         else
            spec_v = 0.0_R4P
         endif

         ! Optional 3x3 PCF directional key-light shadow lookup (slope-scaled bias -> zero flat-plane acne)
         sh_f = 1.0_R4P
         if (do_shad .and. ndl1 > 1.0e-4_R4P) then
            if (is_ortho) then
               xv_p = (real(px, R4P) - 0.5_R4P - hw) * inv_so
               yv_p = (hh - (real(py, R4P) - 0.5_R4P)) * inv_so
            else
               xv_p = (real(px, R4P) - 0.5_R4P - hw) * z0_s * inv_fy
               yv_p = (hh - (real(py, R4P) - 0.5_R4P)) * z0_s * inv_fy
            endif
            pw = cpos + xv_p * cr + yv_p * cu + z0_s * cf
            su_f = (dot_product(pw, lr_w) - sm_umin) * sm_inv_s
            sv_f = (dot_product(pw, lu_w) - sm_vmin) * sm_inv_s
            sd_f = dot_product(pw, lf_w)
            sm_ix = int(floor(su_f), I4P) + 1_I4P
            sm_iy = int(floor(sv_f), I4P) + 1_I4P
            if (sm_ix >= 1_I4P .and. sm_ix <= sm_n .and. sm_iy >= 1_I4P .and. sm_iy <= sm_n) then
               sh_slope = sqrt(max(0.0_R4P, 1.0_R4P - ndl1 * ndl1)) / max(ndl1, 0.15_R4P)
               sh_bias = max(self%shadow_bias * sm_diag, 1.5_R4P * sm_tex_w * min(sh_slope, 4.0_R4P) + 0.5_R4P * sm_tex_w)
               sm_vis = 0_I4P
               do pcf_dy = -1_I4P, 1_I4P
                  do pcf_dx = -1_I4P, 1_I4P
                     if (sd_f - sh_bias <= smap(min(max(sm_ix + pcf_dx, 1_I4P), sm_n), &
                                                min(max(sm_iy + pcf_dy, 1_I4P), sm_n))) then
                        sm_vis = sm_vis + 1_I4P
                     endif
                  enddo
               enddo
               sh_f = (1.0_R4P - self%shadow_strength) + self%shadow_strength * (real(sm_vis, R4P) / 9.0_R4P)
            endif
         endif

         r_c = abuf(1, px, py) * (amb * ao + dif * (0.78_R4P * ndl1 * sh_f + 0.22_R4P * ndl2) * (0.5_R4P + 0.5_R4P * ao) + &
                                  0.08_R4P * rim) + spec_v * sh_f
         g_c = abuf(2, px, py) * (amb * ao + dif * (0.78_R4P * ndl1 * sh_f + 0.22_R4P * ndl2) * (0.5_R4P + 0.5_R4P * ao) + &
                                  0.08_R4P * rim) + spec_v * sh_f
         b_c = abuf(3, px, py) * (amb * ao + dif * (0.78_R4P * ndl1 * sh_f + 0.22_R4P * ndl2) * (0.5_R4P + 0.5_R4P * ao) + &
                                  0.08_R4P * rim) + spec_v * sh_f
         rgb(1, px, py) = min(1.0_R4P, max(0.0_R4P, r_c))
         rgb(2, px, py) = min(1.0_R4P, max(0.0_R4P, g_c))
         rgb(3, px, py) = min(1.0_R4P, max(0.0_R4P, b_c))
      enddo
   enddo
   !$omp end parallel do
   endsubroutine render_opaque

   subroutine project_shadow_map_tiles(scene, lkey_v, sm_n, tile_sz, ntx, ntiles, ntri, n_ttris, sm_tri, toff, ttris, &
                                       lr_w, lu_w, lf_w, umin, vmin, inv_s, tex_w, diag_w)
   !< Project all opaque scene triangles into orthographic key-light space and bin into deterministic tiles.
   type(scene3d_object),      intent(in)  :: scene
   real(R4P),                 intent(in)  :: lkey_v(3)
   integer(I4P),              intent(in)  :: sm_n, tile_sz
   integer(I4P),              intent(out) :: ntx, ntiles, ntri, n_ttris
   real(R4P),    allocatable, intent(out) :: sm_tri(:,:)
   integer(I4P), allocatable, intent(out) :: toff(:), ttris(:)
   real(R4P),                 intent(out) :: lr_w(3), lu_w(3), lf_w(3), umin, vmin, inv_s, tex_w, diag_w
   real(R8P)                              :: l_to(3), lf8(3), lr8(3), lu8(3), nrm
   real(R4P)                              :: umax, vmax, dmin, dmax, span, pad
   real(R4P),    allocatable              :: vu(:), vv(:), vd(:)
   integer(I4P), allocatable              :: tx0(:), tx1(:), ty0(:), ty1(:), tcnt(:), tcur(:)
   integer(I4P)                           :: m, nv, nt, ntot, iv, t, i1, i2, i3, nty, tid, tx, ty, k
   real(R4P)                              :: sx0, sy0, sx1, sy1, sx2, sy2, dd0, dd1, dd2, area, tmp

   ntx = 1_I4P ; ntiles = 1_I4P ; ntri = 0_I4P ; n_ttris = 0_I4P
   lr_w = 0.0_R4P ; lu_w = 0.0_R4P ; lf_w = 0.0_R4P
   umin = 0.0_R4P ; vmin = 0.0_R4P ; inv_s = 1.0_R4P ; tex_w = 0.0_R4P ; diag_w = 1.0_R4P

   ntot = 0_I4P
   do m = 1_I4P, scene%n_meshes
      if (scene%meshes(m)%mat%opacity >= 0.999_R4P) ntot = ntot + scene%meshes(m)%n_triangles
   enddo
   if (ntot < 1_I4P) return

   l_to = real(lkey_v(1), R8P) * scene%camera%right + real(lkey_v(2), R8P) * scene%camera%cam_up + &
          real(lkey_v(3), R8P) * scene%camera%forward
   nrm = sqrt(dot_product(l_to, l_to))
   if (nrm <= 1.0e-20_R8P) return
   lf8 = -l_to / nrm
   if (abs(lf8(3)) < 0.9_R8P) then
      lr8 = cross3_r8(lf8, [0.0_R8P, 0.0_R8P, 1.0_R8P])
   else
      lr8 = cross3_r8(lf8, [0.0_R8P, 1.0_R8P, 0.0_R8P])
   endif
   lr8 = lr8 / max(sqrt(dot_product(lr8, lr8)), 1.0e-30_R8P)
   lu8 = cross3_r8(lr8, lf8)
   lu8 = lu8 / max(sqrt(dot_product(lu8, lu8)), 1.0e-30_R8P)
   lr_w = real(lr8, R4P) ; lu_w = real(lu8, R4P) ; lf_w = real(lf8, R4P)

   umin = huge(1.0_R4P) ; umax = -huge(1.0_R4P)
   vmin = huge(1.0_R4P) ; vmax = -huge(1.0_R4P)
   dmin = huge(1.0_R4P) ; dmax = -huge(1.0_R4P)
   do m = 1_I4P, scene%n_meshes
      if (scene%meshes(m)%mat%opacity < 0.999_R4P) cycle
      nv = scene%meshes(m)%n_vertices
      do iv = 1_I4P, nv
         sx0 = dot_product(scene%meshes(m)%vertices(:, iv), lr_w)
         sy0 = dot_product(scene%meshes(m)%vertices(:, iv), lu_w)
         dd0 = dot_product(scene%meshes(m)%vertices(:, iv), lf_w)
         umin = min(umin, sx0) ; umax = max(umax, sx0)
         vmin = min(vmin, sy0) ; vmax = max(vmax, sy0)
         dmin = min(dmin, dd0) ; dmax = max(dmax, dd0)
      enddo
   enddo
   if (umax <= umin .and. vmax <= vmin) return
   span = max(max(umax - umin, vmax - vmin), 1.0e-6_R4P)
   pad = 0.03_R4P * span
   umin = 0.5_R4P * (umin + umax) - 0.5_R4P * span - pad
   vmin = 0.5_R4P * (vmin + vmax) - 0.5_R4P * span - pad
   span = span + 2.0_R4P * pad
   inv_s = real(sm_n, R4P) / span
   tex_w = span / real(sm_n, R4P)
   diag_w = sqrt((umax - umin)**2 + (vmax - vmin)**2 + (dmax - dmin)**2)

   ntx = (sm_n + tile_sz - 1_I4P) / tile_sz
   nty = ntx
   ntiles = ntx * nty
   allocate(sm_tri(10, ntot), tx0(ntot), tx1(ntot), ty0(ntot), ty1(ntot))
   ntri = 0_I4P
   do m = 1_I4P, scene%n_meshes
      if (scene%meshes(m)%mat%opacity < 0.999_R4P) cycle
      nv = scene%meshes(m)%n_vertices ; nt = scene%meshes(m)%n_triangles
      if (nv < 1_I4P .or. nt < 1_I4P) cycle
      allocate(vu(nv), vv(nv), vd(nv))
      !$omp parallel do default(none) shared(nv, scene, m, lr_w, lu_w, lf_w, umin, vmin, inv_s, vu, vv, vd) private(iv)
      do iv = 1_I4P, nv
         vu(iv) = (dot_product(scene%meshes(m)%vertices(:, iv), lr_w) - umin) * inv_s
         vv(iv) = (dot_product(scene%meshes(m)%vertices(:, iv), lu_w) - vmin) * inv_s
         vd(iv) =  dot_product(scene%meshes(m)%vertices(:, iv), lf_w)
      enddo
      !$omp end parallel do
      do t = 1_I4P, nt
         i1 = scene%meshes(m)%triangles(1, t) ; i2 = scene%meshes(m)%triangles(2, t) ; i3 = scene%meshes(m)%triangles(3, t)
         sx0 = vu(i1) ; sy0 = vv(i1) ; dd0 = vd(i1)
         sx1 = vu(i2) ; sy1 = vv(i2) ; dd1 = vd(i2)
         sx2 = vu(i3) ; sy2 = vv(i3) ; dd2 = vd(i3)
         area = (sx1 - sx0) * (sy2 - sy0) - (sy1 - sy0) * (sx2 - sx0)
         if (abs(area) < 1.0e-6_R4P) cycle
         if (area < 0.0_R4P) then
            tmp = sx1 ; sx1 = sx2 ; sx2 = tmp
            tmp = sy1 ; sy1 = sy2 ; sy2 = tmp
            tmp = dd1 ; dd1 = dd2 ; dd2 = tmp
            area = -area
         endif
         ntri = ntri + 1_I4P
         sm_tri(1, ntri)  = sx0 ; sm_tri(2, ntri) = sy0
         sm_tri(3, ntri)  = sx1 ; sm_tri(4, ntri) = sy1
         sm_tri(5, ntri)  = sx2 ; sm_tri(6, ntri) = sy2
         sm_tri(7, ntri)  = dd0 ; sm_tri(8, ntri) = dd1 ; sm_tri(9, ntri) = dd2
         sm_tri(10, ntri) = 1.0_R4P / area
         tx0(ntri) = max(1_I4P, int(floor(min(sx0, min(sx1, sx2))), I4P) / tile_sz + 1_I4P)
         tx1(ntri) = min(ntx,   int(floor(max(sx0, max(sx1, sx2))), I4P) / tile_sz + 1_I4P)
         ty0(ntri) = max(1_I4P, int(floor(min(sy0, min(sy1, sy2))), I4P) / tile_sz + 1_I4P)
         ty1(ntri) = min(nty,   int(floor(max(sy0, max(sy1, sy2))), I4P) / tile_sz + 1_I4P)
      enddo
      deallocate(vu, vv, vd)
   enddo
   if (ntri < 1_I4P) return

   allocate(tcnt(ntiles), toff(ntiles + 1_I4P), tcur(ntiles))
   tcnt = 0_I4P
   do k = 1_I4P, ntri
      do ty = ty0(k), ty1(k)
         do tx = tx0(k), tx1(k)
            tid = (ty - 1_I4P) * ntx + tx
            tcnt(tid) = tcnt(tid) + 1_I4P
         enddo
      enddo
   enddo
   toff(1) = 1_I4P
   do tid = 1_I4P, ntiles
      toff(tid + 1_I4P) = toff(tid) + tcnt(tid)
      tcur(tid) = toff(tid)
   enddo
   n_ttris = toff(ntiles + 1_I4P) - 1_I4P
   allocate(ttris(max(n_ttris, 1_I4P)))
   do k = 1_I4P, ntri
      do ty = ty0(k), ty1(k)
         do tx = tx0(k), tx1(k)
            tid = (ty - 1_I4P) * ntx + tx
            ttris(tcur(tid)) = k
            tcur(tid) = tcur(tid) + 1_I4P
         enddo
      enddo
   enddo
   endsubroutine project_shadow_map_tiles

   subroutine build_shadow_map(scene, lkey_v, sm_n, smap, lr_w, lu_w, lf_w, umin, vmin, inv_s, tex_w, diag_w)
   !< Rasterize all opaque scene meshes into an orthographic `sm_n x sm_n` key-light depth map (OpenMP tile-deterministic).
   type(scene3d_object),   intent(in)  :: scene
   real(R4P),              intent(in)  :: lkey_v(3)
   integer(I4P),           intent(in)  :: sm_n
   real(R4P), allocatable, intent(out) :: smap(:,:)
   real(R4P),              intent(out) :: lr_w(3), lu_w(3), lf_w(3), umin, vmin, inv_s, tex_w, diag_w
   real(R4P),    allocatable           :: sm_tri(:,:), tz(:,:)
   integer(I4P), allocatable           :: toff(:), ttris(:)
   integer(I4P)                        :: ntx, ntiles, ntri, n_ttris, tid, tx, ty
   integer(I4P)                        :: x0, x1, y0, y1, t0, t1, k, idx, bx0, bx1, by0, by1, px, py, lx, ly
   real(R4P)                           :: sx0, sy0, sx1, sy1, sx2, sy2, dd0, dd1, dd2, area, px_c, py_c, w0, w1, w2, dv

   call project_shadow_map_tiles(scene, lkey_v, sm_n, TILE_SIZE, ntx, ntiles, ntri, n_ttris, sm_tri, toff, ttris, &
                                 lr_w, lu_w, lf_w, umin, vmin, inv_s, tex_w, diag_w)
   if (ntri < 1_I4P) return

   allocate(smap(sm_n, sm_n))
   smap = Z_INF

   !$omp parallel default(none) &
   !$omp shared(ntiles, ntx, sm_n, toff, ttris, sm_tri, smap) &
   !$omp private(tz, tid, tx, ty, x0, x1, y0, y1, t0, t1, k, idx, sx0, sy0, sx1, sy1, sx2, sy2, dd0, dd1, dd2, area, &
   !$omp         bx0, bx1, by0, by1, px, py, lx, ly, px_c, py_c, w0, w1, w2, dv)
   allocate(tz(TILE_SIZE, TILE_SIZE))
   !$omp do schedule(dynamic, 1)
   do tid = 1_I4P, ntiles
      t0 = toff(tid) ; t1 = toff(tid + 1_I4P) - 1_I4P
      if (t1 < t0) cycle
      ty = (tid - 1_I4P) / ntx + 1_I4P
      tx = tid - (ty - 1_I4P) * ntx
      x0 = (tx - 1_I4P) * TILE_SIZE + 1_I4P ; x1 = min(tx * TILE_SIZE, sm_n)
      y0 = (ty - 1_I4P) * TILE_SIZE + 1_I4P ; y1 = min(ty * TILE_SIZE, sm_n)
      tz = Z_INF
      do k = t0, t1
         idx = ttris(k)
         sx0 = sm_tri(1, idx) ; sy0 = sm_tri(2, idx)
         sx1 = sm_tri(3, idx) ; sy1 = sm_tri(4, idx)
         sx2 = sm_tri(5, idx) ; sy2 = sm_tri(6, idx)
         dd0 = sm_tri(7, idx) ; dd1 = sm_tri(8, idx) ; dd2 = sm_tri(9, idx)
         area = sm_tri(10, idx)
         bx0 = max(x0, int(floor(min(sx0, min(sx1, sx2))), I4P) + 1_I4P)
         bx1 = min(x1, int(ceiling(max(sx0, max(sx1, sx2))), I4P))
         by0 = max(y0, int(floor(min(sy0, min(sy1, sy2))), I4P) + 1_I4P)
         by1 = min(y1, int(ceiling(max(sy0, max(sy1, sy2))), I4P))
         if (bx1 < bx0 .or. by1 < by0) cycle
         do py = by0, by1
            ly = py - y0 + 1_I4P ; py_c = real(py, R4P) - 0.5_R4P
            do px = bx0, bx1
               px_c = real(px, R4P) - 0.5_R4P
               w0 = (sx2 - sx1) * (py_c - sy1) - (sy2 - sy1) * (px_c - sx1) ; if (w0 < 0.0_R4P) cycle
               w1 = (sx0 - sx2) * (py_c - sy2) - (sy0 - sy2) * (px_c - sx2) ; if (w1 < 0.0_R4P) cycle
               w2 = (sx1 - sx0) * (py_c - sy0) - (sy1 - sy0) * (px_c - sx0) ; if (w2 < 0.0_R4P) cycle
               dv = (w0 * dd0 + w1 * dd1 + w2 * dd2) * area
               lx = px - x0 + 1_I4P
               if (dv < tz(lx, ly)) tz(lx, ly) = dv
            enddo
         enddo
      enddo
      do ly = 1_I4P, y1 - y0 + 1_I4P
         do lx = 1_I4P, x1 - x0 + 1_I4P
            if (tz(lx, ly) < Z_INF * 0.5_R4P) smap(x0 + lx - 1_I4P, y0 + ly - 1_I4P) = tz(lx, ly)
         enddo
      enddo
   enddo
   !$omp end do
   deallocate(tz)
   !$omp end parallel
   endsubroutine build_shadow_map

   subroutine render_translucent(self, w, h, rgb, zbuf)
   !< Rasterize translucent meshes (`0 < opacity < 1`) into a deterministic per-tile K-buffer (`K_TRANS = 8`),
   !< compositing front-to-back over opaque `(rgb, zbuf)` and depth-interleaving `vol_item` when active.
   class(scene3d_object), intent(inout) :: self       !< Scene.
   integer(I4P),          intent(in)    :: w, h       !< Render resolution [px].
   real(R4P),             intent(inout) :: rgb(3,w,h) !< Shaded RGB (`0..1`), updated in place.
   real(R4P),             intent(in)    :: zbuf(w,h)  !< Opaque linear view-space depth (`Z_INF` on bg).
   type(proj_tris_soa)                  :: pt         !< Projected translucent triangles SoA.
   integer(I4P), allocatable            :: tile_cnt(:), tile_off(:), tile_cur(:), tile_tris(:), mat_usesc(:)
   integer(I4P), allocatable            :: tcnt(:,:)
   real(R4P),    allocatable            :: tkz(:,:,:), tkrgb(:,:,:,:), tka(:,:,:)
   real(R4P),    allocatable            :: tri_xy(:,:), tri_attr(:,:), mat_props(:,:), mat_col(:,:), mat_clim(:,:), mat_lut(:,:,:)
   integer(I4P)                         :: ntx, nty, ntiles, it, tx, ty, tid, k, m, n_est, t0, t1, t_idx, ts, n_ttris
   integer(I4P)                         :: x0, x1, y0, y1, bx0, bx1, by0, by1, px, py, lx, ly, mid, lut_i
   integer(I4P)                         :: cnt, fk, ins, sh, cut_a1, cut_a2
   integer(I4P)                         :: v_nux, v_nuy, v_nuz, v_nvx, v_nvy, v_nvz, v_nbx, v_nby, v_nbz
   integer(I4P)                         :: v_bwx, v_bwy, v_bwz, v_tlx, v_tly, v_tlz
   real(R4P)                            :: fy_p, sc_o, inv_fy, inv_so, ao_rad, hw, hh, zn
   real(R4P)                            :: sx0, sy0, sx1, sy1, sx2, sy2, inv_a, px_c, py_c, w0, w1, w2, iz, zv
   real(R4P)                            :: nxv, nyv, nzv, nrm, sc, fidx, alb(3), nvec(3), vdir(3), hvec(3)
   real(R4P)                            :: lkey(3), lfill(3), lrim(3), ndl1, ndl2, ndh, rim, amb, dif, spc, shi, spec_v
   real(R4P)                            :: r_c, g_c, b_c, a_f, acc_r, acc_g, acc_b, acc_a, one_ma
   real(R4P)                            :: cpos(3), cr(3), cu(3), cf(3), lkey_w(3), cam_az(2), cos_cut, r_uv
   real(R4P)                            :: ro(3), rd(3), cos_th, inv_cos, sx_r, sy_r, t_prev, t_cur, t_op
   real(R4P)                            :: v_bsw(3), v_step_w
   logical                              :: is_ortho, do_vol, use_gpu, ran_gpu, v_do_cut, v_cut_bow, v_vshad

   n_est = 0_I4P
   do m = 1_I4P, self%n_meshes
      if (self%meshes(m)%mat%opacity < 0.999_R4P .and. self%meshes(m)%mat%opacity > 1.0e-4_R4P) then
         n_est = n_est + self%meshes(m)%n_triangles
      endif
   enddo
   if (n_est < 1_I4P) return

   is_ortho = self%camera%orthographic
   do_vol = .false.
   if (allocated(self%volumes)) then
      do m = 1_I4P, self%n_volumes
         if (self%volumes(m)%active .and. self%volumes(m)%tf%min_visible_u8 <= 255_I4P) then
            do_vol = .true. ; exit
         endif
      enddo
   endif
   fy_p = real(0.5_R8P * real(h, R8P) / tan(0.5_R8P * min(max(self%camera%fov_deg, 1.0_R8P), 170.0_R8P) * PI_R8 / 180.0_R8P), R4P)
   sc_o = real(0.5_R8P * real(h, R8P) / max(self%camera%eff_ortho, 1.0e-12_R8P), R4P)
   inv_fy = 1.0_R4P / max(fy_p, 1.0e-12_R4P)
   inv_so = 1.0_R4P / max(sc_o, 1.0e-12_R4P)
   hw = 0.5_R4P * real(w, R4P) ; hh = 0.5_R4P * real(h, R4P)
   zn = real(self%camera%eff_near, R4P)

   use_gpu = gpu_is_available() .and. ((.not. do_vol) .or. (self%n_volumes == 1_I4P))
   ts = merge(GPU_TILE_SIZE, TILE_SIZE, use_gpu)
   ntx = (w + ts - 1_I4P) / ts
   nty = (h + ts - 1_I4P) / ts
   ntiles = ntx * nty

   call project_scene_triangles(self, w, h, ts, ntx, nty, fy_p, sc_o, pt, ao_rad, translucent_only=.true.)
   if (pt%n < 1_I4P) then
      if (do_vol) then
         if (self%n_volumes == 1_I4P) then
            call raycast_volume_composite(self%volumes(1), self%camera%position, self%camera%right, self%camera%cam_up, &
                                          self%camera%forward, self%camera%fov_deg, self%camera%orthographic, &
                                          self%camera%eff_ortho, self%camera%eff_near, w, h, rgb, zbuf)
         else
            call raycast_multivolume_composite(self%volumes, self%n_volumes, self%camera%position, self%camera%right, &
                                               self%camera%cam_up, self%camera%forward, self%camera%fov_deg, &
                                               self%camera%orthographic, self%camera%eff_ortho, self%camera%eff_near, &
                                               w, h, rgb, zbuf)
         endif
      endif
      return
   endif

   ! Deterministic tile binning in ascending triangle index order
   allocate(tile_cnt(ntiles), tile_off(ntiles + 1_I4P), tile_cur(ntiles))
   tile_cnt = 0_I4P
   do it = 1_I4P, pt%n
      do ty = pt%ty0(it), pt%ty1(it)
         do tx = pt%tx0(it), pt%tx1(it)
            tid = (ty - 1_I4P) * ntx + tx
            tile_cnt(tid) = tile_cnt(tid) + 1_I4P
         enddo
      enddo
   enddo
   tile_off(1) = 1_I4P
   do tid = 1_I4P, ntiles
      tile_off(tid + 1_I4P) = tile_off(tid) + tile_cnt(tid)
      tile_cur(tid) = tile_off(tid)
   enddo
   n_ttris = tile_off(ntiles + 1_I4P) - 1_I4P
   allocate(tile_tris(max(n_ttris, 1_I4P)))
   do it = 1_I4P, pt%n
      do ty = pt%ty0(it), pt%ty1(it)
         do tx = pt%tx0(it), pt%tx1(it)
            tid = (ty - 1_I4P) * ntx + tx
            tile_tris(tile_cur(tid)) = it
            tile_cur(tid) = tile_cur(tid) + 1_I4P
         enddo
      enddo
   enddo

   ! View-space studio lights & world-space camera basis (matches render_opaque)
   cpos = real(self%camera%position, R4P)
   cr = real(self%camera%right, R4P) ; cu = real(self%camera%cam_up, R4P) ; cf = real(self%camera%forward, R4P)
   if (self%custom_light) then
      lkey = [dot_product(self%custom_light_dir, cr), dot_product(self%custom_light_dir, cu), &
              dot_product(self%custom_light_dir, cf)]
      lkey = lkey / max(sqrt(sum(lkey * lkey)), 1.0e-20_R4P)
      lkey_w = self%custom_light_dir / max(sqrt(sum(self%custom_light_dir * self%custom_light_dir)), 1.0e-20_R4P)
   else
      lkey = [ 0.42_R4P,  0.55_R4P, -0.72_R4P] ; lkey = lkey / sqrt(sum(lkey * lkey))
      lkey_w = 0.42_R4P * cr + 0.55_R4P * cu - 0.72_R4P * cf
      lkey_w = lkey_w / max(sqrt(sum(lkey_w * lkey_w)), 1.0e-20_R4P)
   endif
   lfill = [-0.65_R4P, -0.25_R4P, -0.72_R4P] ; lfill = lfill / sqrt(sum(lfill * lfill))
   lrim  = [ 0.00_R4P,  0.70_R4P,  0.71_R4P] ; lrim  = lrim  / sqrt(sum(lrim  * lrim))

   ! World-space cutaway & volumetric self-shadow preparation for depth-interleaved volume raycasting
   cut_a1 = 2_I4P ; cut_a2 = 3_I4P ; cam_az = [1.0_R4P, 0.0_R4P] ; cos_cut = 1.0_R4P
   if (do_vol .and. self%n_volumes == 1_I4P) then
      select case (self%volumes(1)%cutaway_axis)
      case (1_I4P) ; cut_a1 = 2_I4P ; cut_a2 = 3_I4P
      case (2_I4P) ; cut_a1 = 1_I4P ; cut_a2 = 3_I4P
      case default ; cut_a1 = 1_I4P ; cut_a2 = 2_I4P
      endselect
      cam_az = [cpos(cut_a1), cpos(cut_a2)]
      r_uv = sqrt(cam_az(1) * cam_az(1) + cam_az(2) * cam_az(2))
      if (r_uv > 1.0e-12_R4P) then
         cam_az = cam_az / r_uv
      else
         cam_az = [1.0_R4P, 0.0_R4P]
      endif
      cos_cut = real(cos(0.5_R8P * real(self%volumes(1)%cutaway_angle, R8P) * PI_R8 / 180.0_R8P), R4P)
      if (self%volumes(1)%vol_shadows) then
         if (self%has_last_smap) then
            call self%volumes(1)%compute_light_transmittance(lkey_w, smap=self%last_smap, sm_lr=self%last_sm_lr, &
                                                             sm_lu=self%last_sm_lu, sm_lf=self%last_sm_lf, &
                                                             sm_umin=self%last_sm_umin, sm_vmin=self%last_sm_vmin, &
                                                             sm_inv_s=self%last_sm_inv_s, sm_bias=self%last_sm_bias)
         else
            call self%volumes(1)%compute_light_transmittance(lkey_w)
         endif
      endif
   endif

   ! GPU K-buffer (`K = 8`) + optional inline FP32/u8 volume raycasting path
   if (use_gpu .and. self%n_meshes > 0_I4P) then
      allocate(tri_xy(7, pt%n), tri_attr(15, pt%n))
      !$omp parallel do default(none) shared(pt, tri_xy, tri_attr) private(it) schedule(static)
      do it = 1_I4P, pt%n
         tri_xy(1, it) = pt%sx0(it)      ; tri_xy(2, it) = pt%sy0(it)
         tri_xy(3, it) = pt%sx1(it)      ; tri_xy(4, it) = pt%sy1(it)
         tri_xy(5, it) = pt%sx2(it)      ; tri_xy(6, it) = pt%sy2(it)
         tri_xy(7, it) = pt%inv_area(it)
         tri_attr(1, it)  = pt%iz0(it) ; tri_attr(2, it)  = pt%iz1(it) ; tri_attr(3, it)  = pt%iz2(it)
         tri_attr(4, it)  = pt%n0x(it) ; tri_attr(5, it)  = pt%n0y(it) ; tri_attr(6, it)  = pt%n0z(it)
         tri_attr(7, it)  = pt%n1x(it) ; tri_attr(8, it)  = pt%n1y(it) ; tri_attr(9, it)  = pt%n1z(it)
         tri_attr(10, it) = pt%n2x(it) ; tri_attr(11, it) = pt%n2y(it) ; tri_attr(12, it) = pt%n2z(it)
         tri_attr(13, it) = pt%s0(it)  ; tri_attr(14, it) = pt%s1(it)  ; tri_attr(15, it) = pt%s2(it)
      enddo
      !$omp end parallel do

      allocate(mat_props(6, self%n_meshes), mat_col(3, self%n_meshes), mat_clim(2, self%n_meshes), &
               mat_usesc(self%n_meshes), mat_lut(3, 256, self%n_meshes))
      do m = 1_I4P, self%n_meshes
         mat_props(1, m) = self%meshes(m)%mat%ambient
         mat_props(2, m) = self%meshes(m)%mat%diffuse
         mat_props(3, m) = self%meshes(m)%mat%specular
         mat_props(4, m) = self%meshes(m)%mat%shininess
         mat_props(5, m) = merge(1.0_R4P, 0.0_R4P, self%meshes(m)%mat%two_sided)
         mat_props(6, m) = self%meshes(m)%mat%opacity
         mat_col(:, m)   = self%meshes(m)%mat%color
         mat_clim(:, m)  = self%meshes(m)%mat%clim
         mat_usesc(m)    = merge(1_I4P, 0_I4P, self%meshes(m)%mat%use_scalar)
         mat_lut(:, 1:256, m) = self%meshes(m)%mat%lut(:, 0:255)
      enddo

      ran_gpu = .false.
      if (do_vol) then
         call self%volumes(1)%upload_device()
         if (self%volumes(1)%on_device) then
            v_nux = size(self%volumes(1)%u8_dev, 1) ; v_nuy = size(self%volumes(1)%u8_dev, 2)
            v_nuz = size(self%volumes(1)%u8_dev, 3)
            v_nvx = size(self%volumes(1)%v32_dev, 1) ; v_nvy = size(self%volumes(1)%v32_dev, 2)
            v_nvz = size(self%volumes(1)%v32_dev, 3)
            v_nbx = self%volumes(1)%nbx ; v_nby = self%volumes(1)%nby ; v_nbz = self%volumes(1)%nbz
            v_bwx = size(self%volumes(1)%bow_dev, 1) ; v_bwy = size(self%volumes(1)%bow_dev, 2)
            v_bwz = size(self%volumes(1)%bow_dev, 3)
            v_tlx = size(self%volumes(1)%t_light_dev, 1) ; v_tly = size(self%volumes(1)%t_light_dev, 2)
            v_tlz = size(self%volumes(1)%t_light_dev, 3)
            v_bsw = 8.0_R4P * self%volumes(1)%spacing
            v_step_w = self%volumes(1)%sample_step * minval(self%volumes(1)%spacing)
            v_do_cut  = self%volumes(1)%cutaway .and. self%volumes(1)%cutaway_angle > 0.0_R4P
            v_cut_bow = self%volumes(1)%cutaway_bow_only .and. self%volumes(1)%has_bow
            v_vshad   = self%volumes(1)%vol_shadows .and. self%volumes(1)%has_t_light
            call render_translucent_gpu(self%gpu_cache, w, h, ts, ntx, ntiles, pt%n, n_ttris, self%n_meshes, &
                                        tri_xy, tri_attr, pt%mat_id(1:pt%n), tile_off, tile_tris, &
                                        mat_props, mat_col, mat_clim, mat_usesc, mat_lut, &
                                        is_ortho, inv_fy, inv_so, hw, hh, zn, lkey, lfill, lrim, &
                                        cpos, cr, cu, cf, lkey_w, .true., &
                                        self%volumes(1)%nx, self%volumes(1)%ny, self%volumes(1)%nz, &
                                        v_nux, v_nuy, v_nuz, v_nvx, v_nvy, v_nvz, &
                                        v_nbx, v_nby, v_nbz, v_bwx, v_bwy, v_bwz, v_tlx, v_tly, v_tlz, &
                                        self%volumes(1)%u8_dev, self%volumes(1)%v32_dev, self%volumes(1)%brick_max_dev, &
                                        self%volumes(1)%bow_dev, self%volumes(1)%t_light_dev, &
                                        self%volumes(1)%lut_rgb_dev, self%volumes(1)%lut_sigma_dev, &
                                        self%volumes(1)%use_fp32, self%volumes(1)%v_min, self%volumes(1)%v_inv_span, &
                                        self%volumes(1)%lo, self%volumes(1)%hi, self%volumes(1)%spacing, &
                                        self%volumes(1)%inv_sp, v_bsw, self%volumes(1)%tf%min_visible_u8, v_step_w, &
                                        self%volumes(1)%shade, self%volumes(1)%jitter, v_do_cut, v_cut_bow, &
                                        cut_a1, cut_a2, cam_az, cos_cut, &
                                        self%volumes(1)%ambient, self%volumes(1)%diffuse, self%volumes(1)%specular, &
                                        self%volumes(1)%shininess, v_vshad, self%volumes(1)%vol_shadow_strength, &
                                        self%volumes(1)%scattering_g, rgb, zbuf, ran_gpu)
         endif
      else
         call render_translucent_gpu(self%gpu_cache, w, h, ts, ntx, ntiles, pt%n, n_ttris, self%n_meshes, &
                                     tri_xy, tri_attr, pt%mat_id(1:pt%n), tile_off, tile_tris, &
                                     mat_props, mat_col, mat_clim, mat_usesc, mat_lut, &
                                     is_ortho, inv_fy, inv_so, hw, hh, zn, lkey, lfill, lrim, &
                                     cpos, cr, cu, cf, lkey_w, .false., &
                                     1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, &
                                     1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, 1_I4P, &
                                     self%gpu_cache%dum_i1_dev, self%gpu_cache%dum_r4_dev, self%gpu_cache%dum_i4_dev, &
                                     self%gpu_cache%dum_i1_dev, self%gpu_cache%dum_r4_dev, &
                                     self%gpu_cache%dum_lrgb_dev, self%gpu_cache%dum_lsig_dev, &
                                     .false., 0.0_R4P, 1.0_R4P, [0.0_R4P, 0.0_R4P, 0.0_R4P], [1.0_R4P, 1.0_R4P, 1.0_R4P], &
                                     [1.0_R4P, 1.0_R4P, 1.0_R4P], [1.0_R4P, 1.0_R4P, 1.0_R4P], &
                                     [8.0_R4P, 8.0_R4P, 8.0_R4P], 256_I4P, 0.5_R4P, &
                                     .false., .false., .false., .false., 2_I4P, 3_I4P, [1.0_R4P, 0.0_R4P], 1.0_R4P, &
                                     0.5_R4P, 0.5_R4P, 0.1_R4P, 20.0_R4P, .false., 0.0_R4P, 0.0_R4P, rgb, zbuf, ran_gpu)
      endif
      if (ran_gpu) return
      deallocate(tri_xy, tri_attr, mat_props, mat_col, mat_clim, mat_usesc, mat_lut)
   endif

   !$omp parallel default(none) &
   !$omp shared(ntiles, ntx, ts, w, h, tile_off, tile_tris, pt, self, is_ortho, do_vol, rgb, zbuf, &
   !$omp        lkey, lfill, lrim, inv_fy, inv_so, hw, hh, zn, cpos, cr, cu, cf, lkey_w, cam_az, cos_cut, cut_a1, cut_a2) &
   !$omp private(tcnt, tkz, tkrgb, tka, tid, tx, ty, x0, x1, y0, y1, t0, t1, k, t_idx, &
   !$omp         sx0, sy0, sx1, sy1, sx2, sy2, inv_a, mid, bx0, bx1, by0, by1, px, py, lx, ly, &
   !$omp         px_c, py_c, w0, w1, w2, iz, zv, nxv, nyv, nzv, nrm, sc, fidx, lut_i, alb, nvec, vdir, hvec, &
   !$omp         ndl1, ndl2, ndh, rim, amb, dif, spc, shi, spec_v, r_c, g_c, b_c, a_f, &
   !$omp         cnt, fk, ins, sh, acc_r, acc_g, acc_b, acc_a, one_ma, &
   !$omp         ro, rd, cos_th, inv_cos, sx_r, sy_r, t_prev, t_cur, t_op)
   allocate(tcnt(ts, ts), tkz(K_TRANS, ts, ts), &
            tkrgb(3, K_TRANS, ts, ts), tka(K_TRANS, ts, ts))
   !$omp do schedule(dynamic, 1)
   do tid = 1_I4P, ntiles
      t0 = tile_off(tid)
      t1 = tile_off(tid + 1_I4P) - 1_I4P
      if (t1 < t0 .and. .not. do_vol) cycle
      ty = (tid - 1_I4P) / ntx + 1_I4P
      tx = tid - (ty - 1_I4P) * ntx
      x0 = (tx - 1_I4P) * ts + 1_I4P ; x1 = min(tx * ts, w)
      y0 = (ty - 1_I4P) * ts + 1_I4P ; y1 = min(ty * ts, h)

      do ly = 1_I4P, y1 - y0 + 1_I4P
         do lx = 1_I4P, x1 - x0 + 1_I4P
            tcnt(lx, ly) = 0_I4P
         enddo
      enddo

      do k = t0, t1
         t_idx = tile_tris(k)
         sx0 = pt%sx0(t_idx) ; sy0 = pt%sy0(t_idx)
         sx1 = pt%sx1(t_idx) ; sy1 = pt%sy1(t_idx)
         sx2 = pt%sx2(t_idx) ; sy2 = pt%sy2(t_idx)
         inv_a = pt%inv_area(t_idx)
         mid = pt%mat_id(t_idx)
         a_f = self%meshes(mid)%mat%opacity
         amb = self%meshes(mid)%mat%ambient
         dif = self%meshes(mid)%mat%diffuse
         spc = self%meshes(mid)%mat%specular
         shi = self%meshes(mid)%mat%shininess

         bx0 = max(x0, int(floor(min(sx0, min(sx1, sx2))), I4P) + 1_I4P)
         bx1 = min(x1, int(ceiling(max(sx0, max(sx1, sx2))), I4P))
         by0 = max(y0, int(floor(min(sy0, min(sy1, sy2))), I4P) + 1_I4P)
         by1 = min(y1, int(ceiling(max(sy0, max(sy1, sy2))), I4P))
         if (bx1 < bx0 .or. by1 < by0) cycle

         do py = by0, by1
            ly = py - y0 + 1_I4P
            py_c = real(py, R4P) - 0.5_R4P
            do px = bx0, bx1
               px_c = real(px, R4P) - 0.5_R4P
               w0 = (sx2 - sx1) * (py_c - sy1) - (sy2 - sy1) * (px_c - sx1)
               if (w0 < 0.0_R4P) cycle
               w1 = (sx0 - sx2) * (py_c - sy2) - (sy0 - sy2) * (px_c - sx2)
               if (w1 < 0.0_R4P) cycle
               w2 = (sx1 - sx0) * (py_c - sy0) - (sy1 - sy0) * (px_c - sx0)
               if (w2 < 0.0_R4P) cycle

               w0 = w0 * inv_a ; w1 = w1 * inv_a ; w2 = w2 * inv_a
               if (is_ortho) then
                  zv = w0 * pt%iz0(t_idx) + w1 * pt%iz1(t_idx) + w2 * pt%iz2(t_idx)
               else
                  iz = w0 * pt%iz0(t_idx) + w1 * pt%iz1(t_idx) + w2 * pt%iz2(t_idx)
                  if (iz <= 1.0e-20_R4P) cycle
                  zv = 1.0_R4P / iz
               endif
               ! Exact opaque Z-buffer rejection: zero bleed-through behind opaque geometry
               if (zv >= zbuf(px, py)) cycle

               lx = px - x0 + 1_I4P
               cnt = tcnt(lx, ly)
               if (cnt == K_TRANS) then
                  if (zv >= tkz(K_TRANS, lx, ly)) cycle
               endif

               if (is_ortho) then
                  nxv = w0 * pt%n0x(t_idx) + w1 * pt%n1x(t_idx) + w2 * pt%n2x(t_idx)
                  nyv = w0 * pt%n0y(t_idx) + w1 * pt%n1y(t_idx) + w2 * pt%n2y(t_idx)
                  nzv = w0 * pt%n0z(t_idx) + w1 * pt%n1z(t_idx) + w2 * pt%n2z(t_idx)
               else
                  nxv = (w0 * pt%n0x(t_idx) + w1 * pt%n1x(t_idx) + w2 * pt%n2x(t_idx)) * zv
                  nyv = (w0 * pt%n0y(t_idx) + w1 * pt%n1y(t_idx) + w2 * pt%n2y(t_idx)) * zv
                  nzv = (w0 * pt%n0z(t_idx) + w1 * pt%n1z(t_idx) + w2 * pt%n2z(t_idx)) * zv
               endif
               nrm = sqrt(nxv * nxv + nyv * nyv + nzv * nzv)
               if (nrm > 1.0e-20_R4P) then
                  nvec = [nxv / nrm, nyv / nrm, nzv / nrm]
               else
                  nvec = [0.0_R4P, 0.0_R4P, -1.0_R4P]
               endif
               if (is_ortho) then
                  vdir = [0.0_R4P, 0.0_R4P, -1.0_R4P]
               else
                  vdir = [-(px_c - hw) * inv_fy, (py_c - hh) * inv_fy, -1.0_R4P]
                  vdir = vdir / sqrt(sum(vdir * vdir))
               endif
               if (self%meshes(mid)%mat%two_sided) then
                  if (dot_product(nvec, vdir) < 0.0_R4P) nvec = -nvec
               endif

               if (self%meshes(mid)%mat%use_scalar) then
                  if (is_ortho) then
                     sc = w0 * pt%s0(t_idx) + w1 * pt%s1(t_idx) + w2 * pt%s2(t_idx)
                  else
                     sc = (w0 * pt%s0(t_idx) + w1 * pt%s1(t_idx) + w2 * pt%s2(t_idx)) * zv
                  endif
                  fidx = (sc - self%meshes(mid)%mat%clim(1)) / &
                         max(self%meshes(mid)%mat%clim(2) - self%meshes(mid)%mat%clim(1), 1.0e-20_R4P)
                  lut_i = min(255_I4P, max(0_I4P, nint(255.0_R4P * min(1.0_R4P, max(0.0_R4P, fidx)), I4P)))
                  alb = self%meshes(mid)%mat%lut(:, lut_i)
               else
                  alb = self%meshes(mid)%mat%color
               endif

               ndl1 = max(0.0_R4P, dot_product(nvec, lkey))
               ndl2 = max(0.0_R4P, dot_product(nvec, lfill))
               rim  = max(0.0_R4P, dot_product(nvec, lrim))
               hvec = lkey + vdir
               hvec = hvec / max(sqrt(sum(hvec * hvec)), 1.0e-20_R4P)
               ndh  = max(0.0_R4P, dot_product(nvec, hvec))
               if (ndl1 > 0.0_R4P .and. ndh > 1.0e-3_R4P) then
                  spec_v = spc * (ndh**shi)
               else
                  spec_v = 0.0_R4P
               endif
               r_c = amb + dif * (0.78_R4P * ndl1 + 0.22_R4P * ndl2) + 0.08_R4P * rim
               g_c = min(1.0_R4P, max(0.0_R4P, alb(2) * r_c + spec_v))
               b_c = min(1.0_R4P, max(0.0_R4P, alb(3) * r_c + spec_v))
               r_c = min(1.0_R4P, max(0.0_R4P, alb(1) * r_c + spec_v))

               ! Insert fragment into ascending-depth K-buffer (strictly deterministic)
               ins = cnt + 1_I4P
               do fk = 1_I4P, cnt
                  if (zv < tkz(fk, lx, ly)) then
                     ins = fk
                     exit
                  endif
               enddo
               if (ins <= K_TRANS) then
                  cnt = min(cnt + 1_I4P, K_TRANS)
                  do sh = cnt, ins + 1_I4P, -1_I4P
                     tkz(sh, lx, ly) = tkz(sh - 1_I4P, lx, ly)
                     tkrgb(:, sh, lx, ly) = tkrgb(:, sh - 1_I4P, lx, ly)
                     tka(sh, lx, ly) = tka(sh - 1_I4P, lx, ly)
                  enddo
                  tkz(ins, lx, ly) = zv
                  tkrgb(1, ins, lx, ly) = r_c
                  tkrgb(2, ins, lx, ly) = g_c
                  tkrgb(3, ins, lx, ly) = b_c
                  tka(ins, lx, ly) = a_f
                  tcnt(lx, ly) = cnt
               endif
            enddo
         enddo
      enddo

      ! Front-to-back Porter-Duff composite over opaque rgb (interleaved with volume if active)
      do ly = 1_I4P, y1 - y0 + 1_I4P
         py = y0 + ly - 1_I4P
         sy_r = hh - (real(py, R4P) - 0.5_R4P)
         do lx = 1_I4P, x1 - x0 + 1_I4P
            px = x0 + lx - 1_I4P
            cnt = tcnt(lx, ly)
            if (cnt == 0_I4P .and. .not. do_vol) cycle

            acc_r = 0.0_R4P ; acc_g = 0.0_R4P ; acc_b = 0.0_R4P ; acc_a = 0.0_R4P
            if (do_vol) then
               sx_r = (real(px, R4P) - 0.5_R4P) - hw
               if (is_ortho) then
                  ro = cpos + (sx_r * inv_so) * cr + (sy_r * inv_so) * cu
                  rd = cf
                  inv_cos = 1.0_R4P
               else
                  ro = cpos
                  rd = (sx_r * inv_fy) * cr + (sy_r * inv_fy) * cu + cf
                  cos_th = 1.0_R4P / sqrt(rd(1) * rd(1) + rd(2) * rd(2) + rd(3) * rd(3))
                  rd = rd * cos_th
                  inv_cos = 1.0_R4P / cos_th
               endif
               if (zbuf(px, py) < Z_INF * 0.5_R4P) then
                  t_op = zbuf(px, py) * inv_cos
               else
                  t_op = Z_INF
               endif
               t_prev = zn * inv_cos
               do fk = 1_I4P, cnt
                  t_cur = min(tkz(fk, lx, ly) * inv_cos, t_op)
                  if (self%n_volumes == 1_I4P) then
                     call raycast_volume_ray(self%volumes(1), ro, rd, px, py, t_prev, t_cur, lkey_w, cam_az, cos_cut, &
                                             cut_a1, cut_a2, acc_r, acc_g, acc_b, acc_a)
                  else
                     call raycast_multivolume_ray(self%volumes, self%n_volumes, ro, rd, px, py, t_prev, t_cur, &
                                                  lkey_w, cpos, acc_r, acc_g, acc_b, acc_a)
                  endif
                  one_ma = 1.0_R4P - acc_a
                  a_f = tka(fk, lx, ly)
                  acc_r = acc_r + one_ma * a_f * tkrgb(1, fk, lx, ly)
                  acc_g = acc_g + one_ma * a_f * tkrgb(2, fk, lx, ly)
                  acc_b = acc_b + one_ma * a_f * tkrgb(3, fk, lx, ly)
                  acc_a = acc_a + one_ma * a_f
                  t_prev = t_cur
                  if (acc_a >= 0.995_R4P) exit
               enddo
               if (acc_a < 0.995_R4P) then
                  if (self%n_volumes == 1_I4P) then
                     call raycast_volume_ray(self%volumes(1), ro, rd, px, py, t_prev, t_op, lkey_w, cam_az, cos_cut, &
                                             cut_a1, cut_a2, acc_r, acc_g, acc_b, acc_a)
                  else
                     call raycast_multivolume_ray(self%volumes, self%n_volumes, ro, rd, px, py, t_prev, t_op, &
                                                  lkey_w, cpos, acc_r, acc_g, acc_b, acc_a)
                  endif
               endif
            else
               do fk = 1_I4P, cnt
                  one_ma = 1.0_R4P - acc_a
                  a_f = tka(fk, lx, ly)
                  acc_r = acc_r + one_ma * a_f * tkrgb(1, fk, lx, ly)
                  acc_g = acc_g + one_ma * a_f * tkrgb(2, fk, lx, ly)
                  acc_b = acc_b + one_ma * a_f * tkrgb(3, fk, lx, ly)
                  acc_a = acc_a + one_ma * a_f
                  if (acc_a >= 0.995_R4P) exit
               enddo
            endif

            if (acc_a > 0.0_R4P) then
               one_ma = 1.0_R4P - acc_a
               rgb(1, px, py) = min(1.0_R4P, max(0.0_R4P, acc_r + one_ma * rgb(1, px, py)))
               rgb(2, px, py) = min(1.0_R4P, max(0.0_R4P, acc_g + one_ma * rgb(2, px, py)))
               rgb(3, px, py) = min(1.0_R4P, max(0.0_R4P, acc_b + one_ma * rgb(3, px, py)))
            endif
         enddo
      enddo
   enddo
   !$omp end do
   deallocate(tcnt, tkz, tkrgb, tka)
   !$omp end parallel
   endsubroutine render_translucent

   subroutine render(self, rgba, iostat, iomsg)
   !< Render `self` into 8-bit `rgba(4, width, height)` (with optional 2x2 SSAA).
   class(scene3d_object),         intent(inout) :: self   !< Scene.
   integer(I4P), allocatable,     intent(out)   :: rgba(:,:,:) !< Rendered RGBA pixels (`0..255`).
   integer(I4P),                  intent(out)   :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg  !< Error message.
   integer(I4P)                                 :: w, h, rw, rh, px, py, qx, qy, m !< Dims & indices.
   real(R4P), allocatable                       :: rgb(:,:,:), zbuf(:,:) !< Frame buffers.
   real(R4P)                                    :: r_a, g_a, b_a         !< SSAA averages.
   real(R8P)                                    :: sbmin(3), sbmax(3)    !< Scene geometry bounds.
   logical                                      :: has_trans, has_bnds   !< Scene flags.
   integer(I4P)                                 :: iv                    !< Vertex counter.

   iostat = 0_I4P
   iomsg = ''
   w = self%width ; h = self%height
   if (w < 1_I4P .or. h < 1_I4P) then
      iostat = 1_I4P ; iomsg = 'scene3d%render: invalid dimensions' ; return
   endif
   if (self%ssaa) then
      rw = 2_I4P * w ; rh = 2_I4P * h
   else
      rw = w ; rh = h
   endif

   call self%render_opaque(rw, rh, rgb, zbuf)
   has_trans = .false.
   do m = 1_I4P, self%n_meshes
      if (self%meshes(m)%mat%opacity < 0.999_R4P .and. self%meshes(m)%mat%opacity > 1.0e-4_R4P) then
         has_trans = .true. ; exit
      endif
   enddo
   if (has_trans) then
      call self%render_translucent(rw, rh, rgb, zbuf)
   elseif (self%n_volumes == 1_I4P .and. allocated(self%volumes)) then
      if (self%volumes(1)%active) then
         if (self%custom_light .and. self%has_last_smap) then
            call raycast_volume_composite(self%volumes(1), self%camera%position, self%camera%right, self%camera%cam_up, &
                                          self%camera%forward, self%camera%fov_deg, self%camera%orthographic, &
                                          self%camera%eff_ortho, self%camera%eff_near, rw, rh, rgb, zbuf, &
                                          key_light=self%custom_light_dir, smap=self%last_smap, sm_lr=self%last_sm_lr, &
                                          sm_lu=self%last_sm_lu, sm_lf=self%last_sm_lf, sm_umin=self%last_sm_umin, &
                                          sm_vmin=self%last_sm_vmin, sm_inv_s=self%last_sm_inv_s, sm_bias=self%last_sm_bias)
         elseif (self%custom_light) then
            call raycast_volume_composite(self%volumes(1), self%camera%position, self%camera%right, self%camera%cam_up, &
                                          self%camera%forward, self%camera%fov_deg, self%camera%orthographic, &
                                          self%camera%eff_ortho, self%camera%eff_near, rw, rh, rgb, zbuf, &
                                          key_light=self%custom_light_dir)
         elseif (self%has_last_smap) then
            call raycast_volume_composite(self%volumes(1), self%camera%position, self%camera%right, self%camera%cam_up, &
                                          self%camera%forward, self%camera%fov_deg, self%camera%orthographic, &
                                          self%camera%eff_ortho, self%camera%eff_near, rw, rh, rgb, zbuf, &
                                          smap=self%last_smap, sm_lr=self%last_sm_lr, sm_lu=self%last_sm_lu, &
                                          sm_lf=self%last_sm_lf, sm_umin=self%last_sm_umin, sm_vmin=self%last_sm_vmin, &
                                          sm_inv_s=self%last_sm_inv_s, sm_bias=self%last_sm_bias)
         else
            call raycast_volume_composite(self%volumes(1), self%camera%position, self%camera%right, self%camera%cam_up, &
                                          self%camera%forward, self%camera%fov_deg, self%camera%orthographic, &
                                          self%camera%eff_ortho, self%camera%eff_near, rw, rh, rgb, zbuf)
         endif
      endif
   elseif (self%n_volumes > 1_I4P .and. allocated(self%volumes)) then
      if (self%custom_light .and. self%has_last_smap) then
         call raycast_multivolume_composite(self%volumes, self%n_volumes, self%camera%position, self%camera%right, &
                                            self%camera%cam_up, self%camera%forward, self%camera%fov_deg, &
                                            self%camera%orthographic, self%camera%eff_ortho, self%camera%eff_near, &
                                            rw, rh, rgb, zbuf, key_light=self%custom_light_dir, smap=self%last_smap, &
                                            sm_lr=self%last_sm_lr, sm_lu=self%last_sm_lu, sm_lf=self%last_sm_lf, &
                                            sm_umin=self%last_sm_umin, sm_vmin=self%last_sm_vmin, &
                                            sm_inv_s=self%last_sm_inv_s, sm_bias=self%last_sm_bias)
      elseif (self%custom_light) then
         call raycast_multivolume_composite(self%volumes, self%n_volumes, self%camera%position, self%camera%right, &
                                            self%camera%cam_up, self%camera%forward, self%camera%fov_deg, &
                                            self%camera%orthographic, self%camera%eff_ortho, self%camera%eff_near, &
                                            rw, rh, rgb, zbuf, key_light=self%custom_light_dir)
      elseif (self%has_last_smap) then
         call raycast_multivolume_composite(self%volumes, self%n_volumes, self%camera%position, self%camera%right, &
                                            self%camera%cam_up, self%camera%forward, self%camera%fov_deg, &
                                            self%camera%orthographic, self%camera%eff_ortho, self%camera%eff_near, &
                                            rw, rh, rgb, zbuf, smap=self%last_smap, sm_lr=self%last_sm_lr, &
                                            sm_lu=self%last_sm_lu, sm_lf=self%last_sm_lf, sm_umin=self%last_sm_umin, &
                                            sm_vmin=self%last_sm_vmin, sm_inv_s=self%last_sm_inv_s, sm_bias=self%last_sm_bias)
      else
         call raycast_multivolume_composite(self%volumes, self%n_volumes, self%camera%position, self%camera%right, &
                                            self%camera%cam_up, self%camera%forward, self%camera%fov_deg, &
                                            self%camera%orthographic, self%camera%eff_ortho, self%camera%eff_near, &
                                            rw, rh, rgb, zbuf)
      endif
   endif

   allocate(rgba(4, w, h))
   if (self%ssaa) then
      !$omp parallel do default(none) shared(w, h, rgb, rgba) private(px, py, qx, qy, r_a, g_a, b_a) schedule(static)
      do py = 1_I4P, h
         qy = 2_I4P * py - 1_I4P
         do px = 1_I4P, w
            qx = 2_I4P * px - 1_I4P
            r_a = 0.25_R4P * (rgb(1, qx, qy) + rgb(1, qx + 1_I4P, qy) + rgb(1, qx, qy + 1_I4P) + rgb(1, qx + 1_I4P, qy + 1_I4P))
            g_a = 0.25_R4P * (rgb(2, qx, qy) + rgb(2, qx + 1_I4P, qy) + rgb(2, qx, qy + 1_I4P) + rgb(2, qx + 1_I4P, qy + 1_I4P))
            b_a = 0.25_R4P * (rgb(3, qx, qy) + rgb(3, qx + 1_I4P, qy) + rgb(3, qx, qy + 1_I4P) + rgb(3, qx + 1_I4P, qy + 1_I4P))
            rgba(1, px, py) = min(255_I4P, max(0_I4P, nint(255.0_R4P * r_a, I4P)))
            rgba(2, px, py) = min(255_I4P, max(0_I4P, nint(255.0_R4P * g_a, I4P)))
            rgba(3, px, py) = min(255_I4P, max(0_I4P, nint(255.0_R4P * b_a, I4P)))
            rgba(4, px, py) = 255_I4P
         enddo
      enddo
      !$omp end parallel do
   else
      !$omp parallel do default(none) shared(w, h, rgb, rgba) private(px, py) schedule(static)
      do py = 1_I4P, h
         do px = 1_I4P, w
            rgba(1, px, py) = min(255_I4P, max(0_I4P, nint(255.0_R4P * rgb(1, px, py), I4P)))
            rgba(2, px, py) = min(255_I4P, max(0_I4P, nint(255.0_R4P * rgb(2, px, py), I4P)))
            rgba(3, px, py) = min(255_I4P, max(0_I4P, nint(255.0_R4P * rgb(3, px, py), I4P)))
            rgba(4, px, py) = 255_I4P
         enddo
      enddo
      !$omp end parallel do
   endif

   if (self%axes_box%active .or. self%triad%active .or. self%scalebar%active) then
      sbmin = huge(1.0_R8P) ; sbmax = -huge(1.0_R8P) ; has_bnds = .false.
      do m = 1_I4P, self%n_meshes
         do iv = 1_I4P, self%meshes(m)%n_vertices
            sbmin(1) = min(sbmin(1), real(self%meshes(m)%vertices(1, iv), R8P))
            sbmin(2) = min(sbmin(2), real(self%meshes(m)%vertices(2, iv), R8P))
            sbmin(3) = min(sbmin(3), real(self%meshes(m)%vertices(3, iv), R8P))
            sbmax(1) = max(sbmax(1), real(self%meshes(m)%vertices(1, iv), R8P))
            sbmax(2) = max(sbmax(2), real(self%meshes(m)%vertices(2, iv), R8P))
            sbmax(3) = max(sbmax(3), real(self%meshes(m)%vertices(3, iv), R8P))
            has_bnds = .true.
         enddo
      enddo
      if (allocated(self%volumes)) then
         do iv = 1_I4P, self%n_volumes
            if (self%volumes(iv)%active) then
               sbmin = min(sbmin, real(self%volumes(iv)%lo, R8P))
               sbmax = max(sbmax, real(self%volumes(iv)%hi, R8P))
               has_bnds = .true.
            endif
         enddo
      endif
      if (.not. has_bnds) then
         sbmin = 0.0_R8P ; sbmax = 1.0_R8P
      endif
      call draw_scene3d_annotations(rgba, w, h, self%camera%position, self%camera%focal, self%camera%right, &
                                    self%camera%cam_up, self%camera%forward, self%camera%fov_deg, &
                                    self%camera%orthographic, self%camera%eff_ortho, self%camera%eff_near, &
                                    self%background, sbmin, sbmax, self%axes_box, self%triad, self%scalebar)
   endif

   if (allocated(self%last_rgb)) deallocate(self%last_rgb)
   if (allocated(self%last_zbuf)) deallocate(self%last_zbuf)
   call move_alloc(rgb, self%last_rgb)
   call move_alloc(zbuf, self%last_zbuf)
   endsubroutine render

   subroutine save(self, file, iostat, iomsg, effort)
   !< Render `self` and write standalone PNG `file` via `png_write`.
   class(scene3d_object),         intent(inout)        :: self   !< Scene.
   character(len=*),              intent(in)           :: file   !< Output PNG path.
   integer(I4P),                  intent(out)          :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg  !< Error message.
   integer(I4P),                  intent(in), optional :: effort !< Deflate effort.
   integer(I4P), allocatable                           :: rgba(:,:,:) !< Pixels.

   call self%render(rgba, iostat, iomsg)
   if (iostat /= 0_I4P) return
   call png_write(trim(file), rgba, effort=effort, iostat=iostat, iomsg=iomsg)
   endsubroutine save

   subroutine embed_in_figure(self, fig, iostat, iomsg)
   !< Render `self` and embed it into the current panel of `fig` via `fig%rgbimage`.
   class(scene3d_object),         intent(inout) :: self   !< Scene.
   type(figure_object),           intent(inout) :: fig    !< Destination figure.
   integer(I4P),                  intent(out)   :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out)   :: iomsg  !< Error message.
   integer(I4P), allocatable                    :: rgba(:,:,:) !< Pixels.
   real(R8P),    allocatable                    :: r(:,:), g(:,:), b(:,:), x(:), y(:) !< Channels & axes.
   integer(I4P)                                 :: w, h, px, py !< Counters.

   call self%render(rgba, iostat, iomsg)
   if (iostat /= 0_I4P) return
   w = self%width ; h = self%height
   allocate(r(w, h), g(w, h), b(w, h), x(w), y(h))
   do px = 1_I4P, w
      x(px) = real(px, R8P) - 0.5_R8P
   enddo
   do py = 1_I4P, h
      y(py) = real(py, R8P) - 0.5_R8P
      do px = 1_I4P, w
         ! rgbimage row 1 is y-min (bottom), whereas rgba row 1 is top
         r(px, py) = real(rgba(1, px, h - py + 1_I4P), R8P)
         g(px, py) = real(rgba(2, px, h - py + 1_I4P), R8P)
         b(px, py) = real(rgba(3, px, h - py + 1_I4P), R8P)
      enddo
   enddo
   call fig%rgbimage(r, g, b, x, y)
   call fig%set_xrange(0.0_R8P, real(w, R8P))
   call fig%set_yrange(0.0_R8P, real(h, R8P))
   endsubroutine embed_in_figure

   !--- Projection & Near-Plane Clipping -------------------------------------------------------------------------------

   subroutine project_scene_triangles(scene, w, h, tile_sz, ntx, nty, fy_p, sc_o, pt, ao_rad, translucent_only)
   !< Transform scene meshes to view space, clip against near plane, project to screen space, and compute tile bounds.
   type(scene3d_object), intent(in)           :: scene            !< Scene.
   integer(I4P),         intent(in)           :: w, h, tile_sz, ntx, nty !< Image & tile dimensions.
   real(R4P),            intent(in)           :: fy_p, sc_o       !< Perspective focal length & ortho scale.
   type(proj_tris_soa),  intent(out)          :: pt               !< Output projected triangle SoA.
   real(R4P),            intent(out)          :: ao_rad           !< Auto SSAO radius from visible scene extent.
   logical,              intent(in), optional :: translucent_only !< `.true.` translucent only; `.false.` opaque only.
   real(R4P)                                  :: cx, cy, cz, rx, ry, rz, ux, uy, uz, fx, fy, fz, zn, hw, hh
   real(R4P), allocatable                     :: vx(:), vy(:), vz(:), vnx(:), vny(:), vnz(:)
   real(R4P)                                  :: p0(3), p1(3), p2(3), n0(3), n1(3), n2(3), s0, s1, s2
   real(R4P)                                  :: p_in(3, 4), n_in(3, 4), s_in(4), p_out(3, 4), n_out(3, 4), s_out(4)
   real(R4P)                                  :: plo(3), phi(3), diag
   real(R4P)                                  :: iz0, iz1, iz2, sx0, sy0, sx1, sy1, sx2, sy2, area, tmp
   real(R4P)                                  :: minx, maxx, miny, maxy, rw, rh, inv_ts
   real(R4P)                                  :: a0x, a0y, a0z, a1x, a1y, a1z, a2x, a2y, a2z, q0, q1, q2
   integer(I4P)                               :: m, nv, nt, iv, t, i1, i2, i3, ntot, nclip, n_out_v, k, idx
   integer(I4P)                               :: tx0, tx1, ty0, ty1
   logical                                    :: is_ortho, has_s, want_trans, is_trans

   want_trans = .false.
   if (present(translucent_only)) want_trans = translucent_only
   cx = real(scene%camera%position(1), R4P)
   cy = real(scene%camera%position(2), R4P)
   cz = real(scene%camera%position(3), R4P)
   rx = real(scene%camera%right(1), R4P)  ; ry = real(scene%camera%right(2), R4P)  ; rz = real(scene%camera%right(3), R4P)
   ux = real(scene%camera%cam_up(1), R4P) ; uy = real(scene%camera%cam_up(2), R4P) ; uz = real(scene%camera%cam_up(3), R4P)
   fx = real(scene%camera%forward(1), R4P); fy = real(scene%camera%forward(2), R4P); fz = real(scene%camera%forward(3), R4P)
   zn = real(scene%camera%eff_near, R4P)
   is_ortho = scene%camera%orthographic
   hw = 0.5_R4P * real(w, R4P)
   hh = 0.5_R4P * real(h, R4P)
   rw = real(w, R4P) ; rh = real(h, R4P)
   inv_ts = 1.0_R4P / real(tile_sz, R4P)

   ntot = 0_I4P
   do m = 1_I4P, scene%n_meshes
      is_trans = scene%meshes(m)%mat%opacity < 0.999_R4P
      if (is_trans .neqv. want_trans) cycle
      if (want_trans .and. scene%meshes(m)%mat%opacity <= 1.0e-4_R4P) cycle
      ntot = ntot + scene%meshes(m)%n_triangles
   enddo
   call alloc_proj_soa(pt, max(ntot + 128_I4P, 256_I4P))

   plo = huge(1.0_R4P) ; phi = -huge(1.0_R4P)
   do m = 1_I4P, scene%n_meshes
      is_trans = scene%meshes(m)%mat%opacity < 0.999_R4P
      if (is_trans .neqv. want_trans) cycle
      if (want_trans .and. scene%meshes(m)%mat%opacity <= 1.0e-4_R4P) cycle
      nv = scene%meshes(m)%n_vertices
      nt = scene%meshes(m)%n_triangles
      if (nv < 1_I4P .or. nt < 1_I4P) cycle
      has_s = scene%meshes(m)%mat%use_scalar .and. allocated(scene%meshes(m)%scalars)
      allocate(vx(nv), vy(nv), vz(nv), vnx(nv), vny(nv), vnz(nv))

      !$omp parallel do default(none) &
      !$omp shared(nv, scene, m, cx, cy, cz, rx, ry, rz, ux, uy, uz, fx, fy, fz, vx, vy, vz, vnx, vny, vnz) &
      !$omp private(iv) schedule(static)
      do iv = 1_I4P, nv
         vx(iv)  = (scene%meshes(m)%vertices(1, iv) - cx) * rx + &
                   (scene%meshes(m)%vertices(2, iv) - cy) * ry + &
                   (scene%meshes(m)%vertices(3, iv) - cz) * rz
         vy(iv)  = (scene%meshes(m)%vertices(1, iv) - cx) * ux + &
                   (scene%meshes(m)%vertices(2, iv) - cy) * uy + &
                   (scene%meshes(m)%vertices(3, iv) - cz) * uz
         vz(iv)  = (scene%meshes(m)%vertices(1, iv) - cx) * fx + &
                   (scene%meshes(m)%vertices(2, iv) - cy) * fy + &
                   (scene%meshes(m)%vertices(3, iv) - cz) * fz
         vnx(iv) = scene%meshes(m)%normals(1, iv) * rx + &
                   scene%meshes(m)%normals(2, iv) * ry + &
                   scene%meshes(m)%normals(3, iv) * rz
         vny(iv) = scene%meshes(m)%normals(1, iv) * ux + &
                   scene%meshes(m)%normals(2, iv) * uy + &
                   scene%meshes(m)%normals(3, iv) * uz
         vnz(iv) = scene%meshes(m)%normals(1, iv) * fx + &
                   scene%meshes(m)%normals(2, iv) * fy + &
                   scene%meshes(m)%normals(3, iv) * fz
      enddo
      !$omp end parallel do

      do iv = 1_I4P, nv
         plo(1) = min(plo(1), vx(iv)) ; phi(1) = max(phi(1), vx(iv))
         plo(2) = min(plo(2), vy(iv)) ; phi(2) = max(phi(2), vy(iv))
         plo(3) = min(plo(3), vz(iv)) ; phi(3) = max(phi(3), vz(iv))
      enddo

      do t = 1_I4P, nt
         i1 = scene%meshes(m)%triangles(1, t)
         i2 = scene%meshes(m)%triangles(2, t)
         i3 = scene%meshes(m)%triangles(3, t)
         if (vz(i1) < zn .and. vz(i2) < zn .and. vz(i3) < zn) cycle
         if (has_s) then
            s0 = scene%meshes(m)%scalars(i1) ; s1 = scene%meshes(m)%scalars(i2) ; s2 = scene%meshes(m)%scalars(i3)
         else
            s0 = 0.0_R4P ; s1 = 0.0_R4P ; s2 = 0.0_R4P
         endif

         if (vz(i1) >= zn .and. vz(i2) >= zn .and. vz(i3) >= zn) then
            ! Inlined unclipped fast path (99.9% of triangles: zero subroutine call or temp-array overhead)
            if (is_ortho) then
               iz0 = vz(i1) ; iz1 = vz(i2) ; iz2 = vz(i3)
               sx0 = hw + sc_o * vx(i1) ; sy0 = hh - sc_o * vy(i1)
               sx1 = hw + sc_o * vx(i2) ; sy1 = hh - sc_o * vy(i2)
               sx2 = hw + sc_o * vx(i3) ; sy2 = hh - sc_o * vy(i3)
               a0x = vnx(i1) ; a0y = vny(i1) ; a0z = vnz(i1)
               a1x = vnx(i2) ; a1y = vny(i2) ; a1z = vnz(i2)
               a2x = vnx(i3) ; a2y = vny(i3) ; a2z = vnz(i3)
               q0 = s0 ; q1 = s1 ; q2 = s2
            else
               iz0 = 1.0_R4P / vz(i1) ; iz1 = 1.0_R4P / vz(i2) ; iz2 = 1.0_R4P / vz(i3)
               sx0 = hw + fy_p * vx(i1) * iz0 ; sy0 = hh - fy_p * vy(i1) * iz0
               sx1 = hw + fy_p * vx(i2) * iz1 ; sy1 = hh - fy_p * vy(i2) * iz1
               sx2 = hw + fy_p * vx(i3) * iz2 ; sy2 = hh - fy_p * vy(i3) * iz2
               a0x = vnx(i1) * iz0 ; a0y = vny(i1) * iz0 ; a0z = vnz(i1) * iz0
               a1x = vnx(i2) * iz1 ; a1y = vny(i2) * iz1 ; a1z = vnz(i2) * iz1
               a2x = vnx(i3) * iz2 ; a2y = vny(i3) * iz2 ; a2z = vnz(i3) * iz2
               q0 = s0 * iz0 ; q1 = s1 * iz1 ; q2 = s2 * iz2
            endif
            minx = min(sx0, min(sx1, sx2)) ; maxx = max(sx0, max(sx1, sx2))
            miny = min(sy0, min(sy1, sy2)) ; maxy = max(sy0, max(sy1, sy2))
            if (maxx < 0.0_R4P .or. minx >= rw .or. maxy < 0.0_R4P .or. miny >= rh) cycle
            area = (sx1 - sx0) * (sy2 - sy0) - (sy1 - sy0) * (sx2 - sx0)
            if (abs(area) < 1.0e-6_R4P) cycle
            if (area < 0.0_R4P) then
               tmp = sx1 ; sx1 = sx2 ; sx2 = tmp ; tmp = sy1 ; sy1 = sy2 ; sy2 = tmp
               tmp = iz1 ; iz1 = iz2 ; iz2 = tmp ; tmp = q1  ; q1  = q2  ; q2  = tmp
               tmp = a1x ; a1x = a2x ; a2x = tmp ; tmp = a1y ; a1y = a2y ; a2y = tmp
               tmp = a1z ; a1z = a2z ; a2z = tmp
               area = -area
            endif
            tx0 = max(1_I4P, int(floor(minx * inv_ts), I4P) + 1_I4P)
            tx1 = min(ntx,   int(floor(maxx * inv_ts), I4P) + 1_I4P)
            ty0 = max(1_I4P, int(floor(miny * inv_ts), I4P) + 1_I4P)
            ty1 = min(nty,   int(floor(maxy * inv_ts), I4P) + 1_I4P)
            if (tx1 < tx0 .or. ty1 < ty0) cycle
            if (pt%n >= pt%cap) call grow_proj_soa(pt)
            pt%n = pt%n + 1_I4P
            idx = pt%n
            pt%sx0(idx) = sx0 ; pt%sy0(idx) = sy0
            pt%sx1(idx) = sx1 ; pt%sy1(idx) = sy1
            pt%sx2(idx) = sx2 ; pt%sy2(idx) = sy2
            pt%iz0(idx) = iz0 ; pt%iz1(idx) = iz1 ; pt%iz2(idx) = iz2
            pt%n0x(idx) = a0x ; pt%n0y(idx) = a0y ; pt%n0z(idx) = a0z
            pt%n1x(idx) = a1x ; pt%n1y(idx) = a1y ; pt%n1z(idx) = a1z
            pt%n2x(idx) = a2x ; pt%n2y(idx) = a2y ; pt%n2z(idx) = a2z
            pt%s0(idx) = q0 ; pt%s1(idx) = q1 ; pt%s2(idx) = q2
            pt%inv_area(idx) = 1.0_R4P / area
            pt%tx0(idx) = tx0 ; pt%tx1(idx) = tx1 ; pt%ty0(idx) = ty0 ; pt%ty1(idx) = ty1
            pt%mat_id(idx) = m
         else
            p0 = [vx(i1), vy(i1), vz(i1)] ; p1 = [vx(i2), vy(i2), vz(i2)] ; p2 = [vx(i3), vy(i3), vz(i3)]
            n0 = [vnx(i1), vny(i1), vnz(i1)] ; n1 = [vnx(i2), vny(i2), vnz(i2)] ; n2 = [vnx(i3), vny(i3), vnz(i3)]
            p_in(:, 1) = p0 ; p_in(:, 2) = p1 ; p_in(:, 3) = p2
            n_in(:, 1) = n0 ; n_in(:, 2) = n1 ; n_in(:, 3) = n2
            s_in(1) = s0    ; s_in(2) = s1    ; s_in(3) = s2
            call clip_near_plane(p_in, n_in, s_in, 3_I4P, zn, p_out, n_out, s_out, n_out_v)
            do k = 1_I4P, n_out_v - 2_I4P
               call emit_projected_tri(pt, p_out(:, 1), p_out(:, k + 1_I4P), p_out(:, k + 2_I4P), &
                                       n_out(:, 1), n_out(:, k + 1_I4P), n_out(:, k + 2_I4P), &
                                       s_out(1), s_out(k + 1_I4P), s_out(k + 2_I4P), &
                                       m, w, h, tile_sz, ntx, nty, hw, hh, fy_p, sc_o, is_ortho)
            enddo
         endif
      enddo
      deallocate(vx, vy, vz, vnx, vny, vnz)
   enddo

   if (phi(1) > plo(1)) then
      diag = sqrt((phi(1) - plo(1))**2 + (phi(2) - plo(2))**2 + (phi(3) - plo(3))**2)
      ao_rad = 0.035_R4P * max(diag, 1.0e-4_R4P)
   else
      ao_rad = 0.05_R4P
   endif
   nclip = pt%n
   endsubroutine project_scene_triangles

   subroutine emit_projected_tri(pt, p0, p1, p2, n0, n1, n2, s0, s1, s2, mid, w, h, tile_sz, ntx, nty, hw, hh, fy_p, sc_o, is_ortho)
   !< Project one near-clipped triangle to screen space, orient positively, and append to SoA if on-screen.
   type(proj_tris_soa), intent(inout) :: pt
   real(R4P),           intent(in)    :: p0(3), p1(3), p2(3), n0(3), n1(3), n2(3), s0, s1, s2
   integer(I4P),        intent(in)    :: mid, w, h, tile_sz, ntx, nty
   real(R4P),           intent(in)    :: hw, hh, fy_p, sc_o
   logical,             intent(in)    :: is_ortho
   real(R4P)                          :: iz0, iz1, iz2, sx0, sy0, sx1, sy1, sx2, sy2, area
   real(R4P)                          :: minx, maxx, miny, maxy, tmp
   real(R4P)                          :: a0(3), a1(3), a2(3), q0, q1, q2
   integer(I4P)                       :: idx, tx0, tx1, ty0, ty1

   if (is_ortho) then
      iz0 = p0(3) ; iz1 = p1(3) ; iz2 = p2(3)
      sx0 = hw + sc_o * p0(1) ; sy0 = hh - sc_o * p0(2)
      sx1 = hw + sc_o * p1(1) ; sy1 = hh - sc_o * p1(2)
      sx2 = hw + sc_o * p2(1) ; sy2 = hh - sc_o * p2(2)
      a0 = n0 ; a1 = n1 ; a2 = n2
      q0 = s0 ; q1 = s1 ; q2 = s2
   else
      iz0 = 1.0_R4P / p0(3) ; iz1 = 1.0_R4P / p1(3) ; iz2 = 1.0_R4P / p2(3)
      sx0 = hw + fy_p * p0(1) * iz0 ; sy0 = hh - fy_p * p0(2) * iz0
      sx1 = hw + fy_p * p1(1) * iz1 ; sy1 = hh - fy_p * p1(2) * iz1
      sx2 = hw + fy_p * p2(1) * iz2 ; sy2 = hh - fy_p * p2(2) * iz2
      a0 = n0 * iz0 ; a1 = n1 * iz1 ; a2 = n2 * iz2
      q0 = s0 * iz0 ; q1 = s1 * iz1 ; q2 = s2 * iz2
   endif

   minx = min(sx0, min(sx1, sx2)) ; maxx = max(sx0, max(sx1, sx2))
   miny = min(sy0, min(sy1, sy2)) ; maxy = max(sy0, max(sy1, sy2))
   if (maxx < 0.0_R4P .or. minx >= real(w, R4P) .or. maxy < 0.0_R4P .or. miny >= real(h, R4P)) return

   area = (sx1 - sx0) * (sy2 - sy0) - (sy1 - sy0) * (sx2 - sx0)
   if (abs(area) < 1.0e-6_R4P) return
   if (area < 0.0_R4P) then
      ! Swap vertices 1 and 2 so signed area is positive
      tmp = sx1 ; sx1 = sx2 ; sx2 = tmp
      tmp = sy1 ; sy1 = sy2 ; sy2 = tmp
      tmp = iz1 ; iz1 = iz2 ; iz2 = tmp
      tmp = q1  ; q1  = q2  ; q2  = tmp
      tmp = a1(1) ; a1(1) = a2(1) ; a2(1) = tmp
      tmp = a1(2) ; a1(2) = a2(2) ; a2(2) = tmp
      tmp = a1(3) ; a1(3) = a2(3) ; a2(3) = tmp
      area = -area
   endif

   tx0 = max(1_I4P, int(floor(minx), I4P) / tile_sz + 1_I4P)
   tx1 = min(ntx,   int(floor(maxx), I4P) / tile_sz + 1_I4P)
   ty0 = max(1_I4P, int(floor(miny), I4P) / tile_sz + 1_I4P)
   ty1 = min(nty,   int(floor(maxy), I4P) / tile_sz + 1_I4P)
   if (tx1 < tx0 .or. ty1 < ty0) return

   if (pt%n >= pt%cap) call grow_proj_soa(pt)
   pt%n = pt%n + 1_I4P
   idx = pt%n
   pt%sx0(idx) = sx0 ; pt%sy0(idx) = sy0
   pt%sx1(idx) = sx1 ; pt%sy1(idx) = sy1
   pt%sx2(idx) = sx2 ; pt%sy2(idx) = sy2
   pt%iz0(idx) = iz0 ; pt%iz1(idx) = iz1 ; pt%iz2(idx) = iz2
   pt%n0x(idx) = a0(1) ; pt%n0y(idx) = a0(2) ; pt%n0z(idx) = a0(3)
   pt%n1x(idx) = a1(1) ; pt%n1y(idx) = a1(2) ; pt%n1z(idx) = a1(3)
   pt%n2x(idx) = a2(1) ; pt%n2y(idx) = a2(2) ; pt%n2z(idx) = a2(3)
   pt%s0(idx) = q0 ; pt%s1(idx) = q1 ; pt%s2(idx) = q2
   pt%inv_area(idx) = 1.0_R4P / area
   pt%tx0(idx) = tx0 ; pt%tx1(idx) = tx1 ; pt%ty0(idx) = ty0 ; pt%ty1(idx) = ty1
   pt%mat_id(idx) = mid
   endsubroutine emit_projected_tri

   pure subroutine clip_near_plane(p_in, n_in, s_in, n_in_v, z_near, p_out, n_out, s_out, n_out_v)
   !< Sutherland-Hodgman clip of a convex polygon against `z >= z_near`.
   real(R4P),    intent(in)  :: p_in(3, 4), n_in(3, 4), s_in(4), z_near
   integer(I4P), intent(in)  :: n_in_v
   real(R4P),    intent(out) :: p_out(3, 4), n_out(3, 4), s_out(4)
   integer(I4P), intent(out) :: n_out_v
   integer(I4P)              :: i, j
   real(R4P)                 :: da, db, t

   n_out_v = 0_I4P
   do i = 1_I4P, n_in_v
      j = mod(i, n_in_v) + 1_I4P
      da = p_in(3, i) - z_near
      db = p_in(3, j) - z_near
      if (da >= 0.0_R4P) then
         n_out_v = n_out_v + 1_I4P
         p_out(:, n_out_v) = p_in(:, i)
         n_out(:, n_out_v) = n_in(:, i)
         s_out(n_out_v) = s_in(i)
         if (db < 0.0_R4P) then
            t = da / (da - db)
            n_out_v = n_out_v + 1_I4P
            p_out(:, n_out_v) = p_in(:, i) + t * (p_in(:, j) - p_in(:, i))
            n_out(:, n_out_v) = n_in(:, i) + t * (n_in(:, j) - n_in(:, i))
            s_out(n_out_v) = s_in(i) + t * (s_in(j) - s_in(i))
         endif
      elseif (db >= 0.0_R4P) then
         t = da / (da - db)
         n_out_v = n_out_v + 1_I4P
         p_out(:, n_out_v) = p_in(:, i) + t * (p_in(:, j) - p_in(:, i))
         n_out(:, n_out_v) = n_in(:, i) + t * (n_in(:, j) - n_in(:, i))
         s_out(n_out_v) = s_in(i) + t * (s_in(j) - s_in(i))
      endif
   enddo
   endsubroutine clip_near_plane

   !--- Declarative `scene { ... }` DSL (Decision D4) ------------------------------------------------------------------

   subroutine run_scene_dsl(body, iostat, iomsg)
   !< Execute a declarative `scene { ... }` block (or its inner body) and save the rendered PNG(s).
   character(len=*),              intent(in)  :: body   !< Full `scene { ... }` or inner statements.
   integer(I4P),                  intent(out) :: iostat !< 0 on success.
   character(len=:), allocatable, intent(out) :: iomsg  !< Error message.
   type(scene3d_object)                       :: sc
   character(len=:), allocatable              :: out_file

   call build_scene_dsl(body, sc, out_file, iostat, iomsg, render_output=.true.)
   call sc%free()
   endsubroutine run_scene_dsl

   subroutine build_scene_dsl(body, sc, out_file, iostat, iomsg, render_output)
   !< Parse a declarative `scene { ... }` block into `sc`, optionally saving on `output` directives.
   !<
   !< Supported directives (one per line or `;`-separated; `#` starts a comment):
   !< - `size W, H`
   !< - `background '#ffffff'`
   !< - `ssao on|off [radius R] [strength S]`
   !< - `ssaa on|off`
   !< - `camera pos X,Y,Z focal FX,FY,FZ [up UX,UY,UZ] [fov DEG] [ortho [SCALE]]`
   !< - `surface 'file.stl' [color '#5a5a5a'] [ambient A] [diffuse D] [specular S] [shininess P]`
   !< - `vtp 'file.vtp' [palette 'viridis'] [clim LO,HI] [color '#hex'] [specular S]`
   !< - `isosurface mesh 'file' field 'expr' level L [color_field 'cexpr'] [palette 'viridis'] [clim LO,HI] [color '#hex']`
   !< - `slice mesh 'file' field 'expr' axis x|y|z pos P [palette 'magma'] [clim LO,HI]`
   !< - `oblique mesh 'file' field 'expr' origin X,Y,Z normal NX,NY,NZ [palette 'magma'] [clim LO,HI]`
   !< - `boundary mesh 'file' [field 'expr'] [palette 'viridis'] [clim LO,HI] [color '#hex'] [specular S]`
   !< - `key_light X Y Z` (or `key_light reset`)
   !< - `volume mesh 'file' field 'expr' [palette 'magma'] [spacing S] [step DS] [cutaway [ANG]] [linear]`
   !<            `[fp32] [range LO HI] [vol_shadows on|off] [shadow_strength S] [scattering G] [shade on|off]`
   !< - `optical_raytrace mesh 'file' field 'expr' [origin X Y Z] [dir DX DY DZ] [up UX UY UZ] [width W] [height H]`
   !<            `[nu NU] [nv NV] [spacing S] [gd K] [ref R0] [step DS] [screen L] [paraxial]`
   !<            `[mode irradiance|schlieren|interferogram|bos] [palette 'inferno'] [output 'out.png']`
   !< - `output 'scene.png'`
   character(len=*),              intent(in)           :: body          !< Full `scene { ... }` or inner statements.
   type(scene3d_object),          intent(out)          :: sc            !< Populated 3D scene.
   character(len=:), allocatable, intent(out)          :: out_file      !< Last `output` filename (empty if none).
   integer(I4P),                  intent(out)          :: iostat        !< 0 on success.
   character(len=:), allocatable, intent(out)          :: iomsg         !< Error message.
   logical,                       intent(in), optional :: render_output !< Save on `output` directive (default `.false.`).
   character(len=:), allocatable              :: inner, line, words(:), kw
   integer(I4P)                               :: p0, p1, pos, nlen, nw, i, w, h, ax
   real(R8P)                                  :: cpos(3), cfoc(3), cup(3), fov, oscale, lvl, spos, orig(3), norm(3)
   real(R8P)                                  :: amb, dif, spc, shi, opac, clim(2), rad, str
   logical                                    :: ortho, has_clim, has_col, has_pal, has_cfield, rendered, do_render
   character(len=:), allocatable              :: path, fexpr, cexpr, pal, col
   type(surface_object)                       :: surf
   type(isosurface_object)                    :: iso
   type(mesh_object)                          :: mesh
   type(unstructured_mesh_object)             :: umesh
   type(mesh_plane)                           :: mpl
   type(mesh_oblique_plane)                   :: opl
   type(volume_object)                        :: dvol
   type(transfer_function_object)             :: dtf
   real(R8P)                                  :: vsp, vcut_ang, vsmp, vmlo(3), vmhi(3), vgmax
   real(R8P)                                  :: vrng(2), vsh_str, vscat_g, kl_dir(3)
   logical                                    :: vcut, viris, vfp32, vhas_rng, vshad, vdo_shade

   iostat = 0_I4P
   iomsg = ''
   out_file = ''
   do_render = .false.
   if (present(render_output)) do_render = render_output
   call sc%init()
   cpos = sc%camera%position ; cfoc = sc%camera%focal ; cup = sc%camera%up
   fov = sc%camera%fov_deg ; ortho = .false. ; oscale = 0.0_R8P
   rendered = .false.

   ! Strip optional outer `scene { ... }`
   p0 = index(body, '{')
   p1 = index(body, '}', back=.true.)
   if (p0 > 0_I4P .and. p1 > p0) then
      inner = body(p0 + 1_I4P:p1 - 1_I4P)
   else
      inner = body
   endif

   nlen = len(inner)
   pos = 1_I4P
   do while (pos <= nlen)
      call next_dsl_line(inner, pos, line)
      if (len_trim(line) == 0) cycle
      call split_dsl_words(line, words, nw)
      if (nw < 1_I4P) cycle
      kw = lower_str(words(1))

      select case (kw)
      case ('size')
         if (nw < 3_I4P) then
            iostat = 1_I4P ; iomsg = 'scene: size expects W H' ; return
         endif
         w = nint(parse_num(words(2), iostat, iomsg), I4P) ; if (iostat /= 0_I4P) return
         h = nint(parse_num(words(3), iostat, iomsg), I4P) ; if (iostat /= 0_I4P) return
         sc%width = max(w, 1_I4P) ; sc%height = max(h, 1_I4P)

      case ('background', 'bg')
         if (nw < 2_I4P) then
            iostat = 1_I4P ; iomsg = 'scene: background expects a color' ; return
         endif
         sc%background = parse_hex_rgb(words(2))

      case ('ssao')
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('on', 'true', '1')  ; sc%ssao = .true.  ; i = i + 1_I4P
            case ('off', 'false', '0'); sc%ssao = .false. ; i = i + 1_I4P
            case ('radius')
               rad = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               sc%ssao_radius = real(max(rad, 0.0_R8P), R4P) ; i = i + 2_I4P
            case ('strength')
               str = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               sc%ssao_strength = real(min(max(str, 0.0_R8P), 1.0_R8P), R4P) ; i = i + 2_I4P
            case default ; i = i + 1_I4P
            endselect
         enddo

      case ('ssaa')
         if (nw >= 2_I4P) sc%ssaa = (lower_str(words(2)) == 'on' .or. lower_str(words(2)) == 'true')

      case ('key_light', 'light')
         if (nw >= 2_I4P) then
            if (lower_str(words(2)) == 'reset' .or. lower_str(words(2)) == 'default') then
               call sc%set_key_light(reset=.true.)
            elseif (nw >= 4_I4P) then
               kl_dir(1) = parse_num(words(2), iostat, iomsg) ; if (iostat /= 0_I4P) return
               kl_dir(2) = parse_num(words(3), iostat, iomsg) ; if (iostat /= 0_I4P) return
               kl_dir(3) = parse_num(words(4), iostat, iomsg) ; if (iostat /= 0_I4P) return
               call sc%set_key_light(dir=kl_dir)
            else
               iostat = 1_I4P ; iomsg = 'scene: key_light expects X Y Z or reset' ; return
            endif
         endif

      case ('shadows', 'shadow')
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('on', 'true', '1')   ; sc%shadows = .true.  ; i = i + 1_I4P
            case ('off', 'false', '0') ; sc%shadows = .false. ; i = i + 1_I4P
            case ('size', 'res', 'resolution')
               w = nint(parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg), I4P) ; if (iostat /= 0_I4P) return
               call sc%set_shadows(size=w) ; i = i + 2_I4P
            case ('bias')
               rad = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               call sc%set_shadows(bias=rad) ; i = i + 2_I4P
            case ('strength')
               str = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               call sc%set_shadows(strength=str) ; i = i + 2_I4P
            case default ; i = i + 1_I4P
            endselect
         enddo

      case ('axes', 'axes_box')
         sc%axes_box%active = .true.
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('on', 'true', '1')   ; sc%axes_box%active = .true.  ; i = i + 1_I4P
            case ('off', 'false', '0') ; sc%axes_box%active = .false. ; i = i + 1_I4P
            case ('xlabel') ; sc%axes_box%xlabel = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('ylabel') ; sc%axes_box%ylabel = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('zlabel') ; sc%axes_box%zlabel = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('color')  ; sc%axes_box%color  = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('font', 'fontsize')
               rad = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               sc%axes_box%font_size = max(rad, 8.0_R8P) ; i = i + 2_I4P
            case ('ticks')
               sc%axes_box%ticks = (lower_str(words(min(i + 1_I4P, nw))) /= 'off' .and. &
                                    lower_str(words(min(i + 1_I4P, nw))) /= 'false')
               i = i + 2_I4P
            case ('bounds')
               call parse_vec3(words, i + 1_I4P, nw, vmlo, iostat, iomsg) ; if (iostat /= 0_I4P) return
               call parse_vec3(words, i + 4_I4P, nw, vmhi, iostat, iomsg) ; if (iostat /= 0_I4P) return
               call sc%set_axes_box(on=sc%axes_box%active, bmin=vmlo, bmax=vmhi)
               i = i + 7_I4P
            case default ; i = i + 1_I4P
            endselect
         enddo

      case ('triad')
         sc%triad%active = .true.
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('on', 'true', '1')   ; sc%triad%active = .true.  ; i = i + 1_I4P
            case ('off', 'false', '0') ; sc%triad%active = .false. ; i = i + 1_I4P
            case ('corner', 'at') ; sc%triad%corner = trim(lower_str(words(min(i + 1_I4P, nw)))) ; i = i + 2_I4P
            case ('size')
               rad = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               sc%triad%size_px = max(rad, 16.0_R8P) ; i = i + 2_I4P
            case default ; i = i + 1_I4P
            endselect
         enddo

      case ('scalebar', 'scale_bar')
         sc%scalebar%active = .true.
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('on', 'true', '1')   ; sc%scalebar%active = .true.  ; i = i + 1_I4P
            case ('off', 'false', '0') ; sc%scalebar%active = .false. ; i = i + 1_I4P
            case ('length', 'len')
               rad = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               sc%scalebar%length = max(rad, 0.0_R8P) ; i = i + 2_I4P
            case ('unit')   ; sc%scalebar%unit   = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('corner', 'at') ; sc%scalebar%corner = trim(lower_str(words(min(i + 1_I4P, nw)))) ; i = i + 2_I4P
            case ('color')  ; sc%scalebar%color  = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case default ; i = i + 1_I4P
            endselect
         enddo

      case ('camera')
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('pos', 'position')
               call parse_vec3(words, i + 1_I4P, nw, cpos, iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 4_I4P
            case ('focal', 'target', 'at')
               call parse_vec3(words, i + 1_I4P, nw, cfoc, iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 4_I4P
            case ('up')
               call parse_vec3(words, i + 1_I4P, nw, cup, iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 4_I4P
            case ('fov')
               fov = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 2_I4P
            case ('ortho', 'orthographic')
               ortho = .true. ; i = i + 1_I4P
               if (i <= nw) then
                  if (is_numeric_word(words(i))) then
                     oscale = parse_num(words(i), iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 1_I4P
                  endif
               endif
            case default ; i = i + 1_I4P
            endselect
         enddo
         call sc%set_camera(cpos, cfoc, up=cup, fov_deg=fov, orthographic=ortho, ortho_scale=oscale)

      case ('surface', 'stl')
         if (nw < 2_I4P) then
            iostat = 1_I4P ; iomsg = 'scene: surface expects STL path' ; return
         endif
         path = trim(words(2))
         col = '#5a5a5a' ; amb = 0.28_R8P ; dif = 0.68_R8P ; spc = 0.35_R8P ; shi = 32.0_R8P ; opac = 1.0_R8P
         i = 3_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('color')            ; col = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('ambient')          ; amb = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('diffuse')          ; dif = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('specular')         ; spc = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('shininess')        ; shi = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('opacity', 'alpha') ; opac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case default ; i = i + 1_I4P
            endselect
            if (iostat /= 0_I4P) return
         enddo
         call surf%load(path, iostat, iomsg) ; if (iostat /= 0_I4P) return
         call sc%add_surface(surf, color=col, ambient=amb, diffuse=dif, specular=spc, shininess=shi, opacity=opac)

      case ('vtp')
         if (nw < 2_I4P) then
            iostat = 1_I4P ; iomsg = 'scene: vtp expects .vtp path' ; return
         endif
         path = trim(words(2))
         has_col = .false. ; has_pal = .false. ; has_clim = .false.
         col = '#4c78a8' ; pal = 'viridis' ; spc = 0.25_R8P ; opac = 1.0_R8P ; clim = [0.0_R8P, 1.0_R8P]
         i = 3_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('color')            ; col = trim(words(min(i + 1_I4P, nw))) ; has_col = .true. ; i = i + 2_I4P
            case ('palette')          ; pal = trim(words(min(i + 1_I4P, nw))) ; has_pal = .true. ; i = i + 2_I4P
            case ('specular')         ; spc = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('opacity', 'alpha') ; opac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('clim')
               clim(1) = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               clim(2) = parse_num(words(min(i + 2_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               has_clim = .true. ; i = i + 3_I4P
            case default ; i = i + 1_I4P
            endselect
            if (iostat /= 0_I4P) return
         enddo
         call iso%read_vtp(path, iostat, iomsg) ; if (iostat /= 0_I4P) return
         call add_iso_opt(sc, iso, has_col, col, has_pal, pal, has_clim, clim, spc, opac)

      case ('isosurface', 'iso')
         path = '' ; fexpr = '' ; cexpr = '' ; lvl = 0.0_R8P
         has_col = .false. ; has_pal = .false. ; has_clim = .false. ; has_cfield = .false.
         col = '#4c78a8' ; pal = 'viridis' ; spc = 0.25_R8P ; opac = 1.0_R8P ; clim = [0.0_R8P, 1.0_R8P]
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('mesh')             ; path = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('field')            ; fexpr = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('level')            ; lvl = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('color_field')      ; cexpr = trim(words(min(i + 1_I4P, nw))) ; has_cfield = .true. ; i = i + 2_I4P
            case ('palette')          ; pal = trim(words(min(i + 1_I4P, nw))) ; has_pal = .true. ; i = i + 2_I4P
            case ('color')            ; col = trim(words(min(i + 1_I4P, nw))) ; has_col = .true. ; i = i + 2_I4P
            case ('specular')         ; spc = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('opacity', 'alpha') ; opac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('clim')
               clim(1) = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               clim(2) = parse_num(words(min(i + 2_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               has_clim = .true. ; i = i + 3_I4P
            case default ; i = i + 1_I4P
            endselect
            if (iostat /= 0_I4P) return
         enddo
         if (is_unstructured_vtk(path)) then
            call read_vtk_unstructured(path, umesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
            if (has_cfield) then
               call iso%extract_unstructured(umesh, fexpr, lvl, iostat, iomsg, color_expr=cexpr)
            else
               call iso%extract_unstructured(umesh, fexpr, lvl, iostat, iomsg)
            endif
         else
            call load_dsl_mesh(path, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
            if (has_cfield) then
               call iso%extract_mesh(mesh, fexpr, lvl, iostat, iomsg, color_expr=cexpr)
            else
               call iso%extract_mesh(mesh, fexpr, lvl, iostat, iomsg)
            endif
         endif
         if (iostat /= 0_I4P) return
         call add_iso_opt(sc, iso, has_col, col, has_pal, pal, has_clim, clim, spc, opac)

      case ('boundary')
         path = '' ; fexpr = ''
         has_col = .false. ; has_pal = .false. ; has_clim = .false. ; has_cfield = .false.
         col = '#5a5a5a' ; pal = 'viridis' ; spc = 0.25_R8P ; opac = 1.0_R8P ; clim = [0.0_R8P, 1.0_R8P]
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('mesh')             ; path = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('field')            ; fexpr = trim(words(min(i + 1_I4P, nw))) ; has_cfield = .true. ; i = i + 2_I4P
            case ('palette')          ; pal = trim(words(min(i + 1_I4P, nw))) ; has_pal = .true. ; i = i + 2_I4P
            case ('color')            ; col = trim(words(min(i + 1_I4P, nw))) ; has_col = .true. ; i = i + 2_I4P
            case ('specular')         ; spc = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('opacity', 'alpha') ; opac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('clim')
               clim(1) = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               clim(2) = parse_num(words(min(i + 2_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               has_clim = .true. ; i = i + 3_I4P
            case default ; i = i + 1_I4P
            endselect
            if (iostat /= 0_I4P) return
         enddo
         if (len_trim(path) == 0) then
            iostat = 1_I4P ; iomsg = 'scene: boundary expects mesh path' ; return
         endif
         call read_vtk_unstructured(path, umesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
         if (has_cfield) then
            call iso%extract_boundary(umesh, iostat, iomsg, expr=fexpr)
         else
            call iso%extract_boundary(umesh, iostat, iomsg)
         endif
         if (iostat /= 0_I4P) return
         call add_iso_opt(sc, iso, has_col, col, has_pal, pal, has_clim, clim, spc, opac)

      case ('slice')
         path = '' ; fexpr = '' ; ax = 3_I4P ; spos = 0.0_R8P ; pal = 'magma' ; has_clim = .false. ; opac = 1.0_R8P
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('mesh')    ; path = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('field')   ; fexpr = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('axis')
               select case (lower_str(words(min(i + 1_I4P, nw))))
               case ('x', '1') ; ax = 1_I4P
               case ('y', '2') ; ax = 2_I4P
               case default    ; ax = 3_I4P
               endselect
               i = i + 2_I4P
            case ('pos', 'at')        ; spos = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('palette')          ; pal = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('opacity', 'alpha') ; opac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('clim')
               clim(1) = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               clim(2) = parse_num(words(min(i + 2_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               has_clim = .true. ; i = i + 3_I4P
            case default ; i = i + 1_I4P
            endselect
            if (iostat /= 0_I4P) return
         enddo
         if (is_unstructured_vtk(path)) then
            call read_vtk_unstructured(path, umesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
            call slice_unstructured(umesh, fexpr, mpl, normal=ax, position=spos, iostat=iostat, iomsg=iomsg)
         else
            call load_dsl_mesh(path, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
            call slice_field(mesh, fexpr, mpl, normal=ax, position=spos, iostat=iostat, iomsg=iomsg)
         endif
         if (iostat /= 0_I4P) return
         if (has_clim) then
            call sc%add_plane(mpl, palette=pal, clim=clim, opacity=opac)
         else
            call sc%add_plane(mpl, palette=pal, opacity=opac)
         endif

      case ('oblique')
         path = '' ; fexpr = '' ; orig = 0.0_R8P ; norm = [0.0_R8P, 0.0_R8P, 1.0_R8P] ; pal = 'magma'
         has_clim = .false. ; opac = 1.0_R8P
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('mesh')    ; path = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('field')   ; fexpr = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('origin')
               call parse_vec3(words, i + 1_I4P, nw, orig, iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 4_I4P
            case ('normal')
               call parse_vec3(words, i + 1_I4P, nw, norm, iostat, iomsg) ; if (iostat /= 0_I4P) return ; i = i + 4_I4P
            case ('palette')          ; pal = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('opacity', 'alpha') ; opac = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('clim')
               clim(1) = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               clim(2) = parse_num(words(min(i + 2_I4P, nw)), iostat, iomsg) ; if (iostat /= 0_I4P) return
               has_clim = .true. ; i = i + 3_I4P
            case default ; i = i + 1_I4P
            endselect
            if (iostat /= 0_I4P) return
         enddo
         if (is_unstructured_vtk(path)) then
            call read_vtk_unstructured(path, umesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
            call slice_oblique_unstructured(umesh, fexpr, opl, origin=orig, normal=norm, iostat=iostat, iomsg=iomsg)
         else
            call load_dsl_mesh(path, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
            call slice_oblique_field(mesh, fexpr, orig, norm, opl, iostat, iomsg)
         endif
         if (iostat /= 0_I4P) return
         if (has_clim) then
            call sc%add_oblique(opl, palette=pal, clim=clim, opacity=opac)
         else
            call sc%add_oblique(opl, palette=pal, opacity=opac)
         endif

      case ('output', 'save')
         if (nw < 2_I4P) then
            iostat = 1_I4P ; iomsg = 'scene: output expects a PNG filename' ; return
         endif
         out_file = trim(words(2))
         if (do_render) then
            call sc%save(out_file, iostat, iomsg)
            if (iostat /= 0_I4P) return
         endif
         rendered = .true.

      case ('volume')
         path = '' ; fexpr = '' ; pal = 'magma' ; vsp = 0.0_R8P ; vsmp = 0.5_R8P ; vcut = .false. ; vcut_ang = 90.0_R8P
         viris = .true. ; vfp32 = .false. ; vhas_rng = .false. ; vrng = [0.0_R8P, 1.0_R8P]
         vshad = .false. ; vsh_str = 0.75_R8P ; vscat_g = 0.0_R8P ; vdo_shade = .true.
         i = 2_I4P
         do while (i <= nw)
            select case (lower_str(words(i)))
            case ('mesh')     ; path = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('field')    ; fexpr = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('palette')  ; pal = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
            case ('spacing')  ; vsp = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('step')     ; vsmp = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('cutaway')
               vcut = .true. ; i = i + 1_I4P
               if (i <= nw) then
                  if (is_numeric_word(words(i))) then
                     vcut_ang = parse_num(words(i), iostat, iomsg) ; i = i + 1_I4P
                  endif
               endif
            case ('linear')   ; viris = .false. ; i = i + 1_I4P
            case ('fp32')     ; vfp32 = .true. ; i = i + 1_I4P
            case ('range')
               if (i + 2_I4P <= nw) then
                  vrng(1) = parse_num(words(i + 1_I4P), iostat, iomsg) ; if (iostat /= 0_I4P) return
                  vrng(2) = parse_num(words(i + 2_I4P), iostat, iomsg) ; if (iostat /= 0_I4P) return
                  vhas_rng = .true. ; vfp32 = .true. ; i = i + 3_I4P
               else
                  iostat = 1_I4P ; iomsg = 'scene: volume range expects LO HI' ; return
               endif
            case ('vol_shadows', 'vol_shadow')
               vshad = .true. ; i = i + 1_I4P
               if (i <= nw) then
                  select case (lower_str(words(i)))
                  case ('on', 'true', '1')   ; vshad = .true.  ; i = i + 1_I4P
                  case ('off', 'false', '0') ; vshad = .false. ; i = i + 1_I4P
                  endselect
               endif
            case ('shadow_strength')
               vsh_str = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('scattering', 'scattering_g')
               vscat_g = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
            case ('shade')
               i = i + 1_I4P
               if (i <= nw) then
                  select case (lower_str(words(i)))
                  case ('on', 'true', '1')   ; vdo_shade = .true.  ; i = i + 1_I4P
                  case ('off', 'false', '0') ; vdo_shade = .false. ; i = i + 1_I4P
                  endselect
               endif
            case default ; i = i + 1_I4P
            endselect
            if (iostat /= 0_I4P) return
         enddo
         call load_dsl_mesh(path, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
         call mesh%bounds(vmlo, vmhi)
         if (vsp <= 0.0_R8P) vsp = maxval(vmhi - vmlo) / 64.0_R8P
         call dvol%pool_mesh(mesh, fexpr, vmlo, vmhi, [vsp, vsp, vsp], iostat, iomsg, mode='max')
         if (iostat /= 0_I4P) return
         if (.not. vfp32) then
            vgmax = dvol%percentile(99.8_R8P, positive_only=.true.)
            call dvol%to_u8(max(vgmax, 1.0e-12_R8P), k_log=20.0_R8P)
         endif
         if (viris) then
            call dtf%set_iris_shock_preset(palette=pal)
         else
            call dtf%init(palette=pal, unit_distance=0.25_R8P)
            call dtf%set_piecewise([0.0_R8P, 0.2_R8P, 1.0_R8P], [0.0_R8P, 0.05_R8P, 0.6_R8P])
         endif
         if (vhas_rng) then
            call sc%add_volume(dvol, dtf, sample_step=vsmp, shade=vdo_shade, cutaway=vcut, cutaway_angle=vcut_ang, &
                               cutaway_bow_only=.false., use_fp32=.true., v_range=vrng, vol_shadows=vshad, &
                               vol_shadow_strength=vsh_str, scattering_g=vscat_g)
         else
            call sc%add_volume(dvol, dtf, sample_step=vsmp, shade=vdo_shade, cutaway=vcut, cutaway_angle=vcut_ang, &
                               cutaway_bow_only=.false., use_fp32=vfp32, vol_shadows=vshad, &
                               vol_shadow_strength=vsh_str, scattering_g=vscat_g)
         endif

      case ('optical_raytrace', 'optical_ray')
         block
            type(optical_ray_spec)        :: osp
            type(optical_ray_result)      :: ores
            character(len=:), allocatable :: omode, oout
            real(R8P), allocatable        :: img_o(:,:), bg_o(:,:), sc_o(:,:)
            integer(I4P), allocatable     :: rgba_o(:,:,:)
            real(R4P)                     :: lut_o(3, 0:255)
            real(R8P)                     :: vmin_o, vmax_o, val_o, du_o, dv_o, l_stand
            integer(I4P)                  :: px, py, idx_c
            path = '' ; fexpr = '' ; pal = 'inferno' ; omode = 'irradiance' ; oout = '' ; vsp = 0.0_R8P
            l_stand = 1.0_R8P
            i = 2_I4P
            do while (i <= nw)
               select case (lower_str(words(i)))
               case ('mesh')     ; path = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
               case ('field')    ; fexpr = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
               case ('palette')  ; pal = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
               case ('mode')     ; omode = lower_str(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
               case ('output')   ; oout = trim(words(min(i + 1_I4P, nw))) ; i = i + 2_I4P
               case ('spacing')  ; vsp = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
               case ('origin')
                  call parse_vec3(words, i + 1_I4P, nw, osp%origin, iostat, iomsg) ; i = i + 4_I4P
               case ('dir', 'view_dir')
                  call parse_vec3(words, i + 1_I4P, nw, osp%view_dir, iostat, iomsg) ; i = i + 4_I4P
               case ('up')
                  call parse_vec3(words, i + 1_I4P, nw, osp%up, iostat, iomsg) ; i = i + 4_I4P
               case ('width')    ; osp%width = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
               case ('height')   ; osp%height = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
               case ('nu')       ; osp%nu = nint(parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg), I4P) ; i = i + 2_I4P
               case ('nv')       ; osp%nv = nint(parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg), I4P) ; i = i + 2_I4P
               case ('gd', 'k')  ; osp%gladstone_dale = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
               case ('ref')      ; osp%rho_ref = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
               case ('step')     ; osp%step_scale = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
               case ('screen')   ; osp%screen_distance = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
               case ('standoff') ; l_stand = parse_num(words(min(i + 1_I4P, nw)), iostat, iomsg) ; i = i + 2_I4P
               case ('paraxial') ; osp%paraxial = .true. ; i = i + 1_I4P
               case default      ; i = i + 1_I4P
               endselect
               if (iostat /= 0_I4P) return
            enddo
            call load_dsl_mesh(path, mesh, iostat, iomsg) ; if (iostat /= 0_I4P) return
            call mesh%bounds(vmlo, vmhi)
            if (vsp <= 0.0_R8P) vsp = maxval(vmhi - vmlo) / 64.0_R8P
            call dvol%pool_mesh(mesh, fexpr, vmlo, vmhi, [vsp, vsp, vsp], iostat, iomsg, mode='avg')
            if (iostat /= 0_I4P) return
            call optical_raytrace_volume(dvol, osp, ores, iostat, iomsg)
            if (iostat /= 0_I4P) return
            if (do_render .and. len_trim(oout) > 0) then
               select case (trim(omode))
               case ('schlieren')
                  call schlieren_filter(hypot(ores%eps_u, ores%eps_v), img_o, &
                                        exp_map=.true., gain=5.0_R8P, invert=.true.)
                  vmin_o = 0.0_R8P ; vmax_o = 1.0_R8P
               case ('interferogram')
                  vmin_o = max(maxval(abs(ores%opl)) / 8.0_R8P, 1.0e-8_R8P)
                  call interferogram_filter(ores%opl, vmin_o, 0.0_R8P, img_o)
                  vmin_o = 0.0_R8P ; vmax_o = 1.0_R8P
               case ('bos')
                  du_o = osp%width / real(max(osp%nu, 1_I4P), R8P)
                  dv_o = osp%height / real(max(osp%nv, 1_I4P), R8P)
                  call bos_background_pattern(osp%nu, osp%nv, bg_o)
                  call bos_from_deflections(ores%eps_u, ores%eps_v, l_stand, du_o, dv_o, bg_o, sc_o)
                  img_o = sc_o ; vmin_o = 0.0_R8P ; vmax_o = 1.0_R8P
               case default ! 'irradiance'
                  img_o = ores%irradiance
                  vmin_o = 0.0_R8P ; vmax_o = max(3.0_R8P, maxval(img_o))
               endselect
               call build_palette_lut(trim(pal), lut_o)
               allocate(rgba_o(4, osp%nu, osp%nv))
               do py = 1_I4P, osp%nv
                  do px = 1_I4P, osp%nu
                     val_o = (img_o(px, osp%nv - py + 1_I4P) - vmin_o) / max(vmax_o - vmin_o, 1.0e-30_R8P)
                     idx_c = min(max(nint(255.0_R8P * val_o, I4P), 0_I4P), 255_I4P)
                     rgba_o(1, px, py) = nint(255.0_R4P * lut_o(1, idx_c), I4P)
                     rgba_o(2, px, py) = nint(255.0_R4P * lut_o(2, idx_c), I4P)
                     rgba_o(3, px, py) = nint(255.0_R4P * lut_o(3, idx_c), I4P)
                     rgba_o(4, px, py) = 255_I4P
                  enddo
               enddo
               call png_write(trim(oout), rgba_o, iostat=iostat, iomsg=iomsg)
               if (iostat /= 0_I4P) return
               out_file = trim(oout) ; rendered = .true.
            endif
            call ores%free()
         endblock

      case default
         iostat = 1_I4P ; iomsg = 'scene: unknown directive "'//trim(words(1))//'"' ; return
      endselect
   enddo
   if (do_render .and. .not. rendered) then
      iostat = 1_I4P ; iomsg = 'scene: missing "output" directive'
   endif
   endsubroutine build_scene_dsl

   !--- Internal Helpers -----------------------------------------------------------------------------------------------

   subroutine add_iso_opt(sc, iso, has_col, col, has_pal, pal, has_clim, clim, spc, opac)
   type(scene3d_object),    intent(inout) :: sc
   type(isosurface_object), intent(in)    :: iso
   logical,                 intent(in)    :: has_col, has_pal, has_clim
   character(len=*),        intent(in)    :: col, pal
   real(R8P),               intent(in)    :: clim(2), spc, opac

   if (has_pal .and. has_clim) then
      call sc%add_isosurface(iso, palette=pal, clim=clim, specular=spc, opacity=opac)
   elseif (has_pal) then
      call sc%add_isosurface(iso, palette=pal, specular=spc, opacity=opac)
   elseif (has_col) then
      call sc%add_isosurface(iso, color=col, specular=spc, opacity=opac)
   elseif (has_clim) then
      call sc%add_isosurface(iso, clim=clim, specular=spc, opacity=opac)
   else
      call sc%add_isosurface(iso, specular=spc, opacity=opac)
   endif
   endsubroutine add_iso_opt

   subroutine load_dsl_mesh(path, mesh, iostat, iomsg)
   character(len=*),              intent(in)  :: path
   type(mesh_object),             intent(out) :: mesh
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   type(xh5f_object)                          :: xh
   integer(I4P), allocatable                  :: fids(:)
   logical,      allocatable                  :: blks(:)
   integer(I4P)                               :: k

   if (is_vtk_file(path)) then
      call read_vtk(path, mesh, iostat, iomsg)
   else
      call xh%open(path, mesh, iostat=iostat, iomsg=iomsg)
      if (iostat == 0_I4P .and. allocated(mesh%field_names) .and. allocated(mesh%blocks)) then
         allocate(fids(size(mesh%field_names)), blks(size(mesh%blocks)))
         fids = [(k, k = 1_I4P, size(mesh%field_names, kind=I4P))]
         blks = .true.
         call xh%load(mesh, fids, blks, iostat, iomsg)
      endif
   endif
   endsubroutine load_dsl_mesh

   subroutine push_mesh(self, item)
   type(scene3d_object), intent(inout) :: self
   type(mesh3d_item),    intent(in)    :: item
   type(mesh3d_item), allocatable      :: grown(:)
   integer(I4P)                        :: n

   n = self%n_meshes
   allocate(grown(n + 1_I4P))
   if (n > 0_I4P) grown(1:n) = self%meshes(1:n)
   grown(n + 1_I4P) = item
   call move_alloc(grown, self%meshes)
   self%n_meshes = n + 1_I4P
   endsubroutine push_mesh

   subroutine alloc_proj_soa(pt, cap)
   type(proj_tris_soa), intent(out) :: pt
   integer(I4P),        intent(in)  :: cap

   pt%n = 0_I4P ; pt%cap = cap
   allocate(pt%sx0(cap), pt%sy0(cap), pt%sx1(cap), pt%sy1(cap), pt%sx2(cap), pt%sy2(cap))
   allocate(pt%iz0(cap), pt%iz1(cap), pt%iz2(cap))
   allocate(pt%n0x(cap), pt%n0y(cap), pt%n0z(cap), pt%n1x(cap), pt%n1y(cap), pt%n1z(cap), pt%n2x(cap), pt%n2y(cap), pt%n2z(cap))
   allocate(pt%s0(cap), pt%s1(cap), pt%s2(cap), pt%inv_area(cap))
   allocate(pt%tx0(cap), pt%tx1(cap), pt%ty0(cap), pt%ty1(cap), pt%mat_id(cap))
   endsubroutine alloc_proj_soa

   subroutine grow_proj_soa(pt)
   type(proj_tris_soa), intent(inout) :: pt
   integer(I4P)                       :: n, ncap

   n = pt%n ; ncap = max(2_I4P * pt%cap, 256_I4P)
   call grow_r4(pt%sx0, n, ncap) ; call grow_r4(pt%sy0, n, ncap)
   call grow_r4(pt%sx1, n, ncap) ; call grow_r4(pt%sy1, n, ncap)
   call grow_r4(pt%sx2, n, ncap) ; call grow_r4(pt%sy2, n, ncap)
   call grow_r4(pt%iz0, n, ncap) ; call grow_r4(pt%iz1, n, ncap) ; call grow_r4(pt%iz2, n, ncap)
   call grow_r4(pt%n0x, n, ncap) ; call grow_r4(pt%n0y, n, ncap) ; call grow_r4(pt%n0z, n, ncap)
   call grow_r4(pt%n1x, n, ncap) ; call grow_r4(pt%n1y, n, ncap) ; call grow_r4(pt%n1z, n, ncap)
   call grow_r4(pt%n2x, n, ncap) ; call grow_r4(pt%n2y, n, ncap) ; call grow_r4(pt%n2z, n, ncap)
   call grow_r4(pt%s0,  n, ncap) ; call grow_r4(pt%s1,  n, ncap) ; call grow_r4(pt%s2,  n, ncap)
   call grow_r4(pt%inv_area, n, ncap)
   call grow_i4(pt%tx0, n, ncap) ; call grow_i4(pt%tx1, n, ncap)
   call grow_i4(pt%ty0, n, ncap) ; call grow_i4(pt%ty1, n, ncap)
   call grow_i4(pt%mat_id, n, ncap)
   pt%cap = ncap
   endsubroutine grow_proj_soa

   pure subroutine grow_r4(a, n, ncap)
   real(R4P), allocatable, intent(inout) :: a(:)
   integer(I4P),           intent(in)    :: n, ncap
   real(R4P), allocatable                :: tmp(:)

   allocate(tmp(ncap)) ; if (n > 0_I4P) tmp(1:n) = a(1:n) ; call move_alloc(tmp, a)
   endsubroutine grow_r4

   pure subroutine grow_i4(a, n, ncap)
   integer(I4P), allocatable, intent(inout) :: a(:)
   integer(I4P),              intent(in)    :: n, ncap
   integer(I4P), allocatable                :: tmp(:)

   allocate(tmp(ncap)) ; if (n > 0_I4P) tmp(1:n) = a(1:n) ; call move_alloc(tmp, a)
   endsubroutine grow_i4

   subroutine build_palette_lut(name, lut)
   !< Build a 256-entry RGB (`0..1`) lookup table from any named `foresight` palette.
   character(len=*), intent(in)  :: name
   real(R4P),        intent(out) :: lut(3, 0:255)
   type(palette_object)          :: pal
   character(len=:), allocatable :: err
   integer(I4P)                  :: i
   real(R8P)                     :: c(3)

   call palette_words(trim(name), pal, err)
   do i = 0_I4P, 255_I4P
      c = pal%rgb1(real(i, R8P) / 255.0_R8P)
      lut(:, i) = real(c, R4P)
   enddo
   endsubroutine build_palette_lut

   pure function parse_hex_rgb(spec) result(rgb)
   !< Parse `'#rrggbb'` or any gnuplot named color into `rgb(3)` in `[0, 1]`.
   character(len=*), intent(in)  :: spec
   real(R4P)                     :: rgb(3)
   character(len=:), allocatable :: h
   integer(I4P)                  :: r, g, b, ios
   logical                       :: ok

   call gnuplot_color(trim(adjustl(spec)), h, ok)
   if (ok) then
      if (h == 'white') then
         rgb = [1.0_R4P, 1.0_R4P, 1.0_R4P]
         return
      elseif (h == 'black') then
         rgb = [0.0_R4P, 0.0_R4P, 0.0_R4P]
         return
      elseif (len(h) >= 7) then
         if (h(1:1) == '#') then
            read(h(2:3), '(Z2)', iostat=ios) r
            if (ios == 0_I4P) read(h(4:5), '(Z2)', iostat=ios) g
            if (ios == 0_I4P) read(h(6:7), '(Z2)', iostat=ios) b
            if (ios == 0_I4P) then
               rgb = [real(r, R4P), real(g, R4P), real(b, R4P)] / 255.0_R4P
               return
            endif
         endif
      endif
   endif
   rgb = [0.6_R4P, 0.6_R4P, 0.6_R4P]
   endfunction parse_hex_rgb

   pure function cross3_r8(a, b) result(c)
   real(R8P), intent(in) :: a(3), b(3)
   real(R8P)             :: c(3)
   c = [a(2)*b(3) - a(3)*b(2), a(3)*b(1) - a(1)*b(3), a(1)*b(2) - a(2)*b(1)]
   endfunction cross3_r8

   subroutine next_dsl_line(text, pos, line)
   character(len=*),              intent(in)    :: text
   integer(I4P),                  intent(inout) :: pos
   character(len=:), allocatable, intent(out)   :: line
   integer(I4P)                                 :: n, start, i
   character(len=1)                             :: q, ch

   n = len(text) ; start = pos ; q = ' '
   do i = pos, n
      ch = text(i:i)
      if (q /= ' ') then
         if (ch == q) q = ' '
      else
         if (ch == '"' .or. ch == "'") then
            q = ch
         elseif (ch == new_line('a') .or. ch == ';') then
            line = strip_dsl_comment(text(start:i - 1_I4P))
            pos = i + 1_I4P
            return
         endif
      endif
   enddo
   line = strip_dsl_comment(text(start:n))
   pos = n + 1_I4P
   endsubroutine next_dsl_line

   pure function strip_dsl_comment(s) result(out_s)
   character(len=*), intent(in)  :: s
   character(len=:), allocatable :: out_s
   integer(I4P)                  :: i, n
   character(len=1)              :: q, ch

   n = len(s) ; q = ' '
   do i = 1_I4P, n
      ch = s(i:i)
      if (q /= ' ') then
         if (ch == q) q = ' '
      else
         if (ch == '"' .or. ch == "'") then
            q = ch
         elseif (ch == '#') then
            out_s = trim(adjustl(s(1:i - 1_I4P)))
            return
         endif
      endif
   enddo
   out_s = trim(adjustl(s))
   endfunction strip_dsl_comment

   subroutine split_dsl_words(line, words, nw)
   character(len=*),              intent(in)  :: line
   character(len=:), allocatable, intent(out) :: words(:)
   integer(I4P),                  intent(out) :: nw
   character(len=256)                         :: buf(64)
   integer(I4P)                               :: i, n, s, e
   character(len=1)                           :: q, ch

   nw = 0_I4P ; n = len_trim(line) ; i = 1_I4P
   do while (i <= n .and. nw < 64_I4P)
      do while (i <= n)
         ch = line(i:i)
         if (ch /= ' ' .and. ch /= char(9) .and. ch /= ',') exit
         i = i + 1_I4P
      enddo
      if (i > n) exit
      ch = line(i:i)
      if (ch == '"' .or. ch == "'") then
         q = ch ; i = i + 1_I4P ; s = i
         do while (i <= n)
            if (line(i:i) == q) exit
            i = i + 1_I4P
         enddo
         e = i - 1_I4P
         if (i <= n) i = i + 1_I4P
      else
         s = i
         do while (i <= n)
            ch = line(i:i)
            if (ch == ' ' .or. ch == char(9) .or. ch == ',') exit
            i = i + 1_I4P
         enddo
         e = i - 1_I4P
      endif
      nw = nw + 1_I4P
      if (e >= s) then
         buf(nw) = line(s:min(e, s + 255_I4P))
      else
         buf(nw) = ''
      endif
   enddo
   allocate(character(len=256) :: words(max(nw, 1_I4P)))
   do i = 1_I4P, nw
      words(i) = buf(i)
   enddo
   endsubroutine split_dsl_words

   pure function lower_str(s) result(r)
   character(len=*), intent(in)  :: s
   character(len=:), allocatable :: r
   integer(I4P)                  :: i, n, c

   n = len_trim(s)
   allocate(character(len=n) :: r)
   do i = 1_I4P, n
      c = iachar(s(i:i))
      if (c >= iachar('A') .and. c <= iachar('Z')) c = c + 32_I4P
      r(i:i) = achar(c)
   enddo
   endfunction lower_str

   pure function is_numeric_word(w) result(yes)
   character(len=*), intent(in) :: w
   logical                      :: yes
   real(R8P)                    :: v
   integer(I4P)                 :: ios

   yes = .false.
   if (len_trim(w) == 0) return
   read(w, *, iostat=ios) v
   yes = (ios == 0_I4P)
   endfunction is_numeric_word

   function parse_num(w, iostat, iomsg) result(v)
   character(len=*),              intent(in)  :: w
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg
   real(R8P)                                  :: v
   integer(I4P)                               :: ios

   iostat = 0_I4P ; iomsg = '' ; v = 0.0_R8P
   read(w, *, iostat=ios) v
   if (ios /= 0_I4P) then
      iostat = 1_I4P ; iomsg = 'scene: expected number, got "'//trim(w)//'"'
   endif
   endfunction parse_num

   subroutine parse_vec3(words, i0, nw, vec, iostat, iomsg)
   character(len=*),              intent(in)  :: words(:)
   integer(I4P),                  intent(in)  :: i0, nw
   real(R8P),                     intent(out) :: vec(3)
   integer(I4P),                  intent(out) :: iostat
   character(len=:), allocatable, intent(out) :: iomsg

   iostat = 0_I4P ; iomsg = '' ; vec = 0.0_R8P
   if (i0 + 2_I4P > nw) then
      iostat = 1_I4P ; iomsg = 'scene: expected 3 coordinates' ; return
   endif
   vec(1) = parse_num(words(i0), iostat, iomsg) ; if (iostat /= 0_I4P) return
   vec(2) = parse_num(words(i0 + 1_I4P), iostat, iomsg) ; if (iostat /= 0_I4P) return
   vec(3) = parse_num(words(i0 + 2_I4P), iostat, iomsg)
   endsubroutine parse_vec3
endmodule foresight_render3d
