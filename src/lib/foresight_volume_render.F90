!< foresight_volume_render, direct 3D volume raycaster with Z-buffer interop, Gaussian bands, brick skipping, and cutaway.
module foresight_volume_render
!< foresight_volume_render, direct 3D volume raycaster with Z-buffer interop, Gaussian bands, brick skipping, and cutaway.
!<
!< Renders translucent 3D scalar volumes (`volume_object`) composited front-to-back over an opaque Z-buffer (`rgb`, `zbuf`)
!< produced by `foresight_render3d`:
!< - Piecewise-linear + Gaussian-band opacity transfer functions (`transfer_function_object`), including IRIS's exact
!<   5-band magma shock preset (`set_iris_shock_preset`) and Beer-Lambert extinction mode (`set_extinction`).
!< - 8x8x8 brick max-value acceleration structure with 3D slab empty-space skipping.
!< - Exact opaque Z-buffer termination (`t_end = min(t_exit, zbuf / cos_theta)`) guaranteeing zero bleed-through behind
!<   opaque STL bodies and Q-criterion isosurfaces.
!< - Soft 3D gradient Blinn-Phong shading, deterministic per-pixel ray jitter (thread-count invariant), and zero-trig
!<   camera-azimuth wedge cutaway (optionally restricted to `vol%bow_band`).
use foresight_gpu, only : gpu_init, gpu_is_available, gpu_sync
use foresight_palette, only : palette_object, palette_words
use foresight_volume, only : volume_object
use foresight_volume_render_kernels, only : compute_light_transmittance_dev, raycast_multivolume_composite_dev, &
                                            raycast_volume_composite_dev
use fundal, only : dev_alloc, dev_free, dev_memcpy_from_device, dev_memcpy_to_device, mydev
use penf, only : I1P, I4P, I8P, R4P, R8P

implicit none
private
public :: MAX_VOLUMES
public :: hg_phase
public :: raycast_multivolume_composite
public :: raycast_multivolume_ray
public :: raycast_volume_composite
public :: raycast_volume_ray
public :: transfer_function_object
public :: volume_render_item

integer(I4P), parameter :: BRICK_SIZE  = 8_I4P   !< Empty-space skipping brick width [voxels].
integer(I4P), parameter :: MAX_VOLUMES = 4_I4P   !< Maximum simultaneous overlapping volumes in a scene.
integer(I4P), parameter :: TLIGHT_MAX  = 128_I4P !< Max per-axis resolution of precomputed 3D `t_light` grid.
real(R8P),    parameter :: PI_R8      = acos(-1.0_R8P)
real(R4P),    parameter :: Z_INF      = 1.0e30_R4P

type :: transfer_function_object
   !< 256-entry color + Beer-Lambert opacity/extinction transfer function.
   real(R4P)    :: lut_rgb(3, 0:255) = 0.0_R4P  !< RGB color (`0..1`) per 8-bit value `0..255`.
   real(R4P)    :: lut_alpha(0:255)  = 0.0_R4P  !< Opacity at `unit_distance` (`0..1`).
   real(R4P)    :: lut_sigma(0:255)  = 0.0_R4P  !< Precomputed Beer-Lambert extinction `-ln(1-alpha)/unit_distance`.
   real(R4P)    :: unit_distance     = 0.06_R4P !< Reference optical distance (IRIS default `0.06`).
   integer(I4P) :: min_visible_u8    = 256_I4P  !< Lowest index `0..255` with `lut_sigma > 0` (for brick skip).
   contains
      procedure, pass(self) :: init                  !< Initialize palette and linear ramp.
      procedure, pass(self) :: set_palette           !< Populate `lut_rgb` from any named foresight palette.
      procedure, pass(self) :: set_piecewise         !< Set piecewise-linear opacity knots over `[0, 1]`.
      procedure, pass(self) :: add_gaussian_band     !< Overlay a Gaussian opacity band `max(op, peak*exp(...))`.
      procedure, pass(self) :: set_iris_shock_preset !< Configure IRIS's 5-band magma shock transfer function.
      procedure, pass(self) :: set_extinction        !< Set direct linear Beer-Lambert extinction `sigma(u8)`.
      procedure, pass(self) :: update_extinction     !< Recompute `lut_sigma` and `min_visible_u8` from `lut_alpha`.
endtype transfer_function_object

type :: volume_render_item
   !< Volume data + transfer function + shading/cutaway parameters + brick max acceleration grid.
   logical                         :: active = .false.
   logical                         :: use_fp32 = .false. !< Raycast continuous FP32 `v32` instead of 8-bit `u8`.
   integer(I4P)                    :: nx = 0_I4P, ny = 0_I4P, nz = 0_I4P
   real(R4P)                       :: lo(3) = 0.0_R4P, hi(3) = 0.0_R4P, spacing(3) = 1.0_R4P, inv_sp(3) = 1.0_R4P
   real(R4P)                       :: v_min = 0.0_R4P, v_inv_span = 1.0_R4P !< FP32 normalization `clamp((v-v_min)*v_inv_span,0,1)`.
   integer(I1P),       allocatable :: u8(:,:,:)        !< Unsigned 8-bit volume `(nx, ny, nz)`.
   real(R4P),          allocatable :: v32(:,:,:)       !< Continuous FP32 volume `(nx, ny, nz)` when `use_fp32=.true.`.
   logical,            allocatable :: bow_band(:,:,:)  !< Optional bow-shock band mask.
   logical                         :: has_bow = .false.
   integer(I4P)                    :: nbx = 0_I4P, nby = 0_I4P, nbz = 0_I4P
   integer(I4P),       allocatable :: brick_max(:,:,:) !< Max quantized bin `0..255` per 8x8x8 brick (padded for trilinear).
   real(R4P),          allocatable :: brick_min(:,:,:) !< Min FP32 value per 8x8x8 brick when `use_fp32=.true.`.
   real(R4P),          allocatable :: brick_max_f(:,:,:) !< Max FP32 value per 8x8x8 brick when `use_fp32=.true.`.
   type(transfer_function_object)  :: tf
   real(R4P)                       :: sample_step      = 0.5_R4P  !< Step size in voxels (e.g. `0.5`, HQ `0.25`).
   logical                         :: shade            = .true.   !< Enable 3D gradient shading.
   real(R4P)                       :: ambient          = 0.50_R4P !< IRIS VTK ambient.
   real(R4P)                       :: diffuse          = 0.55_R4P !< IRIS VTK diffuse.
   real(R4P)                       :: specular         = 0.12_R4P !< IRIS VTK specular.
   real(R4P)                       :: shininess        = 20.0_R4P !< IRIS VTK specular power.
   logical                         :: jitter           = .true.   !< Deterministic per-pixel ray start jitter.
   logical                         :: cutaway          = .false.  !< Enable camera-azimuth wedge cutaway.
   integer(I4P)                    :: cutaway_axis     = 1_I4P    !< Symmetry axis (`1=x`, `2=y`, `3=z`).
   real(R4P)                       :: cutaway_angle    = 90.0_R4P !< Full wedge opening angle [deg].
   logical                         :: cutaway_bow_only = .true.   !< Apply cutaway only where `bow_band` is true.
   ! Volumetric self-shadowing & Henyey-Greenstein single scattering (D1)
   logical                         :: vol_shadows         = .false.  !< Enable 3D key-light transmittance grid `t_light`.
   real(R4P)                       :: vol_shadow_strength = 0.75_R4P !< Volumetric shadow attenuation strength (`0..1`).
   real(R4P)                       :: scattering_g        = 0.0_R4P  !< Henyey-Greenstein asymmetry `g` in `(-0.95, 0.95)`.
   integer(I4P)                    :: amr_level           = 0_I4P    !< AMR refinement level (`0`=coarsest; finer masks coarser).
   real(R4P)                       :: grad_opacity        = 0.0_R4P  !< Gradient-magnitude opacity modulation weight in `[0, 1]`.
   real(R4P)                       :: grad_scale          = 0.0_R4P  !< Reference gradient magnitude (auto if `<= 0`).
   logical                         :: clip_active         = .false.  !< Active 3D clip plane synced from `scene3d_object`.
   real(R4P)                       :: clip_origin(3)      = 0.0_R4P  !< Clip-plane point (world space).
   real(R4P)                       :: clip_normal(3)      = [1.0_R4P, 0.0_R4P, 0.0_R4P] !< Unit normal into kept half-space.
   integer(I4P)                    :: tlx = 0_I4P, tly = 0_I4P, tlz = 0_I4P
   real(R4P),          allocatable :: t_light(:,:,:)        !< Precomputed 3D key-light transmittance `(tlx, tly, tlz)`.
   logical                         :: has_t_light = .false. !< True when `t_light` (or `t_light_dev`) is up-to-date.
   real(R4P)                       :: t_light_dir(3) = 0.0_R4P !< Key-light direction used for cached `t_light`.
   ! Persistent FUNDAL device pointers (allocated lazily on GPU builds; reused across orbit frames)
   logical                         :: on_device        = .false.
   integer(I4P)                    :: dev_w = 0_I4P, dev_h = 0_I4P
   integer(I1P),       pointer     :: u8_dev(:,:,:)        => null()
   real(R4P),          pointer     :: v32_dev(:,:,:)       => null()
   integer(I4P),       pointer     :: brick_max_dev(:,:,:) => null()
   integer(I1P),       pointer     :: bow_dev(:,:,:)       => null()
   real(R4P),          pointer     :: t_light_dev(:,:,:)   => null()
   real(R4P),          pointer     :: lut_rgb_dev(:,:)     => null()
   real(R4P),          pointer     :: lut_sigma_dev(:)     => null()
   real(R4P),          pointer     :: rgb_dev(:,:,:)       => null()
   real(R4P),          pointer     :: zbuf_dev(:,:)        => null()
   contains
      procedure, pass(self) :: free                        !< Release volume copy, brick grid, and GPU buffers.
      procedure, pass(self) :: setup                       !< Populate from `volume_object` and build brick grid.
      procedure, pass(self) :: compute_light_transmittance !< Precompute 3D key-light transmittance grid `t_light`.
      procedure, pass(self) :: upload_device               !< Upload volume, brick grid, and LUTs to GPU via FUNDAL.
      procedure, pass(self) :: release_device              !< Free persistent FUNDAL GPU buffers.
      final                 :: volume_render_item_finalize !< Automatic elemental GPU cleanup on scope exit.
endtype volume_render_item

contains
   subroutine init(self, palette, unit_distance)
   !< Initialize transfer function with named palette (default `'magma'`) and zero opacity.
   class(transfer_function_object), intent(inout)        :: self
   character(len=*),                intent(in), optional :: palette
   real(R8P),                       intent(in), optional :: unit_distance
   character(len=:), allocatable                         :: pname

   pname = 'magma'
   if (present(palette)) then
      if (len_trim(palette) > 0) pname = trim(palette)
   endif
   call self%set_palette(pname)
   self%lut_alpha = 0.0_R4P
   self%unit_distance = 0.06_R4P
   if (present(unit_distance)) self%unit_distance = real(max(unit_distance, 1.0e-6_R8P), R4P)
   call self%update_extinction()
   endsubroutine init

   subroutine set_palette(self, palette)
   !< Populate 256-entry `lut_rgb` from any named `foresight` palette.
   class(transfer_function_object), intent(inout) :: self
   character(len=*),                intent(in)    :: palette
   type(palette_object)                           :: pal
   character(len=:), allocatable                  :: err
   integer(I4P)                                   :: i
   real(R8P)                                      :: c(3)

   call palette_words(trim(palette), pal, err)
   do i = 0_I4P, 255_I4P
      c = pal%rgb1(real(i, R8P) / 255.0_R8P)
      self%lut_rgb(:, i) = real(c, R4P)
   enddo
   endsubroutine set_palette

   pure subroutine set_piecewise(self, knots_x, knots_op)
   !< Set piecewise-linear opacity transfer function over normalized scalar `x in [0, 1]`.
   class(transfer_function_object), intent(inout) :: self
   real(R8P),                       intent(in)    :: knots_x(:), knots_op(:)
   integer(I4P)                                   :: nk, i, k
   real(R8P)                                      :: x, t, op

   nk = min(size(knots_x, kind=I4P), size(knots_op, kind=I4P))
   if (nk < 1_I4P) return
   do i = 0_I4P, 255_I4P
      x = real(i, R8P) / 255.0_R8P
      if (x <= knots_x(1)) then
         op = knots_op(1)
      elseif (x >= knots_x(nk)) then
         op = knots_op(nk)
      else
         op = knots_op(nk)
         do k = 1_I4P, nk - 1_I4P
            if (x >= knots_x(k) .and. x <= knots_x(k + 1_I4P)) then
               t = (x - knots_x(k)) / max(knots_x(k + 1_I4P) - knots_x(k), 1.0e-30_R8P)
               op = (1.0_R8P - t) * knots_op(k) + t * knots_op(k + 1_I4P)
               exit
            endif
         enddo
      endif
      self%lut_alpha(i) = real(min(max(op, 0.0_R8P), 0.9999_R8P), R4P)
   enddo
   call self%update_extinction()
   endsubroutine set_piecewise

   pure subroutine add_gaussian_band(self, center, peak, width)
   !< Overlay a contour-like Gaussian opacity band `max(op, peak * exp(-0.5*((x - center)/width)^2))`.
   class(transfer_function_object), intent(inout) :: self
   real(R8P),                       intent(in)    :: center, peak, width
   integer(I4P)                                   :: i
   real(R8P)                                      :: x, g

   if (width <= 0.0_R8P) return
   do i = 0_I4P, 255_I4P
      x = real(i, R8P) / 255.0_R8P
      g = peak * exp(-0.5_R8P * ((x - center) / width)**2)
      self%lut_alpha(i) = max(self%lut_alpha(i), real(min(max(g, 0.0_R8P), 0.9999_R8P), R4P))
   enddo
   call self%update_extinction()
   endsubroutine add_gaussian_band

   subroutine set_iris_shock_preset(self, palette, unit_distance)
   !< Configure IRIS's exact 5-band magma shock transfer function (`album3d_volume_render.py`).
   class(transfer_function_object), intent(inout)        :: self
   character(len=*),                intent(in), optional :: palette
   real(R8P),                       intent(in), optional :: unit_distance
   real(R8P), parameter :: BANDS(5) = [0.50_R8P, 0.60_R8P, 0.70_R8P, 0.80_R8P, 0.90_R8P]
   integer(I4P)         :: k

   call self%init(palette=palette, unit_distance=unit_distance)
   call self%set_piecewise([0.0_R8P, 0.42_R8P, 0.72_R8P, 1.0_R8P], [0.0_R8P, 0.0_R8P, 0.08_R8P, 0.50_R8P])
   do k = 1_I4P, 5_I4P
      call self%add_gaussian_band(BANDS(k), 0.75_R8P, 0.012_R8P)
   enddo
   endsubroutine set_iris_shock_preset

   subroutine set_extinction(self, sigma_max, palette)
   !< Configure exact linear Beer-Lambert extinction `sigma(u8) = sigma_max * (u8 / 255)` (ideal for analytic slabs).
   class(transfer_function_object), intent(inout)        :: self
   real(R8P),                       intent(in)           :: sigma_max
   character(len=*),                intent(in), optional :: palette
   integer(I4P)                                          :: i
   real(R8P)                                             :: s

   call self%init(palette=palette, unit_distance=1.0_R8P)
   self%min_visible_u8 = 256_I4P
   do i = 0_I4P, 255_I4P
      s = max(sigma_max, 0.0_R8P) * real(i, R8P) / 255.0_R8P
      self%lut_sigma(i) = real(s, R4P)
      self%lut_alpha(i) = real(1.0_R8P - exp(-s), R4P)
      if (self%lut_sigma(i) > 1.0e-6_R4P .and. self%min_visible_u8 > i) self%min_visible_u8 = i
   enddo
   endsubroutine set_extinction

   pure subroutine update_extinction(self)
   !< Precompute `lut_sigma(i) = -ln(1 - lut_alpha(i)) / unit_distance` and `min_visible_u8`.
   class(transfer_function_object), intent(inout) :: self
   integer(I4P)                                   :: i
   real(R4P)                                      :: inv_d, a

   inv_d = 1.0_R4P / max(self%unit_distance, 1.0e-6_R4P)
   self%min_visible_u8 = 256_I4P
   do i = 0_I4P, 255_I4P
      a = min(max(self%lut_alpha(i), 0.0_R4P), 0.9999_R4P)
      if (a > 1.0e-5_R4P) then
         self%lut_sigma(i) = -log(1.0_R4P - a) * inv_d
         if (self%min_visible_u8 > i) self%min_visible_u8 = i
      else
         self%lut_sigma(i) = 0.0_R4P
      endif
   enddo
   endsubroutine update_extinction

   subroutine free(self)
   !< Release volume buffers, brick acceleration grid, and any persistent FUNDAL GPU buffers.
   class(volume_render_item), intent(inout) :: self

   call self%release_device()
   self%active = .false.
   self%use_fp32 = .false.
   self%has_bow = .false.
   self%nx = 0_I4P ; self%ny = 0_I4P ; self%nz = 0_I4P
   if (allocated(self%u8)) deallocate(self%u8)
   if (allocated(self%v32)) deallocate(self%v32)
   if (allocated(self%bow_band)) deallocate(self%bow_band)
   if (allocated(self%brick_max)) deallocate(self%brick_max)
   if (allocated(self%brick_min)) deallocate(self%brick_min)
   if (allocated(self%brick_max_f)) deallocate(self%brick_max_f)
   if (allocated(self%t_light)) deallocate(self%t_light)
   self%vol_shadows = .false.
   self%vol_shadow_strength = 0.75_R4P
   self%scattering_g = 0.0_R4P
   self%tlx = 0_I4P ; self%tly = 0_I4P ; self%tlz = 0_I4P
   self%has_t_light = .false.
   self%t_light_dir = 0.0_R4P
   endsubroutine free

   impure elemental subroutine volume_render_item_finalize(self)
   !< Automatic elemental finalizer releasing persistent FUNDAL device buffers on scalar or array scope exit.
   type(volume_render_item), intent(inout) :: self

   call self%release_device()
   endsubroutine volume_render_item_finalize

   subroutine release_device(self)
   !< Release all persistent FUNDAL device buffers associated with `self`.
   class(volume_render_item), intent(inout) :: self

   if (associated(self%u8_dev))        call dev_free(self%u8_dev, mydev)
   if (associated(self%v32_dev))       call dev_free(self%v32_dev, mydev)
   if (associated(self%brick_max_dev)) call dev_free(self%brick_max_dev, mydev)
   if (associated(self%bow_dev))       call dev_free(self%bow_dev, mydev)
   if (associated(self%t_light_dev))   call dev_free(self%t_light_dev, mydev)
   if (associated(self%lut_rgb_dev))   call dev_free(self%lut_rgb_dev, mydev)
   if (associated(self%lut_sigma_dev)) call dev_free(self%lut_sigma_dev, mydev)
   if (associated(self%rgb_dev))       call dev_free(self%rgb_dev, mydev)
   if (associated(self%zbuf_dev))      call dev_free(self%zbuf_dev, mydev)
   self%dev_w = 0_I4P ; self%dev_h = 0_I4P
   self%on_device = .false.
   endsubroutine release_device

   subroutine upload_device(self)
   !< Upload volume (`u8` or FP32 `v32`), `brick_max`, optional `bow_band`, and transfer function LUTs to GPU via FUNDAL.
   !< Persistent across orbit frames; no-op when already uploaded or when no GPU backend is active.
   class(volume_render_item), intent(inout), target :: self
   integer(I1P), allocatable, target                :: bow_u8(:,:,:), u8_dummy(:,:,:)
   real(R4P),    allocatable, target                :: v32_dummy(:,:,:)
   real(R4P),                 target                :: lrgb(3, 256), lsig(256), tl_dummy(1, 1, 1)
   integer(I4P)                                     :: ierr, nb_x, nb_y, nb_z, i, j, k

   if (.not. self%active .or. self%on_device) return
   if (.not. gpu_is_available()) return
   call gpu_init()

   if (self%use_fp32) then
      allocate(u8_dummy(1, 1, 1)) ; u8_dummy = 0_I1P
      call dev_alloc(fptr_dev=self%u8_dev,  ubounds=[1_I4P, 1_I4P, 1_I4P],         ierr=ierr, label='vol_u8_d')
      call dev_alloc(fptr_dev=self%v32_dev, ubounds=[self%nx, self%ny, self%nz],   ierr=ierr, label='vol_v32')
      if (ierr /= 0_I4P) then ; call self%release_device() ; return ; endif
      call dev_memcpy_to_device(dst=self%u8_dev,  src=u8_dummy, ierr=ierr)
      call dev_memcpy_to_device(dst=self%v32_dev, src=self%v32, ierr=ierr)
   else
      allocate(v32_dummy(1, 1, 1)) ; v32_dummy = 0.0_R4P
      call dev_alloc(fptr_dev=self%u8_dev,  ubounds=[self%nx, self%ny, self%nz],   ierr=ierr, label='vol_u8')
      call dev_alloc(fptr_dev=self%v32_dev, ubounds=[1_I4P, 1_I4P, 1_I4P],         ierr=ierr, label='vol_v32_d')
      if (ierr /= 0_I4P) then ; call self%release_device() ; return ; endif
      call dev_memcpy_to_device(dst=self%u8_dev,  src=self%u8,   ierr=ierr)
      call dev_memcpy_to_device(dst=self%v32_dev, src=v32_dummy, ierr=ierr)
   endif

   call dev_alloc(fptr_dev=self%brick_max_dev, ubounds=[self%nbx, self%nby, self%nbz], ierr=ierr, label='vol_bricks')
   if (ierr /= 0_I4P) then ; call self%release_device() ; return ; endif
   call dev_memcpy_to_device(dst=self%brick_max_dev, src=self%brick_max, ierr=ierr)

   if (self%has_bow .and. allocated(self%bow_band)) then
      nb_x = self%nx ; nb_y = self%ny ; nb_z = self%nz
      allocate(bow_u8(nb_x, nb_y, nb_z))
      do k = 1_I4P, nb_z
         do j = 1_I4P, nb_y
            do i = 1_I4P, nb_x
               bow_u8(i, j, k) = merge(1_I1P, 0_I1P, self%bow_band(i, j, k))
            enddo
         enddo
      enddo
   else
      nb_x = 1_I4P ; nb_y = 1_I4P ; nb_z = 1_I4P
      allocate(bow_u8(1, 1, 1))
      bow_u8 = 0_I1P
   endif
   call dev_alloc(fptr_dev=self%bow_dev, ubounds=[nb_x, nb_y, nb_z], ierr=ierr, label='vol_bow')
   if (ierr /= 0_I4P) then ; call self%release_device() ; return ; endif
   call dev_memcpy_to_device(dst=self%bow_dev, src=bow_u8, ierr=ierr)

   if (self%vol_shadows .and. self%tlx > 0_I4P) then
      call dev_alloc(fptr_dev=self%t_light_dev, ubounds=[self%tlx, self%tly, self%tlz], ierr=ierr, label='vol_tlight')
      if (ierr /= 0_I4P) then ; call self%release_device() ; return ; endif
      if (allocated(self%t_light)) call dev_memcpy_to_device(dst=self%t_light_dev, src=self%t_light, ierr=ierr)
   else
      tl_dummy = 1.0_R4P
      call dev_alloc(fptr_dev=self%t_light_dev, ubounds=[1_I4P, 1_I4P, 1_I4P], ierr=ierr, label='vol_tlight_d')
      if (ierr /= 0_I4P) then ; call self%release_device() ; return ; endif
      call dev_memcpy_to_device(dst=self%t_light_dev, src=tl_dummy, ierr=ierr)
   endif

   do i = 0_I4P, 255_I4P
      lrgb(:, i + 1_I4P) = self%tf%lut_rgb(:, i)
      lsig(i + 1_I4P)    = self%tf%lut_sigma(i)
   enddo
   call dev_alloc(fptr_dev=self%lut_rgb_dev, ubounds=[3_I4P, 256_I4P], ierr=ierr, label='vol_lut_rgb')
   call dev_alloc(fptr_dev=self%lut_sigma_dev, ubounds=[256_I4P], ierr=ierr, label='vol_lut_sigma')
   if (ierr /= 0_I4P) then ; call self%release_device() ; return ; endif
   call dev_memcpy_to_device(dst=self%lut_rgb_dev, src=lrgb, ierr=ierr)
   call dev_memcpy_to_device(dst=self%lut_sigma_dev, src=lsig, ierr=ierr)
   self%on_device = .true.
   endsubroutine upload_device

   subroutine setup(self, vol, tf, sample_step, shade, ambient, diffuse, specular, shininess, jitter, &
                    cutaway, cutaway_axis, cutaway_angle, cutaway_bow_only, use_fp32, v_range, &
                    vol_shadows, vol_shadow_strength, scattering_g, amr_level, grad_opacity, grad_scale)
   !< Load `vol` (`v32` in continuous FP32 when `use_fp32=.true.` or `v_range` is present; else `u8` or linearly
   !< quantized `v`), attach `tf`, and build 8x8x8 brick min/max acceleration grids.
   class(volume_render_item),      intent(inout)        :: self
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
   real(R8P),                      intent(in), optional :: grad_opacity
   real(R8P),                      intent(in), optional :: grad_scale
   integer(I4P)                                         :: nx, ny, nz, bx, by, bz, i0, i1, j0, j1, k0, k1, i, j, k, mx, v8
   real(R4P)                                            :: vmin, vmax, inv_v, mn_f, mx_f, fv, gmax, gx_c, gy_c, gz_c
   logical                                              :: want_fp32

   call self%free()
   want_fp32 = present(v_range)
   if (present(use_fp32)) want_fp32 = use_fp32
   if (want_fp32 .and. allocated(vol%v)) then
      nx = size(vol%v, 1, kind=I4P)
      ny = size(vol%v, 2, kind=I4P)
      nz = size(vol%v, 3, kind=I4P)
      if (nx < 2_I4P .or. ny < 2_I4P .or. nz < 2_I4P) return
      allocate(self%v32(nx, ny, nz))
      self%v32 = vol%v
      if (present(v_range)) then
         vmin = real(v_range(1), R4P)
         vmax = real(v_range(2), R4P)
      else
         vmin = minval(self%v32)
         vmax = maxval(self%v32)
      endif
      self%v_min = vmin
      if (vmax > vmin + 1.0e-30_R4P) then
         self%v_inv_span = 1.0_R4P / (vmax - vmin)
      else
         self%v_inv_span = 0.0_R4P
      endif
      self%use_fp32 = .true.
   elseif (allocated(vol%u8)) then
      nx = size(vol%u8, 1, kind=I4P)
      ny = size(vol%u8, 2, kind=I4P)
      nz = size(vol%u8, 3, kind=I4P)
      if (nx < 2_I4P .or. ny < 2_I4P .or. nz < 2_I4P) return
      allocate(self%u8(nx, ny, nz))
      self%u8 = vol%u8
      self%use_fp32 = .false.
   elseif (allocated(vol%v)) then
      nx = size(vol%v, 1, kind=I4P)
      ny = size(vol%v, 2, kind=I4P)
      nz = size(vol%v, 3, kind=I4P)
      if (nx < 2_I4P .or. ny < 2_I4P .or. nz < 2_I4P) return
      vmax = max(maxval(vol%v), 1.0e-30_R4P)
      inv_v = 255.0_R4P / vmax
      allocate(self%u8(nx, ny, nz))
      do k = 1_I4P, nz
         do j = 1_I4P, ny
            do i = 1_I4P, nx
               v8 = min(255_I4P, max(0_I4P, nint(vol%v(i, j, k) * inv_v, I4P)))
               self%u8(i, j, k) = int(merge(v8 - 256_I4P, v8, v8 > 127_I4P), I1P)
            enddo
         enddo
      enddo
      self%use_fp32 = .false.
   else
      return
   endif

   self%nx = nx ; self%ny = ny ; self%nz = nz
   self%lo = real(vol%lo, R4P)
   self%spacing = real(vol%spacing, R4P)
   self%hi = self%lo + real([nx, ny, nz], R4P) * self%spacing
   self%inv_sp = 1.0_R4P / max(self%spacing, 1.0e-30_R4P)
   self%tf = tf

   if (allocated(vol%bow_band)) then
      if (size(vol%bow_band, 1, kind=I4P) == nx .and. size(vol%bow_band, 2, kind=I4P) == ny .and. &
          size(vol%bow_band, 3, kind=I4P) == nz) then
         allocate(self%bow_band(nx, ny, nz))
         self%bow_band = vol%bow_band
         self%has_bow = .true.
      endif
   endif

   self%sample_step = 0.5_R4P ; if (present(sample_step)) self%sample_step = real(max(sample_step, 0.05_R8P), R4P)
   self%shade = .true. ; if (present(shade)) self%shade = shade
   if (present(ambient)) self%ambient = real(ambient, R4P)
   if (present(diffuse)) self%diffuse = real(diffuse, R4P)
   if (present(specular)) self%specular = real(specular, R4P)
   if (present(shininess)) self%shininess = real(shininess, R4P)
   self%jitter = .true. ; if (present(jitter)) self%jitter = jitter
   self%cutaway = .false. ; if (present(cutaway)) self%cutaway = cutaway
   self%cutaway_axis = 1_I4P ; if (present(cutaway_axis)) self%cutaway_axis = min(max(cutaway_axis, 1_I4P), 3_I4P)
   self%cutaway_angle = 90.0_R4P ; if (present(cutaway_angle)) self%cutaway_angle = real(max(cutaway_angle, 0.0_R8P), R4P)
   self%cutaway_bow_only = self%has_bow
   if (present(cutaway_bow_only)) self%cutaway_bow_only = cutaway_bow_only .and. self%has_bow
   self%vol_shadows = .false. ; if (present(vol_shadows)) self%vol_shadows = vol_shadows
   self%vol_shadow_strength = 0.75_R4P
   if (present(vol_shadow_strength)) self%vol_shadow_strength = real(min(max(vol_shadow_strength, 0.0_R8P), 1.0_R8P), R4P)
   self%scattering_g = 0.0_R4P
   if (present(scattering_g)) self%scattering_g = real(min(max(scattering_g, -0.95_R8P), 0.95_R8P), R4P)
   self%amr_level = 0_I4P
   if (present(amr_level)) self%amr_level = max(amr_level, 0_I4P)
   self%grad_opacity = 0.0_R4P
   if (present(grad_opacity)) self%grad_opacity = real(min(max(grad_opacity, 0.0_R8P), 1.0_R8P), R4P)
   self%grad_scale = 0.0_R4P
   if (present(grad_scale)) self%grad_scale = real(max(grad_scale, 0.0_R8P), R4P)
   self%clip_active = .false.
   if (self%grad_opacity > 1.0e-5_R4P .and. self%grad_scale <= 0.0_R4P) then
      gmax = 0.0_R4P
      if (self%use_fp32) then
         do k = 2_I4P, nz - 1_I4P
            do j = 2_I4P, ny - 1_I4P
               do i = 2_I4P, nx - 1_I4P
                  gx_c = 0.5_R4P * (self%v32(i + 1_I4P, j, k) - self%v32(i - 1_I4P, j, k)) * self%inv_sp(1)
                  gy_c = 0.5_R4P * (self%v32(i, j + 1_I4P, k) - self%v32(i, j - 1_I4P, k)) * self%inv_sp(2)
                  gz_c = 0.5_R4P * (self%v32(i, j, k + 1_I4P) - self%v32(i, j, k - 1_I4P)) * self%inv_sp(3)
                  gmax = max(gmax, sqrt(gx_c * gx_c + gy_c * gy_c + gz_c * gz_c))
               enddo
            enddo
         enddo
      else
         do k = 2_I4P, nz - 1_I4P
            do j = 2_I4P, ny - 1_I4P
               do i = 2_I4P, nx - 1_I4P
                  gx_c = real(iand(int(self%u8(i + 1_I4P, j, k), I4P), 255_I4P) - &
                              iand(int(self%u8(i - 1_I4P, j, k), I4P), 255_I4P), R4P)
                  gy_c = real(iand(int(self%u8(i, j + 1_I4P, k), I4P), 255_I4P) - &
                              iand(int(self%u8(i, j - 1_I4P, k), I4P), 255_I4P), R4P)
                  gz_c = real(iand(int(self%u8(i, j, k + 1_I4P), I4P), 255_I4P) - &
                              iand(int(self%u8(i, j, k - 1_I4P), I4P), 255_I4P), R4P)
                  gmax = max(gmax, sqrt(gx_c * gx_c + gy_c * gy_c + gz_c * gz_c))
               enddo
            enddo
         enddo
      endif
      self%grad_scale = max(0.35_R4P * gmax, 1.0e-6_R4P)
   endif
   if (self%vol_shadows) then
      self%tlx = min(nx, TLIGHT_MAX) ; self%tly = min(ny, TLIGHT_MAX) ; self%tlz = min(nz, TLIGHT_MAX)
   else
      self%tlx = 0_I4P ; self%tly = 0_I4P ; self%tlz = 0_I4P
   endif
   self%has_t_light = .false.
   self%t_light_dir = 0.0_R4P

   ! Build 8x8x8 brick min/max acceleration grids (padded by +1 voxel to cover trilinear footprint safely)
   self%nbx = (nx + BRICK_SIZE - 1_I4P) / BRICK_SIZE
   self%nby = (ny + BRICK_SIZE - 1_I4P) / BRICK_SIZE
   self%nbz = (nz + BRICK_SIZE - 1_I4P) / BRICK_SIZE
   allocate(self%brick_max(self%nbx, self%nby, self%nbz))
   if (self%use_fp32) then
      allocate(self%brick_min(self%nbx, self%nby, self%nbz), self%brick_max_f(self%nbx, self%nby, self%nbz))
      !$omp parallel do default(none) shared(self, nx, ny, nz) &
      !$omp private(bx, by, bz, i0, i1, j0, j1, k0, k1, i, j, k, mn_f, mx_f, fv) schedule(static)
      do bz = 1_I4P, self%nbz
         k0 = max(1_I4P, (bz - 1_I4P) * BRICK_SIZE)
         k1 = min(nz, bz * BRICK_SIZE + 1_I4P)
         do by = 1_I4P, self%nby
            j0 = max(1_I4P, (by - 1_I4P) * BRICK_SIZE)
            j1 = min(ny, by * BRICK_SIZE + 1_I4P)
            do bx = 1_I4P, self%nbx
               i0 = max(1_I4P, (bx - 1_I4P) * BRICK_SIZE)
               i1 = min(nx, bx * BRICK_SIZE + 1_I4P)
               mn_f = huge(1.0_R4P) ; mx_f = -huge(1.0_R4P)
               do k = k0, k1
                  do j = j0, j1
                     do i = i0, i1
                        fv = self%v32(i, j, k)
                        if (fv < mn_f) mn_f = fv
                        if (fv > mx_f) mx_f = fv
                     enddo
                  enddo
               enddo
               self%brick_min(bx, by, bz) = mn_f
               self%brick_max_f(bx, by, bz) = mx_f
               self%brick_max(bx, by, bz) = min(255_I4P, max(0_I4P, &
                  ceiling(255.0_R4P * min(1.0_R4P, max(0.0_R4P, (mx_f - self%v_min) * self%v_inv_span)), I4P)))
            enddo
         enddo
      enddo
      !$omp end parallel do
   else
      !$omp parallel do default(none) shared(self, nx, ny, nz) private(bx, by, bz, i0, i1, j0, j1, k0, k1, i, j, k, mx, v8) &
      !$omp schedule(static)
      do bz = 1_I4P, self%nbz
         k0 = max(1_I4P, (bz - 1_I4P) * BRICK_SIZE)
         k1 = min(nz, bz * BRICK_SIZE + 1_I4P)
         do by = 1_I4P, self%nby
            j0 = max(1_I4P, (by - 1_I4P) * BRICK_SIZE)
            j1 = min(ny, by * BRICK_SIZE + 1_I4P)
            do bx = 1_I4P, self%nbx
               i0 = max(1_I4P, (bx - 1_I4P) * BRICK_SIZE)
               i1 = min(nx, bx * BRICK_SIZE + 1_I4P)
               mx = 0_I4P
               do k = k0, k1
                  do j = j0, j1
                     do i = i0, i1
                        v8 = iand(int(self%u8(i, j, k), I4P), 255_I4P)
                        if (v8 > mx) mx = v8
                     enddo
                  enddo
               enddo
               self%brick_max(bx, by, bz) = mx
            enddo
         enddo
      enddo
      !$omp end parallel do
   endif
   self%active = .true.
   endsubroutine setup

   pure function hg_phase(cos_th, g) result(p)
   !< Normalized Henyey-Greenstein phase function `p(cos_th, g)` satisfying `int_{4*pi} p dOmega = 1`.
   real(R8P), intent(in) :: cos_th !< Cosine of scattering angle (`[-1, 1]`).
   real(R8P), intent(in) :: g      !< Asymmetry parameter `g` in `(-1, 1)` (`>0` forward, `<0` backward).
   real(R8P)             :: p, gc, mu, denom

   gc = min(max(g, -0.99_R8P), 0.99_R8P)
   mu = min(max(cos_th, -1.0_R8P), 1.0_R8P)
   denom = max(1.0_R8P + gc * gc - 2.0_R8P * gc * mu, 1.0e-12_R8P)
   p = (1.0_R8P - gc * gc) / (4.0_R8P * PI_R8 * denom * sqrt(denom))
   endfunction hg_phase

   pure function sample_t_light_host(t_light, tlx, tly, tlz, vlo, vhi, p) result(t_l)
   !< Trilinearly sample precomputed 3D key-light transmittance grid `t_light(tlx, tly, tlz)` at world point `p`.
   real(R4P),    intent(in) :: t_light(:,:,:)
   integer(I4P), intent(in) :: tlx, tly, tlz
   real(R4P),    intent(in) :: vlo(3), vhi(3), p(3)
   real(R4P)                :: t_l, ftx, fty, ftz, ttx, tty, ttz
   integer(I4P)             :: ti0, tj0, tk0, ti1, tj1, tk1

   ftx = (p(1) - vlo(1)) / max(vhi(1) - vlo(1), 1.0e-20_R4P) * real(tlx, R4P) + 0.5_R4P
   fty = (p(2) - vlo(2)) / max(vhi(2) - vlo(2), 1.0e-20_R4P) * real(tly, R4P) + 0.5_R4P
   ftz = (p(3) - vlo(3)) / max(vhi(3) - vlo(3), 1.0e-20_R4P) * real(tlz, R4P) + 0.5_R4P
   ti0 = min(max(int(floor(ftx), I4P), 1_I4P), tlx) ; ti1 = min(ti0 + 1_I4P, tlx)
   ttx = min(max(ftx - real(ti0, R4P), 0.0_R4P), 1.0_R4P)
   tj0 = min(max(int(floor(fty), I4P), 1_I4P), tly) ; tj1 = min(tj0 + 1_I4P, tly)
   tty = min(max(fty - real(tj0, R4P), 0.0_R4P), 1.0_R4P)
   tk0 = min(max(int(floor(ftz), I4P), 1_I4P), tlz) ; tk1 = min(tk0 + 1_I4P, tlz)
   ttz = min(max(ftz - real(tk0, R4P), 0.0_R4P), 1.0_R4P)
   t_l = (1.0_R4P - ttz) * ((1.0_R4P - tty) * ((1.0_R4P - ttx) * t_light(ti0, tj0, tk0) + &
                                               ttx             * t_light(ti1, tj0, tk0)) + &
                            tty             * ((1.0_R4P - ttx) * t_light(ti0, tj1, tk0) + &
                                               ttx             * t_light(ti1, tj1, tk0))) + &
         ttz             * ((1.0_R4P - tty) * ((1.0_R4P - ttx) * t_light(ti0, tj0, tk1) + &
                                               ttx             * t_light(ti1, tj0, tk1)) + &
                            tty             * ((1.0_R4P - ttx) * t_light(ti0, tj1, tk1) + &
                                               ttx             * t_light(ti1, tj1, tk1)))
   endfunction sample_t_light_host

   subroutine compute_light_transmittance(self, lkey_w, smap, sm_lr, sm_lu, sm_lf, sm_umin, sm_vmin, sm_inv_s, sm_bias, &
                                          use_gpu, sync_host)
   !< Precompute the 3D key-light transmittance grid `t_light(tlx, tly, tlz)` along unit vector `lkey_w` (toward light),
   !< optionally multiplying by opaque shadow-map 3x3 PCF visibility. Runs on FUNDAL GPU when available and active.
   class(volume_render_item), intent(inout), target :: self
   real(R4P),                 intent(in)            :: lkey_w(3)
   real(R4P),                 intent(in), optional  :: smap(:,:)
   real(R4P),                 intent(in), optional  :: sm_lr(3), sm_lu(3), sm_lf(3)
   real(R4P),                 intent(in), optional  :: sm_umin, sm_vmin, sm_inv_s, sm_bias
   logical,                   intent(in), optional  :: use_gpu, sync_host

   integer(I4P)              :: nx, ny, nz, nbx, nby, nbz, tlx, tly, tlz, min_vis, sm_n, has_smap_i, ierr
   integer(I4P)              :: nu_x, nu_y, nu_z, nv_x, nv_y, nv_z, i, j, k, bx, by, bz, i0, j0, k0, i1, j1, k1
   integer(I4P)              :: lut_i, lut_i1, nsteps, st, pcf_dx, pcf_dy, sm_ix, sm_iy, sm_vis
   real(R4P)                 :: ldir(3), lnrm, vlo(3), vhi(3), vsp(3), inv_sp(3), bsw(3), step_l, v_min, v_inv_sp
   real(R4P)                 :: lr(3), lu(3), lf(3), s_umin, s_vmin, s_invs, s_bias
   real(R4P)                 :: dlx, dly, dlz, p0x, p0y, p0z, il1, il2, il3, t_ex_x, t_ex_y, t_ex_z, t_ed
   real(R4P)                 :: occ_vis, su_f, sv_f, sd_f, t, t_next, dt, t_skip, tau
   real(R4P)                 :: p1, p2, p3, fx, fy, fz, tx, ty, tz, blo1, blo2, blo3, bhi1, bhi2, bhi3
   real(R4P)                 :: b_ex_x, b_ex_y, b_ex_z, s000, s100, s010, s110, s001, s101, s011, s111
   real(R4P)                 :: sval, u_lut, tf_w, sig
   real(R4P), target         :: sm_dummy(1, 1)
   real(R4P), pointer        :: smap_d(:,:)
   logical                   :: run_gpu, want_host, is_fp32

   if (.not. self%active) return
   lnrm = sqrt(sum(lkey_w * lkey_w))
   if (lnrm <= 1.0e-20_R4P) return
   ldir = lkey_w / lnrm

   nx = self%nx ; ny = self%ny ; nz = self%nz
   nbx = self%nbx ; nby = self%nby ; nbz = self%nbz
   if (self%tlx <= 0_I4P) then
      self%tlx = min(nx, TLIGHT_MAX) ; self%tly = min(ny, TLIGHT_MAX) ; self%tlz = min(nz, TLIGHT_MAX)
   endif
   tlx = self%tlx ; tly = self%tly ; tlz = self%tlz
   vlo = self%lo ; vhi = self%hi ; vsp = self%spacing ; inv_sp = self%inv_sp
   bsw = real(BRICK_SIZE, R4P) * vsp
   min_vis = self%tf%min_visible_u8
   step_l = max(self%sample_step, 0.5_R4P) * minval(vsp)
   is_fp32 = self%use_fp32
   v_min = self%v_min ; v_inv_sp = self%v_inv_span

   has_smap_i = 0_I4P ; sm_n = 1_I4P
   lr = 0.0_R4P ; lu = 0.0_R4P ; lf = 0.0_R4P
   s_umin = 0.0_R4P ; s_vmin = 0.0_R4P ; s_invs = 1.0_R4P ; s_bias = 0.0_R4P
   if (present(smap) .and. present(sm_lr) .and. present(sm_lu) .and. present(sm_lf) .and. &
       present(sm_umin) .and. present(sm_vmin) .and. present(sm_inv_s) .and. present(sm_bias)) then
      if (size(smap, 1) > 1 .and. size(smap, 2) > 1) then
         has_smap_i = 1_I4P
         sm_n = size(smap, 1, kind=I4P)
         lr = sm_lr ; lu = sm_lu ; lf = sm_lf
         s_umin = sm_umin ; s_vmin = sm_vmin ; s_invs = sm_inv_s ; s_bias = sm_bias
      endif
   endif

   run_gpu = gpu_is_available()
   if (present(use_gpu)) run_gpu = use_gpu .and. gpu_is_available()
   want_host = .true.
   if (present(sync_host)) want_host = sync_host

   if (run_gpu) then
      if (.not. self%on_device) call self%upload_device()
      if (self%on_device) then
         if (.not. associated(self%t_light_dev) .or. &
             size(self%t_light_dev, 1, kind=I4P) /= tlx .or. &
             size(self%t_light_dev, 2, kind=I4P) /= tly .or. &
             size(self%t_light_dev, 3, kind=I4P) /= tlz) then
            if (associated(self%t_light_dev)) call dev_free(self%t_light_dev, mydev)
            call dev_alloc(fptr_dev=self%t_light_dev, ubounds=[tlx, tly, tlz], ierr=ierr, label='vol_tlight')
         endif
         call dev_alloc(fptr_dev=smap_d, ubounds=[sm_n, sm_n], ierr=ierr, label='vol_smap')
         if (has_smap_i /= 0_I4P) then
            call dev_memcpy_to_device(dst=smap_d, src=smap, ierr=ierr)
         else
            sm_dummy = Z_INF
            call dev_memcpy_to_device(dst=smap_d, src=sm_dummy, ierr=ierr)
         endif
         nu_x = size(self%u8_dev, 1, kind=I4P) ; nu_y = size(self%u8_dev, 2, kind=I4P) ; nu_z = size(self%u8_dev, 3, kind=I4P)
         nv_x = size(self%v32_dev, 1, kind=I4P) ; nv_y = size(self%v32_dev, 2, kind=I4P) ; nv_z = size(self%v32_dev, 3, kind=I4P)
         call compute_light_transmittance_dev(nx, ny, nz, nu_x, nu_y, nu_z, nv_x, nv_y, nv_z, &
                                              nbx, nby, nbz, tlx, tly, tlz, sm_n, &
                                              self%u8_dev, self%v32_dev, self%brick_max_dev, self%lut_sigma_dev, &
                                              smap_d, self%t_light_dev, merge(1_I4P, 0_I4P, is_fp32), v_min, v_inv_sp, &
                                              vlo(1), vlo(2), vlo(3), vhi(1), vhi(2), vhi(3), &
                                              inv_sp(1), inv_sp(2), inv_sp(3), bsw(1), bsw(2), bsw(3), min_vis, step_l, &
                                              ldir(1), ldir(2), ldir(3), has_smap_i, &
                                              lr(1), lr(2), lr(3), lu(1), lu(2), lu(3), lf(1), lf(2), lf(3), &
                                              s_umin, s_vmin, s_invs, s_bias)
         call gpu_sync()
         if (want_host) then
            if (allocated(self%t_light)) then
               if (size(self%t_light, 1, kind=I4P) /= tlx .or. size(self%t_light, 2, kind=I4P) /= tly .or. &
                   size(self%t_light, 3, kind=I4P) /= tlz) deallocate(self%t_light)
            endif
            if (.not. allocated(self%t_light)) allocate(self%t_light(tlx, tly, tlz))
            call dev_memcpy_from_device(dst=self%t_light, src=self%t_light_dev, ierr=ierr)
         endif
         call dev_free(smap_d, mydev)
         self%t_light_dir = ldir
         self%has_t_light = .true.
         return
      endif
   endif

   if (allocated(self%t_light)) then
      if (size(self%t_light, 1, kind=I4P) /= tlx .or. size(self%t_light, 2, kind=I4P) /= tly .or. &
          size(self%t_light, 3, kind=I4P) /= tlz) deallocate(self%t_light)
   endif
   if (.not. allocated(self%t_light)) allocate(self%t_light(tlx, tly, tlz))

   dlx = (vhi(1) - vlo(1)) / real(max(tlx, 1_I4P), R4P)
   dly = (vhi(2) - vlo(2)) / real(max(tly, 1_I4P), R4P)
   dlz = (vhi(3) - vlo(3)) / real(max(tlz, 1_I4P), R4P)
   if (abs(ldir(1)) > 1.0e-12_R4P) then ; il1 = 1.0_R4P / ldir(1) ; else ; il1 = 0.0_R4P ; endif
   if (abs(ldir(2)) > 1.0e-12_R4P) then ; il2 = 1.0_R4P / ldir(2) ; else ; il2 = 0.0_R4P ; endif
   if (abs(ldir(3)) > 1.0e-12_R4P) then ; il3 = 1.0_R4P / ldir(3) ; else ; il3 = 0.0_R4P ; endif

   !$omp parallel do default(none) &
   !$omp shared(self, nx, ny, nz, nbx, nby, nbz, tlx, tly, tlz, vlo, vhi, inv_sp, bsw, min_vis, step_l, &
   !$omp        is_fp32, v_min, v_inv_sp, ldir, il1, il2, il3, dlx, dly, dlz, &
   !$omp        has_smap_i, sm_n, smap, lr, lu, lf, s_umin, s_vmin, s_invs, s_bias) &
   !$omp private(i, j, k, p0x, p0y, p0z, occ_vis, su_f, sv_f, sd_f, pcf_dx, pcf_dy, sm_ix, sm_iy, sm_vis, &
   !$omp         t_ex_x, t_ex_y, t_ex_z, t_ed, tau, t, nsteps, st, t_next, dt, p1, p2, p3, fx, fy, fz, &
   !$omp         bx, by, bz, blo1, blo2, blo3, bhi1, bhi2, bhi3, b_ex_x, b_ex_y, b_ex_z, t_skip, &
   !$omp         i0, j0, k0, i1, j1, k1, tx, ty, tz, s000, s100, s010, s110, s001, s101, s011, s111, &
   !$omp         sval, u_lut, lut_i, lut_i1, tf_w, sig) &
   !$omp schedule(dynamic, 1)
   do k = 1_I4P, tlz
      p0z = vlo(3) + (real(k, R4P) - 0.5_R4P) * dlz
      do j = 1_I4P, tly
         p0y = vlo(2) + (real(j, R4P) - 0.5_R4P) * dly
         do i = 1_I4P, tlx
            p0x = vlo(1) + (real(i, R4P) - 0.5_R4P) * dlx

            occ_vis = 1.0_R4P
            if (has_smap_i /= 0_I4P) then
               su_f = ((p0x * lr(1) + p0y * lr(2) + p0z * lr(3)) - s_umin) * s_invs
               sv_f = ((p0x * lu(1) + p0y * lu(2) + p0z * lu(3)) - s_vmin) * s_invs
               sd_f =  (p0x * lf(1) + p0y * lf(2) + p0z * lf(3))
               if (su_f >= 1.0_R4P .and. su_f <= real(sm_n, R4P) .and. &
                   sv_f >= 1.0_R4P .and. sv_f <= real(sm_n, R4P)) then
                  sm_vis = 0_I4P
                  do pcf_dy = -1_I4P, 1_I4P
                     sm_iy = min(max(nint(sv_f, I4P) + pcf_dy, 1_I4P), sm_n)
                     do pcf_dx = -1_I4P, 1_I4P
                        sm_ix = min(max(nint(su_f, I4P) + pcf_dx, 1_I4P), sm_n)
                        if (sd_f - s_bias <= smap(sm_ix, sm_iy)) sm_vis = sm_vis + 1_I4P
                     enddo
                  enddo
                  occ_vis = real(sm_vis, R4P) / 9.0_R4P
                  if (occ_vis <= 0.0_R4P) then
                     self%t_light(i, j, k) = 0.0_R4P
                     cycle
                  endif
               endif
            endif

            t_ex_x = merge((vhi(1) - p0x) * il1, (vlo(1) - p0x) * il1, ldir(1) >= 0.0_R4P)
            t_ex_y = merge((vhi(2) - p0y) * il2, (vlo(2) - p0y) * il2, ldir(2) >= 0.0_R4P)
            t_ex_z = merge((vhi(3) - p0z) * il3, (vlo(3) - p0z) * il3, ldir(3) >= 0.0_R4P)
            if (abs(ldir(1)) <= 1.0e-12_R4P) t_ex_x = Z_INF
            if (abs(ldir(2)) <= 1.0e-12_R4P) t_ex_y = Z_INF
            if (abs(ldir(3)) <= 1.0e-12_R4P) t_ex_z = Z_INF
            t_ed = min(t_ex_x, min(t_ex_y, t_ex_z))
            if (t_ed <= 1.0e-6_R4P) then
               self%t_light(i, j, k) = occ_vis
               cycle
            endif

            tau = 0.0_R4P
            t = 0.0_R4P
            nsteps = int(t_ed / step_l, I4P) + 4_I4P
            st = 0_I4P
            do while (t < t_ed .and. st < nsteps)
               st = st + 1_I4P
               t_next = min(t + step_l, t_ed)
               dt = t_next - t
               if (dt <= 1.0e-7_R4P) exit

               p1 = p0x + (t + 0.5_R4P * dt) * ldir(1)
               p2 = p0y + (t + 0.5_R4P * dt) * ldir(2)
               p3 = p0z + (t + 0.5_R4P * dt) * ldir(3)
               fx = (p1 - vlo(1)) * inv_sp(1)
               fy = (p2 - vlo(2)) * inv_sp(2)
               fz = (p3 - vlo(3)) * inv_sp(3)

               bx = min(max(int(floor(fx), I4P) / BRICK_SIZE + 1_I4P, 1_I4P), nbx)
               by = min(max(int(floor(fy), I4P) / BRICK_SIZE + 1_I4P, 1_I4P), nby)
               bz = min(max(int(floor(fz), I4P) / BRICK_SIZE + 1_I4P, 1_I4P), nbz)
               if (self%brick_max(bx, by, bz) < min_vis) then
                  blo1 = vlo(1) + real(bx - 1_I4P, R4P) * bsw(1)
                  blo2 = vlo(2) + real(by - 1_I4P, R4P) * bsw(2)
                  blo3 = vlo(3) + real(bz - 1_I4P, R4P) * bsw(3)
                  bhi1 = blo1 + bsw(1) ; bhi2 = blo2 + bsw(2) ; bhi3 = blo3 + bsw(3)
                  b_ex_x = merge((bhi1 - p0x) * il1, (blo1 - p0x) * il1, ldir(1) >= 0.0_R4P)
                  b_ex_y = merge((bhi2 - p0y) * il2, (blo2 - p0y) * il2, ldir(2) >= 0.0_R4P)
                  b_ex_z = merge((bhi3 - p0z) * il3, (blo3 - p0z) * il3, ldir(3) >= 0.0_R4P)
                  if (abs(ldir(1)) <= 1.0e-12_R4P) b_ex_x = Z_INF
                  if (abs(ldir(2)) <= 1.0e-12_R4P) b_ex_y = Z_INF
                  if (abs(ldir(3)) <= 1.0e-12_R4P) b_ex_z = Z_INF
                  t_skip = min(b_ex_x, min(b_ex_y, b_ex_z))
                  t = max(t_next, min(t_skip + 1.0e-4_R4P * step_l, t_ed))
                  cycle
               endif

               fx = fx + 0.5_R4P ; fy = fy + 0.5_R4P ; fz = fz + 0.5_R4P
               i0 = min(max(int(floor(fx), I4P), 1_I4P), nx) ; i1 = min(i0 + 1_I4P, nx)
               tx = min(max(fx - real(i0, R4P), 0.0_R4P), 1.0_R4P)
               j0 = min(max(int(floor(fy), I4P), 1_I4P), ny) ; j1 = min(j0 + 1_I4P, ny)
               ty = min(max(fy - real(j0, R4P), 0.0_R4P), 1.0_R4P)
               k0 = min(max(int(floor(fz), I4P), 1_I4P), nz) ; k1 = min(k0 + 1_I4P, nz)
               tz = min(max(fz - real(k0, R4P), 0.0_R4P), 1.0_R4P)

               if (is_fp32) then
                  s000 = self%v32(i0, j0, k0) ; s100 = self%v32(i1, j0, k0)
                  s010 = self%v32(i0, j1, k0) ; s110 = self%v32(i1, j1, k0)
                  s001 = self%v32(i0, j0, k1) ; s101 = self%v32(i1, j0, k1)
                  s011 = self%v32(i0, j1, k1) ; s111 = self%v32(i1, j1, k1)
                  sval = (1.0_R4P - tz) * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s000 + tx * s100) + &
                                           ty             * ((1.0_R4P - tx) * s010 + tx * s110)) + &
                         tz             * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s001 + tx * s101) + &
                                           ty             * ((1.0_R4P - tx) * s011 + tx * s111))
                  u_lut = min(1.0_R4P, max(0.0_R4P, (sval - v_min) * v_inv_sp)) * 255.0_R4P
                  lut_i = min(254_I4P, max(0_I4P, int(floor(u_lut), I4P)))
                  lut_i1 = lut_i + 1_I4P
                  tf_w = u_lut - real(lut_i, R4P)
                  sig = (1.0_R4P - tf_w) * self%tf%lut_sigma(lut_i) + tf_w * self%tf%lut_sigma(lut_i1)
               else
                  s000 = real(iand(int(self%u8(i0, j0, k0), I4P), 255_I4P), R4P)
                  s100 = real(iand(int(self%u8(i1, j0, k0), I4P), 255_I4P), R4P)
                  s010 = real(iand(int(self%u8(i0, j1, k0), I4P), 255_I4P), R4P)
                  s110 = real(iand(int(self%u8(i1, j1, k0), I4P), 255_I4P), R4P)
                  s001 = real(iand(int(self%u8(i0, j0, k1), I4P), 255_I4P), R4P)
                  s101 = real(iand(int(self%u8(i1, j0, k1), I4P), 255_I4P), R4P)
                  s011 = real(iand(int(self%u8(i0, j1, k1), I4P), 255_I4P), R4P)
                  s111 = real(iand(int(self%u8(i1, j1, k1), I4P), 255_I4P), R4P)
                  sval = (1.0_R4P - tz) * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s000 + tx * s100) + &
                                           ty             * ((1.0_R4P - tx) * s010 + tx * s110)) + &
                         tz             * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s001 + tx * s101) + &
                                           ty             * ((1.0_R4P - tx) * s011 + tx * s111))
                  lut_i = min(255_I4P, max(0_I4P, nint(sval, I4P)))
                  sig = self%tf%lut_sigma(lut_i)
               endif

               if (sig > 1.0e-6_R4P) then
                  tau = tau + sig * dt
                  if (tau >= 8.0_R4P) exit
               endif
               t = t_next
            enddo
            self%t_light(i, j, k) = occ_vis * exp(-tau)
         enddo
      enddo
   enddo
   !$omp end parallel do
   self%t_light_dir = ldir
   self%has_t_light = .true.
   endsubroutine compute_light_transmittance

   subroutine raycast_volume_composite(vol, cam_pos, cam_right, cam_up, cam_fwd, fov_deg, is_ortho, ortho_scale, eff_near, &
                                       w, h, rgb, zbuf, use_gpu, key_light, smap, sm_lr, sm_lu, sm_lf, &
                                       sm_umin, sm_vmin, sm_inv_s, sm_bias)
   !< Direct front-to-back volume raycaster compositing `vol` over opaque `(rgb, zbuf)` with exact Z-buffer termination,
   !< optional 3D key-light transmittance shadows (`vol_shadows`), and Henyey-Greenstein single scattering.
   type(volume_render_item), intent(inout)        :: vol
   real(R8P),                intent(in)           :: cam_pos(3), cam_right(3), cam_up(3), cam_fwd(3)
   real(R8P),                intent(in)           :: fov_deg, ortho_scale, eff_near
   logical,                  intent(in)           :: is_ortho
   integer(I4P),             intent(in)           :: w, h
   real(R4P),                intent(inout), target :: rgb(3, w, h)
   real(R4P),                intent(in),    target :: zbuf(w, h)
   logical,                  intent(in), optional :: use_gpu
   real(R4P),                intent(in), optional :: key_light(3)
   real(R4P),                intent(in), optional :: smap(:,:)
   real(R4P),                intent(in), optional :: sm_lr(3), sm_lu(3), sm_lf(3)
   real(R4P),                intent(in), optional :: sm_umin, sm_vmin, sm_inv_s, sm_bias
   real(R4P)                                      :: cpos(3), cr(3), cu(3), cf(3), zn, hw, hh, inv_fy, inv_so
   real(R4P)                                      :: step_w, vlo(3), vhi(3), vsp(3), inv_sp(3), bsize_w(3)
   real(R4P)                                      :: lkey_w(3), cam_az(2), cos_cut, c_axis_c(2), scat_g, sh_str
   integer(I4P)                                   :: nx, ny, nz, nbx, nby, nbz, min_vis, cut_a1, cut_a2
   integer(I4P)                                   :: ierr, nb_x, nb_y, nb_z, nu_x, nu_y, nu_z, nv_x, nv_y, nv_z
   integer(I4P)                                   :: tlx, tly, tlz
   logical                                        :: do_shade, do_jit, do_cut, cut_bow, run_gpu, is_fp32
   logical                                        :: do_vshad, use_hg, did_sh
   ! Thread-private loop variables
   integer(I4P)                            :: px, py, i0, j0, k0, i1, j1, k1, bx, by, bz, lut_i, lut_i1, nsteps, st
   integer(I4P)                            :: ic, jc, kc, im, ip, jm, jp, km, kp
   real(R4P)                               :: sx, sy, ro(3), rd(3), inv_rd(3), cos_th, t_op, t_en, t_ex, t_st, t_ed
   real(R4P)                               :: t0x, t1x, t0y, t1y, t0z, t1z, tmin, tmax, t, t_next, dt, t_skip
   real(R4P)                               :: acc_r, acc_g, acc_b, acc_a, one_ma, p(3), fx, fy, fz, tx, ty, tz
   real(R4P)                               :: s000, s100, s010, s110, s001, s101, s011, s111, sval, u_lut, tf_w, sig, alpha_s
   real(R4P)                               :: c_s(3), gx, gy, gz, g2, inv_g, ndl, hvec(3), ndh, shade_f, spec_f, v_min, v_inv_sp
   real(R4P)                               :: jit_f, u_c, v_c, r_uv, b_ex_x, b_ex_y, b_ex_z, blo_w(3), bhi_w(3)
   real(R4P)                               :: t_l, hg_w, cos_sc, denom_hg, lit_vis, lit_dir
   real(R4P)                               :: cl_d0, cl_dn, g_mod, gm_w, gm_inv
   logical                                 :: do_gmod, has_grad
   integer(I4P)                            :: hval
   integer(I8P)                            :: h64

   if (.not. vol%active .or. vol%tf%min_visible_u8 > 255_I4P) return

   nx = vol%nx ; ny = vol%ny ; nz = vol%nz
   nbx = vol%nbx ; nby = vol%nby ; nbz = vol%nbz
   vlo = vol%lo ; vhi = vol%hi ; vsp = vol%spacing ; inv_sp = vol%inv_sp
   bsize_w = real(BRICK_SIZE, R4P) * vsp
   min_vis = vol%tf%min_visible_u8
   step_w = vol%sample_step * minval(vsp)

   cpos = real(cam_pos, R4P)
   cr = real(cam_right, R4P) ; cu = real(cam_up, R4P) ; cf = real(cam_fwd, R4P)
   zn = real(eff_near, R4P)
   hw = 0.5_R4P * real(w, R4P) ; hh = 0.5_R4P * real(h, R4P)
   inv_fy = real(tan(0.5_R8P * min(max(fov_deg, 1.0_R8P), 170.0_R8P) * PI_R8 / 180.0_R8P) / (0.5_R8P * real(h, R8P)), R4P)
   inv_so = real(max(ortho_scale, 1.0e-12_R8P) / (0.5_R8P * real(h, R8P)), R4P)

   ! Key light direction in world space (override via `key_light`, else render3d studio upper-right key light)
   if (present(key_light)) then
      lkey_w = key_light / max(sqrt(sum(key_light * key_light)), 1.0e-20_R4P)
   else
      lkey_w = 0.42_R4P * cr + 0.55_R4P * cu - 0.72_R4P * cf
      lkey_w = lkey_w / max(sqrt(sum(lkey_w * lkey_w)), 1.0e-20_R4P)
   endif

   do_shade = vol%shade
   do_jit = vol%jitter
   is_fp32 = vol%use_fp32
   v_min = vol%v_min ; v_inv_sp = vol%v_inv_span
   do_vshad = vol%vol_shadows
   sh_str = vol%vol_shadow_strength
   scat_g = vol%scattering_g
   use_hg = abs(scat_g) > 1.0e-4_R4P
   gm_w = vol%grad_opacity
   do_gmod = (gm_w > 1.0e-5_R4P .and. vol%grad_scale > 1.0e-20_R4P)
   gm_inv = 1.0_R4P / max(vol%grad_scale, 1.0e-20_R4P)
   do_cut = vol%cutaway .and. vol%cutaway_angle > 0.0_R4P
   cut_bow = vol%cutaway_bow_only .and. vol%has_bow
   select case (vol%cutaway_axis)
   case (1_I4P) ; cut_a1 = 2_I4P ; cut_a2 = 3_I4P
   case (2_I4P) ; cut_a1 = 1_I4P ; cut_a2 = 3_I4P
   case default ; cut_a1 = 1_I4P ; cut_a2 = 2_I4P
   endselect
   c_axis_c = 0.0_R4P
   cam_az = [cpos(cut_a1) - c_axis_c(1), cpos(cut_a2) - c_axis_c(2)]
   r_uv = sqrt(cam_az(1) * cam_az(1) + cam_az(2) * cam_az(2))
   if (r_uv > 1.0e-12_R4P) then
      cam_az = cam_az / r_uv
   else
      cam_az = [1.0_R4P, 0.0_R4P]
   endif
   cos_cut = real(cos(0.5_R8P * real(vol%cutaway_angle, R8P) * PI_R8 / 180.0_R8P), R4P)

   run_gpu = gpu_is_available()
   if (present(use_gpu)) run_gpu = use_gpu .and. gpu_is_available()
   if (vol%clip_active .or. do_gmod) run_gpu = .false.
   if (do_vshad) then
      call vol%compute_light_transmittance(lkey_w, smap=smap, sm_lr=sm_lr, sm_lu=sm_lu, sm_lf=sm_lf, &
                                           sm_umin=sm_umin, sm_vmin=sm_vmin, sm_inv_s=sm_inv_s, sm_bias=sm_bias, &
                                           use_gpu=run_gpu, sync_host=.not. run_gpu)
   endif
   if (run_gpu) then
      if (.not. vol%on_device) call vol%upload_device()
      if (vol%on_device) then
         if (vol%dev_w /= w .or. vol%dev_h /= h .or. .not. associated(vol%rgb_dev) .or. .not. associated(vol%zbuf_dev)) then
            if (associated(vol%rgb_dev))  call dev_free(vol%rgb_dev, mydev)
            if (associated(vol%zbuf_dev)) call dev_free(vol%zbuf_dev, mydev)
            call dev_alloc(fptr_dev=vol%rgb_dev,  ubounds=[3_I4P, w, h], ierr=ierr, label='vol_rgb')
            call dev_alloc(fptr_dev=vol%zbuf_dev, ubounds=[w, h],        ierr=ierr, label='vol_zbuf')
            vol%dev_w = w ; vol%dev_h = h
         endif
         if (associated(vol%rgb_dev) .and. associated(vol%zbuf_dev)) then
            call dev_memcpy_to_device(dst=vol%rgb_dev,  src=rgb,  ierr=ierr)
            call dev_memcpy_to_device(dst=vol%zbuf_dev, src=zbuf, ierr=ierr)
            nb_x = size(vol%bow_dev, 1, kind=I4P)
            nb_y = size(vol%bow_dev, 2, kind=I4P)
            nb_z = size(vol%bow_dev, 3, kind=I4P)
            nu_x = size(vol%u8_dev, 1, kind=I4P) ; nu_y = size(vol%u8_dev, 2, kind=I4P) ; nu_z = size(vol%u8_dev, 3, kind=I4P)
            nv_x = size(vol%v32_dev, 1, kind=I4P) ; nv_y = size(vol%v32_dev, 2, kind=I4P) ; nv_z = size(vol%v32_dev, 3, kind=I4P)
            tlx = size(vol%t_light_dev, 1, kind=I4P)
            tly = size(vol%t_light_dev, 2, kind=I4P)
            tlz = size(vol%t_light_dev, 3, kind=I4P)
            call raycast_volume_composite_dev(nx, ny, nz, nu_x, nu_y, nu_z, nv_x, nv_y, nv_z, &
                                              nbx, nby, nbz, nb_x, nb_y, nb_z, tlx, tly, tlz, w, h, &
                                              vol%u8_dev, vol%v32_dev, vol%brick_max_dev, vol%bow_dev, vol%t_light_dev, &
                                              vol%lut_rgb_dev, vol%lut_sigma_dev, vol%rgb_dev, vol%zbuf_dev, &
                                              merge(1_I4P, 0_I4P, is_fp32), v_min, v_inv_sp, &
                                              vlo(1), vlo(2), vlo(3), vhi(1), vhi(2), vhi(3), &
                                              vsp(1), vsp(2), vsp(3), inv_sp(1), inv_sp(2), inv_sp(3), &
                                              bsize_w(1), bsize_w(2), bsize_w(3), min_vis, step_w, &
                                              cpos(1), cpos(2), cpos(3), cr(1), cr(2), cr(3), &
                                              cu(1), cu(2), cu(3), cf(1), cf(2), cf(3), &
                                              zn, hw, hh, inv_fy, inv_so, merge(1_I4P, 0_I4P, is_ortho), &
                                              lkey_w(1), lkey_w(2), lkey_w(3), merge(1_I4P, 0_I4P, do_shade), &
                                              merge(1_I4P, 0_I4P, do_jit), merge(1_I4P, 0_I4P, do_cut), &
                                              merge(1_I4P, 0_I4P, cut_bow), cut_a1, cut_a2, cam_az(1), cam_az(2), &
                                              cos_cut, vol%ambient, vol%diffuse, vol%specular, vol%shininess, &
                                              merge(1_I4P, 0_I4P, do_vshad), sh_str, scat_g)
            call gpu_sync()
            call dev_memcpy_from_device(dst=rgb, src=vol%rgb_dev, ierr=ierr)
            return
         endif
      endif
   endif

   !$omp parallel do default(none) &
   !$omp shared(w, h, rgb, zbuf, vol, nx, ny, nz, nbx, nby, nbz, vlo, vhi, vsp, inv_sp, bsize_w, min_vis, step_w, &
   !$omp        cpos, cr, cu, cf, zn, hw, hh, inv_fy, inv_so, is_ortho, lkey_w, do_shade, do_jit, do_cut, cut_bow, &
   !$omp        cut_a1, cut_a2, cam_az, cos_cut, c_axis_c, is_fp32, v_min, v_inv_sp, do_vshad, sh_str, scat_g, use_hg, &
   !$omp        do_gmod, gm_w, gm_inv) &
   !$omp private(px, py, sx, sy, ro, rd, inv_rd, cos_th, t_op, t0x, t1x, t0y, t1y, t0z, t1z, tmin, tmax, &
   !$omp         t_en, t_ex, t_st, t_ed, cl_d0, cl_dn, acc_r, acc_g, acc_b, acc_a, one_ma, hval, h64, jit_f, t, t_next, dt, p, &
   !$omp         fx, fy, fz, bx, by, bz, blo_w, bhi_w, b_ex_x, b_ex_y, b_ex_z, t_skip, i0, j0, k0, i1, j1, k1, &
   !$omp         tx, ty, tz, s000, s100, s010, s110, s001, s101, s011, s111, sval, u_lut, tf_w, lut_i, lut_i1, sig, alpha_s, c_s, &
   !$omp         ic, jc, kc, im, ip, jm, jp, km, kp, gx, gy, gz, g2, inv_g, ndl, hvec, ndh, shade_f, spec_f, &
   !$omp         t_l, hg_w, cos_sc, denom_hg, lit_vis, lit_dir, did_sh, has_grad, g_mod, &
   !$omp         u_c, v_c, r_uv, nsteps, st) &
   !$omp schedule(dynamic, 1)
   do py = 1_I4P, h
      sy = hh - (real(py, R4P) - 0.5_R4P)
      do px = 1_I4P, w
         sx = (real(px, R4P) - 0.5_R4P) - hw
         if (is_ortho) then
            ro = cpos + (sx * inv_so) * cr + (sy * inv_so) * cu
            rd = cf
            cos_th = 1.0_R4P
         else
            ro = cpos
            rd = (sx * inv_fy) * cr + (sy * inv_fy) * cu + cf
            cos_th = 1.0_R4P / sqrt(rd(1) * rd(1) + rd(2) * rd(2) + rd(3) * rd(3))
            rd = rd * cos_th
         endif

         ! Ray-AABB intersection with [vlo, vhi] (safe against rd == 0 under -Ktrap=fp / -ffpe-trap=zero)
         if (abs(rd(1)) > 1.0e-12_R4P) then
            inv_rd(1) = 1.0_R4P / rd(1)
            t0x = (vlo(1) - ro(1)) * inv_rd(1) ; t1x = (vhi(1) - ro(1)) * inv_rd(1)
         else
            inv_rd(1) = 0.0_R4P
            if (ro(1) < vlo(1) .or. ro(1) > vhi(1)) cycle
            t0x = -Z_INF ; t1x = Z_INF
         endif
         if (abs(rd(2)) > 1.0e-12_R4P) then
            inv_rd(2) = 1.0_R4P / rd(2)
            t0y = (vlo(2) - ro(2)) * inv_rd(2) ; t1y = (vhi(2) - ro(2)) * inv_rd(2)
         else
            inv_rd(2) = 0.0_R4P
            if (ro(2) < vlo(2) .or. ro(2) > vhi(2)) cycle
            t0y = -Z_INF ; t1y = Z_INF
         endif
         if (abs(rd(3)) > 1.0e-12_R4P) then
            inv_rd(3) = 1.0_R4P / rd(3)
            t0z = (vlo(3) - ro(3)) * inv_rd(3) ; t1z = (vhi(3) - ro(3)) * inv_rd(3)
         else
            inv_rd(3) = 0.0_R4P
            if (ro(3) < vlo(3) .or. ro(3) > vhi(3)) cycle
            t0z = -Z_INF ; t1z = Z_INF
         endif
         tmin = max(min(t0x, t1x), max(min(t0y, t1y), min(t0z, t1z)))
         tmax = min(max(t0x, t1x), min(max(t0y, t1y), max(t0z, t1z)))
         if (tmax <= tmin .or. tmax <= zn) cycle

         ! Exact Z-buffer termination: never march past opaque geometry!
         if (zbuf(px, py) < Z_INF * 0.5_R4P) then
            t_op = zbuf(px, py) / cos_th
         else
            t_op = Z_INF
         endif
         t_st = max(tmin, zn)
         t_ed = min(tmax, t_op)
         if (vol%clip_active) then
            cl_d0 = (ro(1) - vol%clip_origin(1)) * vol%clip_normal(1) + &
                    (ro(2) - vol%clip_origin(2)) * vol%clip_normal(2) + &
                    (ro(3) - vol%clip_origin(3)) * vol%clip_normal(3)
            cl_dn = rd(1) * vol%clip_normal(1) + rd(2) * vol%clip_normal(2) + rd(3) * vol%clip_normal(3)
            if (abs(cl_dn) <= 1.0e-12_R4P) then
               if (cl_d0 < 0.0_R4P) cycle
            elseif (cl_dn > 0.0_R4P) then
               t_st = max(t_st, -cl_d0 / cl_dn)
            else
               t_ed = min(t_ed, -cl_d0 / cl_dn)
            endif
         endif
         if (t_ed <= t_st + 1.0e-6_R4P) cycle

         acc_r = 0.0_R4P ; acc_g = 0.0_R4P ; acc_b = 0.0_R4P ; acc_a = 0.0_R4P

         ! Deterministic per-pixel hash jitter (overflow-free 64-bit SplitMix, thread-count invariant)
         if (do_jit) then
            h64 = ieor(int(px, I8P) * 73856093_I8P, int(py, I8P) * 19349663_I8P)
            h64 = ieor(h64, ishft(h64, -13_I4P))
            h64 = mod(abs(h64) * 2654435761_I8P, 2147483647_I8P)
            hval = int(iand(ieor(h64, ishft(h64, -11_I4P)), 65535_I8P), I4P)
            jit_f = (real(hval, R4P) + 0.5_R4P) / 65536.0_R4P
         else
            jit_f = 0.5_R4P
         endif

         t = t_st
         nsteps = int((t_ed - t_st) / step_w, I4P) + 4_I4P
         st = 0_I4P
         do while (t < t_ed .and. st < nsteps)
            st = st + 1_I4P
            if (st == 1_I4P) then
               t_next = min(t + jit_f * step_w, t_ed)
            else
               t_next = min(t + step_w, t_ed)
            endif
            dt = t_next - t
            if (dt <= 1.0e-7_R4P) exit

            ! Sample at midpoint of interval [t, t_next]
            p = ro + (t + 0.5_R4P * dt) * rd
            fx = (p(1) - vlo(1)) * inv_sp(1)
            fy = (p(2) - vlo(2)) * inv_sp(2)
            fz = (p(3) - vlo(3)) * inv_sp(3)

            ! 8x8x8 brick empty-space skip
            bx = min(max(int(floor(fx), I4P) / BRICK_SIZE + 1_I4P, 1_I4P), nbx)
            by = min(max(int(floor(fy), I4P) / BRICK_SIZE + 1_I4P, 1_I4P), nby)
            bz = min(max(int(floor(fz), I4P) / BRICK_SIZE + 1_I4P, 1_I4P), nbz)
            if (vol%brick_max(bx, by, bz) < min_vis) then
               blo_w(1) = vlo(1) + real(bx - 1_I4P, R4P) * bsize_w(1)
               blo_w(2) = vlo(2) + real(by - 1_I4P, R4P) * bsize_w(2)
               blo_w(3) = vlo(3) + real(bz - 1_I4P, R4P) * bsize_w(3)
               bhi_w = blo_w + bsize_w
               b_ex_x = merge((bhi_w(1) - ro(1)) * inv_rd(1), (blo_w(1) - ro(1)) * inv_rd(1), rd(1) >= 0.0_R4P)
               b_ex_y = merge((bhi_w(2) - ro(2)) * inv_rd(2), (blo_w(2) - ro(2)) * inv_rd(2), rd(2) >= 0.0_R4P)
               b_ex_z = merge((bhi_w(3) - ro(3)) * inv_rd(3), (blo_w(3) - ro(3)) * inv_rd(3), rd(3) >= 0.0_R4P)
               if (abs(rd(1)) <= 1.0e-12_R4P) b_ex_x = Z_INF
               if (abs(rd(2)) <= 1.0e-12_R4P) b_ex_y = Z_INF
               if (abs(rd(3)) <= 1.0e-12_R4P) b_ex_z = Z_INF
               t_skip = min(b_ex_x, min(b_ex_y, b_ex_z))
               t = max(t_next, min(t_skip + 1.0e-4_R4P * step_w, t_ed))
               cycle
            endif

            ! Camera-azimuth wedge cutaway (zero-trig dot test)
            if (do_cut) then
               u_c = p(cut_a1) - c_axis_c(1)
               v_c = p(cut_a2) - c_axis_c(2)
               r_uv = sqrt(u_c * u_c + v_c * v_c)
               if (r_uv > 1.0e-6_R4P .and. (u_c * cam_az(1) + v_c * cam_az(2)) > r_uv * cos_cut) then
                  if (.not. cut_bow) then
                     t = t_next
                     cycle
                  else
                     ic = min(max(int(floor(fx), I4P) + 1_I4P, 1_I4P), nx)
                     jc = min(max(int(floor(fy), I4P) + 1_I4P, 1_I4P), ny)
                     kc = min(max(int(floor(fz), I4P) + 1_I4P, 1_I4P), nz)
                     if (vol%bow_band(ic, jc, kc)) then
                        t = t_next
                        cycle
                     endif
                  endif
               endif
            endif

            ! Trilinear sample at cell-centered coordinates (center i sits at fx = i - 0.5)
            fx = fx + 0.5_R4P ; fy = fy + 0.5_R4P ; fz = fz + 0.5_R4P
            i0 = min(max(int(floor(fx), I4P), 1_I4P), nx)
            i1 = min(i0 + 1_I4P, nx)
            tx = min(max(fx - real(i0, R4P), 0.0_R4P), 1.0_R4P)
            j0 = min(max(int(floor(fy), I4P), 1_I4P), ny)
            j1 = min(j0 + 1_I4P, ny)
            ty = min(max(fy - real(j0, R4P), 0.0_R4P), 1.0_R4P)
            k0 = min(max(int(floor(fz), I4P), 1_I4P), nz)
            k1 = min(k0 + 1_I4P, nz)
            tz = min(max(fz - real(k0, R4P), 0.0_R4P), 1.0_R4P)

            if (is_fp32) then
               s000 = vol%v32(i0, j0, k0) ; s100 = vol%v32(i1, j0, k0)
               s010 = vol%v32(i0, j1, k0) ; s110 = vol%v32(i1, j1, k0)
               s001 = vol%v32(i0, j0, k1) ; s101 = vol%v32(i1, j0, k1)
               s011 = vol%v32(i0, j1, k1) ; s111 = vol%v32(i1, j1, k1)
               sval = (1.0_R4P - tz) * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s000 + tx * s100) + &
                                        ty             * ((1.0_R4P - tx) * s010 + tx * s110)) + &
                      tz             * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s001 + tx * s101) + &
                                        ty             * ((1.0_R4P - tx) * s011 + tx * s111))
               u_lut = min(1.0_R4P, max(0.0_R4P, (sval - v_min) * v_inv_sp)) * 255.0_R4P
               lut_i = min(254_I4P, max(0_I4P, int(floor(u_lut), I4P)))
               lut_i1 = lut_i + 1_I4P
               tf_w = u_lut - real(lut_i, R4P)
               sig = (1.0_R4P - tf_w) * vol%tf%lut_sigma(lut_i) + tf_w * vol%tf%lut_sigma(lut_i1)
            else
               s000 = real(iand(int(vol%u8(i0, j0, k0), I4P), 255_I4P), R4P)
               s100 = real(iand(int(vol%u8(i1, j0, k0), I4P), 255_I4P), R4P)
               s010 = real(iand(int(vol%u8(i0, j1, k0), I4P), 255_I4P), R4P)
               s110 = real(iand(int(vol%u8(i1, j1, k0), I4P), 255_I4P), R4P)
               s001 = real(iand(int(vol%u8(i0, j0, k1), I4P), 255_I4P), R4P)
               s101 = real(iand(int(vol%u8(i1, j0, k1), I4P), 255_I4P), R4P)
               s011 = real(iand(int(vol%u8(i0, j1, k1), I4P), 255_I4P), R4P)
               s111 = real(iand(int(vol%u8(i1, j1, k1), I4P), 255_I4P), R4P)
               sval = (1.0_R4P - tz) * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s000 + tx * s100) + &
                                        ty             * ((1.0_R4P - tx) * s010 + tx * s110)) + &
                      tz             * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s001 + tx * s101) + &
                                        ty             * ((1.0_R4P - tx) * s011 + tx * s111))
               lut_i = min(255_I4P, max(0_I4P, nint(sval, I4P)))
               lut_i1 = lut_i
               tf_w = 0.0_R4P
               sig = vol%tf%lut_sigma(lut_i)
            endif

            if (sig > 1.0e-6_R4P) then
               has_grad = .false. ; gx = 0.0_R4P ; gy = 0.0_R4P ; gz = 0.0_R4P ; g2 = 0.0_R4P
               if (do_gmod .or. do_shade) then
                  if (is_fp32) then
                     gx = ((1.0_R4P - tz) * ((1.0_R4P - ty) * (s100 - s000) + ty * (s110 - s010)) + &
                           tz             * ((1.0_R4P - ty) * (s101 - s001) + ty * (s111 - s011))) * inv_sp(1)
                     gy = ((1.0_R4P - tz) * ((1.0_R4P - tx) * (s010 - s000) + tx * (s110 - s100)) + &
                           tz             * ((1.0_R4P - tx) * (s011 - s001) + tx * (s111 - s101))) * inv_sp(2)
                     gz = ((1.0_R4P - ty) * ((1.0_R4P - tx) * (s001 - s000) + tx * (s101 - s100)) + &
                           ty             * ((1.0_R4P - tx) * (s011 - s010) + tx * (s111 - s110))) * inv_sp(3)
                  else
                     ic = min(max(nint(fx, I4P), 1_I4P), nx)
                     jc = min(max(nint(fy, I4P), 1_I4P), ny)
                     kc = min(max(nint(fz, I4P), 1_I4P), nz)
                     im = max(1_I4P, ic - 1_I4P) ; ip = min(nx, ic + 1_I4P)
                     jm = max(1_I4P, jc - 1_I4P) ; jp = min(ny, jc + 1_I4P)
                     km = max(1_I4P, kc - 1_I4P) ; kp = min(nz, kc + 1_I4P)
                     gx = real(iand(int(vol%u8(ip, jc, kc), I4P), 255_I4P) - iand(int(vol%u8(im, jc, kc), I4P), 255_I4P), R4P)
                     gy = real(iand(int(vol%u8(ic, jp, kc), I4P), 255_I4P) - iand(int(vol%u8(ic, jm, kc), I4P), 255_I4P), R4P)
                     gz = real(iand(int(vol%u8(ic, jc, kp), I4P), 255_I4P) - iand(int(vol%u8(ic, jc, km), I4P), 255_I4P), R4P)
                  endif
                  g2 = gx * gx + gy * gy + gz * gz
                  has_grad = .true.
               endif
               if (do_gmod) then
                  g_mod = (1.0_R4P - gm_w) + gm_w * min(1.0_R4P, sqrt(g2) * gm_inv)
                  sig = sig * g_mod
               endif
            endif

            if (sig > 1.0e-6_R4P) then
               alpha_s = 1.0_R4P - exp(-sig * dt)
               if (is_fp32) then
                  c_s = (1.0_R4P - tf_w) * vol%tf%lut_rgb(:, lut_i) + tf_w * vol%tf%lut_rgb(:, lut_i1)
               else
                  c_s = vol%tf%lut_rgb(:, lut_i)
               endif

               t_l = 1.0_R4P
               if (do_vshad .and. allocated(vol%t_light)) then
                  t_l = sample_t_light_host(vol%t_light, vol%tlx, vol%tly, vol%tlz, vlo, vhi, p)
               endif
               if (use_hg) then
                  cos_sc = min(1.0_R4P, max(-1.0_R4P, rd(1) * lkey_w(1) + rd(2) * lkey_w(2) + rd(3) * lkey_w(3)))
                  denom_hg = max(1.0_R4P + scat_g * scat_g - 2.0_R4P * scat_g * cos_sc, 1.0e-5_R4P)
                  hg_w = (1.0_R4P - scat_g * scat_g) / (denom_hg * sqrt(denom_hg))
               else
                  hg_w = 1.0_R4P
               endif

               did_sh = .false.
               if (do_shade .and. has_grad) then
                  if ((is_fp32 .and. g2 > 1.0e-12_R4P) .or. (.not. is_fp32 .and. g2 > 1.0_R4P)) then
                     did_sh = .true.
                     inv_g = 1.0_R4P / sqrt(g2)
                     gx = gx * inv_g ; gy = gy * inv_g ; gz = gz * inv_g
                     ! Two-sided gradient shading (flip normal toward viewer -rd)
                     if (-(gx * rd(1) + gy * rd(2) + gz * rd(3)) < 0.0_R4P) then
                        gx = -gx ; gy = -gy ; gz = -gz
                     endif
                     ndl = max(0.0_R4P, gx * lkey_w(1) + gy * lkey_w(2) + gz * lkey_w(3))
                     hvec = lkey_w - rd
                     hvec = hvec / max(sqrt(hvec(1)*hvec(1) + hvec(2)*hvec(2) + hvec(3)*hvec(3)), 1.0e-20_R4P)
                     ndh = max(0.0_R4P, gx * hvec(1) + gy * hvec(2) + gz * hvec(3))
                     if (do_vshad .or. use_hg) then
                        lit_vis = merge((1.0_R4P - sh_str) + sh_str * t_l, 1.0_R4P, do_vshad)
                        lit_dir = merge((1.0_R4P - sh_str) + sh_str * t_l * hg_w, hg_w, do_vshad)
                        shade_f = vol%ambient * lit_vis + vol%diffuse * ndl * lit_dir
                        if (ndl > 0.0_R4P .and. ndh > 1.0e-3_R4P) then
                           spec_f = vol%specular * (ndh**vol%shininess) * t_l
                        else
                           spec_f = 0.0_R4P
                        endif
                     else
                        shade_f = vol%ambient + vol%diffuse * ndl
                        if (ndl > 0.0_R4P .and. ndh > 1.0e-3_R4P) then
                           spec_f = vol%specular * (ndh**vol%shininess)
                        else
                           spec_f = 0.0_R4P
                        endif
                     endif
                     c_s = min(1.0_R4P, c_s * shade_f + spec_f)
                  endif
               endif
               if (.not. did_sh .and. (do_vshad .or. use_hg)) then
                  if (do_vshad) then
                     lit_dir = (1.0_R4P - sh_str) + sh_str * t_l * hg_w
                  else
                     lit_dir = 0.25_R4P + 0.75_R4P * hg_w
                  endif
                  c_s = min(1.0_R4P, c_s * lit_dir)
               endif

               one_ma = 1.0_R4P - acc_a
               acc_r = acc_r + one_ma * alpha_s * c_s(1)
               acc_g = acc_g + one_ma * alpha_s * c_s(2)
               acc_b = acc_b + one_ma * alpha_s * c_s(3)
               acc_a = acc_a + one_ma * alpha_s
               if (acc_a >= 0.995_R4P) exit
            endif
            t = t_next
         enddo

         if (acc_a > 0.0_R4P) then
            one_ma = 1.0_R4P - acc_a
            rgb(1, px, py) = min(1.0_R4P, max(0.0_R4P, acc_r + one_ma * rgb(1, px, py)))
            rgb(2, px, py) = min(1.0_R4P, max(0.0_R4P, acc_g + one_ma * rgb(2, px, py)))
            rgb(3, px, py) = min(1.0_R4P, max(0.0_R4P, acc_b + one_ma * rgb(3, px, py)))
         endif
      enddo
   enddo
   !$omp end parallel do
   endsubroutine raycast_volume_composite

   pure subroutine raycast_volume_ray(vol, ro, rd, px, py, t_from, t_to, lkey_w, cam_az, cos_cut, cut_a1, cut_a2, &
                                      acc_r, acc_g, acc_b, acc_a, exclude_lo, exclude_hi)
   !< March one ray `(ro, rd)` across the volume interval `[t_from, t_to]`, accumulating front-to-back into `(acc_r,g,b,a)`.
   !< Optional `exclude_lo(3, ne), exclude_hi(3, ne)` masks out finer-level AMR sub-volumes so coarse ranks do not double-count.
   type(volume_render_item), intent(in)           :: vol
   real(R4P),                intent(in)           :: ro(3), rd(3), t_from, t_to, lkey_w(3), cam_az(2), cos_cut
   integer(I4P),             intent(in)           :: px, py, cut_a1, cut_a2
   real(R4P),                intent(inout)        :: acc_r, acc_g, acc_b, acc_a
   real(R4P),                intent(in), optional :: exclude_lo(:,:), exclude_hi(:,:)
   real(R4P)                                      :: inv_rd(3), t0x, t1x, t0y, t1y, t0z, t1z, tmin, tmax, t_st, t_ed
   real(R4P)                                      :: vlo(3), vhi(3), vsp(3), inv_sp(3), bsize_w(3), step_w
   real(R4P)                                      :: jit_f, t, t_next, dt, p(3), fx, fy, fz, blo_w(3), bhi_w(3)
   real(R4P)                                      :: b_ex_x, b_ex_y, b_ex_z, t_skip, tx, ty, tz
   real(R4P)                                      :: s000, s100, s010, s110, s001, s101, s011, s111, sval, u_lut, tf_w, sig, alpha_s
   real(R4P)                                      :: c_s(3), gx, gy, gz, g2, inv_g, ndl, hvec(3), ndh, shade_f, spec_f
   real(R4P)                                      :: u_c, v_c, r_uv, one_ma
   real(R4P)                                      :: e0x, e1x, e0y, e1y, e0z, e1z, te_in, te_out
   integer(I4P)                                   :: nx, ny, nz, nbx, nby, nbz, min_vis, nsteps, st, bx, by, bz
   integer(I4P)                                   :: i0, j0, k0, i1, j1, k1, lut_i, lut_i1, ic, jc, kc, im, ip, jm, jp, km, kp, hval
   integer(I4P)                                   :: n_excl, ie
   integer(I8P)                                   :: h64
   logical                                        :: do_cut, cut_bow, is_fp32, do_vshad, use_hg, did_sh, masked, do_gmod, has_grad
   real(R4P)                                      :: t_l, hg_w, cos_sc, denom_hg, sh_str, scat_g, lit_vis, lit_dir
   real(R4P)                                      :: cl_d0, cl_dn, gm_w, gm_inv, g_mod

   if (.not. vol%active .or. vol%tf%min_visible_u8 > 255_I4P .or. acc_a >= 0.995_R4P) return
   if (t_to <= t_from + 1.0e-6_R4P) return
   n_excl = 0_I4P
   if (present(exclude_lo) .and. present(exclude_hi)) then
      n_excl = min(size(exclude_lo, 2, kind=I4P), size(exclude_hi, 2, kind=I4P))
   endif

   nx = vol%nx ; ny = vol%ny ; nz = vol%nz
   nbx = vol%nbx ; nby = vol%nby ; nbz = vol%nbz
   vlo = vol%lo ; vhi = vol%hi ; vsp = vol%spacing ; inv_sp = vol%inv_sp
   bsize_w = real(BRICK_SIZE, R4P) * vsp
   min_vis = vol%tf%min_visible_u8
   step_w = vol%sample_step * minval(vsp)
   do_cut = vol%cutaway .and. vol%cutaway_angle > 0.0_R4P
   cut_bow = vol%cutaway_bow_only .and. vol%has_bow
   is_fp32 = vol%use_fp32
   do_vshad = vol%vol_shadows .and. allocated(vol%t_light)
   sh_str = vol%vol_shadow_strength
   scat_g = vol%scattering_g
   use_hg = abs(scat_g) > 1.0e-4_R4P
   if (use_hg) then
      cos_sc = min(1.0_R4P, max(-1.0_R4P, rd(1) * lkey_w(1) + rd(2) * lkey_w(2) + rd(3) * lkey_w(3)))
      denom_hg = max(1.0_R4P + scat_g * scat_g - 2.0_R4P * scat_g * cos_sc, 1.0e-5_R4P)
      hg_w = (1.0_R4P - scat_g * scat_g) / (denom_hg * sqrt(denom_hg))
   else
      hg_w = 1.0_R4P
   endif

   if (abs(rd(1)) > 1.0e-12_R4P) then
      inv_rd(1) = 1.0_R4P / rd(1)
      t0x = (vlo(1) - ro(1)) * inv_rd(1) ; t1x = (vhi(1) - ro(1)) * inv_rd(1)
   else
      inv_rd(1) = 0.0_R4P
      if (ro(1) < vlo(1) .or. ro(1) > vhi(1)) return
      t0x = -Z_INF ; t1x = Z_INF
   endif
   if (abs(rd(2)) > 1.0e-12_R4P) then
      inv_rd(2) = 1.0_R4P / rd(2)
      t0y = (vlo(2) - ro(2)) * inv_rd(2) ; t1y = (vhi(2) - ro(2)) * inv_rd(2)
   else
      inv_rd(2) = 0.0_R4P
      if (ro(2) < vlo(2) .or. ro(2) > vhi(2)) return
      t0y = -Z_INF ; t1y = Z_INF
   endif
   if (abs(rd(3)) > 1.0e-12_R4P) then
      inv_rd(3) = 1.0_R4P / rd(3)
      t0z = (vlo(3) - ro(3)) * inv_rd(3) ; t1z = (vhi(3) - ro(3)) * inv_rd(3)
   else
      inv_rd(3) = 0.0_R4P
      if (ro(3) < vlo(3) .or. ro(3) > vhi(3)) return
      t0z = -Z_INF ; t1z = Z_INF
   endif
   tmin = max(min(t0x, t1x), max(min(t0y, t1y), min(t0z, t1z)))
   tmax = min(max(t0x, t1x), min(max(t0y, t1y), max(t0z, t1z)))
   t_st = max(tmin, t_from)
   t_ed = min(tmax, t_to)
   if (vol%clip_active) then
      cl_d0 = (ro(1) - vol%clip_origin(1)) * vol%clip_normal(1) + &
              (ro(2) - vol%clip_origin(2)) * vol%clip_normal(2) + &
              (ro(3) - vol%clip_origin(3)) * vol%clip_normal(3)
      cl_dn = rd(1) * vol%clip_normal(1) + rd(2) * vol%clip_normal(2) + rd(3) * vol%clip_normal(3)
      if (abs(cl_dn) <= 1.0e-12_R4P) then
         if (cl_d0 < 0.0_R4P) return
      elseif (cl_dn > 0.0_R4P) then
         t_st = max(t_st, -cl_d0 / cl_dn)
      else
         t_ed = min(t_ed, -cl_d0 / cl_dn)
      endif
   endif
   if (t_ed <= t_st + 1.0e-6_R4P) return
   gm_w = vol%grad_opacity
   do_gmod = (gm_w > 1.0e-5_R4P .and. vol%grad_scale > 1.0e-20_R4P)
   gm_inv = 1.0_R4P / max(vol%grad_scale, 1.0e-20_R4P)

   if (vol%jitter) then
      h64 = ieor(int(px, I8P) * 73856093_I8P, int(py, I8P) * 19349663_I8P)
      h64 = ieor(h64, ishft(h64, -13_I4P))
      h64 = mod(abs(h64) * 2654435761_I8P, 2147483647_I8P)
      hval = int(iand(ieor(h64, ishft(h64, -11_I8P)), 65535_I8P), I4P)
      jit_f = (real(hval, R4P) + 0.5_R4P) / 65536.0_R4P
   else
      jit_f = 0.5_R4P
   endif

   t = t_st
   nsteps = int((t_ed - t_st) / step_w, I4P) + 4_I4P
   st = 0_I4P
   do while (t < t_ed .and. st < nsteps)
      st = st + 1_I4P
      if (st == 1_I4P) then
         t_next = min(t + jit_f * step_w, t_ed)
      else
         t_next = min(t + step_w, t_ed)
      endif
      if (n_excl > 0_I4P) then
         masked = .false.
         do ie = 1_I4P, n_excl
            if (abs(rd(1)) > 1.0e-12_R4P) then
               e0x = (exclude_lo(1, ie) - ro(1)) * inv_rd(1) ; e1x = (exclude_hi(1, ie) - ro(1)) * inv_rd(1)
            elseif (ro(1) < exclude_lo(1, ie) .or. ro(1) > exclude_hi(1, ie)) then
               cycle
            else
               e0x = -Z_INF ; e1x = Z_INF
            endif
            if (abs(rd(2)) > 1.0e-12_R4P) then
               e0y = (exclude_lo(2, ie) - ro(2)) * inv_rd(2) ; e1y = (exclude_hi(2, ie) - ro(2)) * inv_rd(2)
            elseif (ro(2) < exclude_lo(2, ie) .or. ro(2) > exclude_hi(2, ie)) then
               cycle
            else
               e0y = -Z_INF ; e1y = Z_INF
            endif
            if (abs(rd(3)) > 1.0e-12_R4P) then
               e0z = (exclude_lo(3, ie) - ro(3)) * inv_rd(3) ; e1z = (exclude_hi(3, ie) - ro(3)) * inv_rd(3)
            elseif (ro(3) < exclude_lo(3, ie) .or. ro(3) > exclude_hi(3, ie)) then
               cycle
            else
               e0z = -Z_INF ; e1z = Z_INF
            endif
            te_in  = max(min(e0x, e1x), max(min(e0y, e1y), min(e0z, e1z)))
            te_out = min(max(e0x, e1x), min(max(e0y, e1y), max(e0z, e1z)))
            if (te_out <= te_in + 1.0e-6_R4P) cycle
            if (t >= te_in - 1.0e-6_R4P .and. t < te_out - 1.0e-6_R4P) then
               t = min(te_out, t_ed)
               masked = .true. ; exit
            elseif (t < te_in .and. t_next > te_in) then
               t_next = te_in
            endif
         enddo
         if (masked) cycle
      endif
      dt = t_next - t
      if (dt <= 1.0e-7_R4P) exit

      p = ro + (t + 0.5_R4P * dt) * rd
      fx = (p(1) - vlo(1)) * inv_sp(1)
      fy = (p(2) - vlo(2)) * inv_sp(2)
      fz = (p(3) - vlo(3)) * inv_sp(3)

      bx = min(max(int(floor(fx), I4P) / BRICK_SIZE + 1_I4P, 1_I4P), nbx)
      by = min(max(int(floor(fy), I4P) / BRICK_SIZE + 1_I4P, 1_I4P), nby)
      bz = min(max(int(floor(fz), I4P) / BRICK_SIZE + 1_I4P, 1_I4P), nbz)
      if (vol%brick_max(bx, by, bz) < min_vis) then
         blo_w(1) = vlo(1) + real(bx - 1_I4P, R4P) * bsize_w(1)
         blo_w(2) = vlo(2) + real(by - 1_I4P, R4P) * bsize_w(2)
         blo_w(3) = vlo(3) + real(bz - 1_I4P, R4P) * bsize_w(3)
         bhi_w = blo_w + bsize_w
         b_ex_x = merge((bhi_w(1) - ro(1)) * inv_rd(1), (blo_w(1) - ro(1)) * inv_rd(1), rd(1) >= 0.0_R4P)
         b_ex_y = merge((bhi_w(2) - ro(2)) * inv_rd(2), (blo_w(2) - ro(2)) * inv_rd(2), rd(2) >= 0.0_R4P)
         b_ex_z = merge((bhi_w(3) - ro(3)) * inv_rd(3), (blo_w(3) - ro(3)) * inv_rd(3), rd(3) >= 0.0_R4P)
         if (abs(rd(1)) <= 1.0e-12_R4P) b_ex_x = Z_INF
         if (abs(rd(2)) <= 1.0e-12_R4P) b_ex_y = Z_INF
         if (abs(rd(3)) <= 1.0e-12_R4P) b_ex_z = Z_INF
         t_skip = min(b_ex_x, min(b_ex_y, b_ex_z))
         t = max(t_next, min(t_skip + 1.0e-4_R4P * step_w, t_ed))
         cycle
      endif

      if (do_cut) then
         u_c = p(cut_a1) ; v_c = p(cut_a2)
         r_uv = sqrt(u_c * u_c + v_c * v_c)
         if (r_uv > 1.0e-6_R4P .and. (u_c * cam_az(1) + v_c * cam_az(2)) > r_uv * cos_cut) then
            if (.not. cut_bow) then
               t = t_next ; cycle
            else
               ic = min(max(int(floor(fx), I4P) + 1_I4P, 1_I4P), nx)
               jc = min(max(int(floor(fy), I4P) + 1_I4P, 1_I4P), ny)
               kc = min(max(int(floor(fz), I4P) + 1_I4P, 1_I4P), nz)
               if (vol%bow_band(ic, jc, kc)) then
                  t = t_next ; cycle
               endif
            endif
         endif
      endif

      fx = fx + 0.5_R4P ; fy = fy + 0.5_R4P ; fz = fz + 0.5_R4P
      i0 = min(max(int(floor(fx), I4P), 1_I4P), nx) ; i1 = min(i0 + 1_I4P, nx)
      tx = min(max(fx - real(i0, R4P), 0.0_R4P), 1.0_R4P)
      j0 = min(max(int(floor(fy), I4P), 1_I4P), ny) ; j1 = min(j0 + 1_I4P, ny)
      ty = min(max(fy - real(j0, R4P), 0.0_R4P), 1.0_R4P)
      k0 = min(max(int(floor(fz), I4P), 1_I4P), nz) ; k1 = min(k0 + 1_I4P, nz)
      tz = min(max(fz - real(k0, R4P), 0.0_R4P), 1.0_R4P)

      if (is_fp32) then
         s000 = vol%v32(i0, j0, k0) ; s100 = vol%v32(i1, j0, k0)
         s010 = vol%v32(i0, j1, k0) ; s110 = vol%v32(i1, j1, k0)
         s001 = vol%v32(i0, j0, k1) ; s101 = vol%v32(i1, j0, k1)
         s011 = vol%v32(i0, j1, k1) ; s111 = vol%v32(i1, j1, k1)
         sval = (1.0_R4P - tz) * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s000 + tx * s100) + &
                                  ty             * ((1.0_R4P - tx) * s010 + tx * s110)) + &
                tz             * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s001 + tx * s101) + &
                                  ty             * ((1.0_R4P - tx) * s011 + tx * s111))
         u_lut = min(1.0_R4P, max(0.0_R4P, (sval - vol%v_min) * vol%v_inv_span)) * 255.0_R4P
         lut_i = min(254_I4P, max(0_I4P, int(floor(u_lut), I4P)))
         lut_i1 = lut_i + 1_I4P
         tf_w = u_lut - real(lut_i, R4P)
         sig = (1.0_R4P - tf_w) * vol%tf%lut_sigma(lut_i) + tf_w * vol%tf%lut_sigma(lut_i1)
      else
         s000 = real(iand(int(vol%u8(i0, j0, k0), I4P), 255_I4P), R4P)
         s100 = real(iand(int(vol%u8(i1, j0, k0), I4P), 255_I4P), R4P)
         s010 = real(iand(int(vol%u8(i0, j1, k0), I4P), 255_I4P), R4P)
         s110 = real(iand(int(vol%u8(i1, j1, k0), I4P), 255_I4P), R4P)
         s001 = real(iand(int(vol%u8(i0, j0, k1), I4P), 255_I4P), R4P)
         s101 = real(iand(int(vol%u8(i1, j0, k1), I4P), 255_I4P), R4P)
         s011 = real(iand(int(vol%u8(i0, j1, k1), I4P), 255_I4P), R4P)
         s111 = real(iand(int(vol%u8(i1, j1, k1), I4P), 255_I4P), R4P)
         sval = (1.0_R4P - tz) * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s000 + tx * s100) + &
                                  ty             * ((1.0_R4P - tx) * s010 + tx * s110)) + &
                tz             * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s001 + tx * s101) + &
                                  ty             * ((1.0_R4P - tx) * s011 + tx * s111))
         lut_i = min(255_I4P, max(0_I4P, nint(sval, I4P)))
         lut_i1 = lut_i
         tf_w = 0.0_R4P
         sig = vol%tf%lut_sigma(lut_i)
      endif

      if (sig > 1.0e-6_R4P) then
         has_grad = .false. ; gx = 0.0_R4P ; gy = 0.0_R4P ; gz = 0.0_R4P ; g2 = 0.0_R4P
         if (do_gmod .or. vol%shade) then
            if (is_fp32) then
               gx = ((1.0_R4P - tz) * ((1.0_R4P - ty) * (s100 - s000) + ty * (s110 - s010)) + &
                     tz             * ((1.0_R4P - ty) * (s101 - s001) + ty * (s111 - s011))) * inv_sp(1)
               gy = ((1.0_R4P - tz) * ((1.0_R4P - tx) * (s010 - s000) + tx * (s110 - s100)) + &
                     tz             * ((1.0_R4P - tx) * (s011 - s001) + tx * (s111 - s101))) * inv_sp(2)
               gz = ((1.0_R4P - ty) * ((1.0_R4P - tx) * (s001 - s000) + tx * (s101 - s100)) + &
                     ty             * ((1.0_R4P - tx) * (s011 - s010) + tx * (s111 - s110))) * inv_sp(3)
            else
               ic = min(max(nint(fx, I4P), 1_I4P), nx)
               jc = min(max(nint(fy, I4P), 1_I4P), ny)
               kc = min(max(nint(fz, I4P), 1_I4P), nz)
               im = max(1_I4P, ic - 1_I4P) ; ip = min(nx, ic + 1_I4P)
               jm = max(1_I4P, jc - 1_I4P) ; jp = min(ny, jc + 1_I4P)
               km = max(1_I4P, kc - 1_I4P) ; kp = min(nz, kc + 1_I4P)
               gx = real(iand(int(vol%u8(ip, jc, kc), I4P), 255_I4P) - iand(int(vol%u8(im, jc, kc), I4P), 255_I4P), R4P)
               gy = real(iand(int(vol%u8(ic, jp, kc), I4P), 255_I4P) - iand(int(vol%u8(ic, jm, kc), I4P), 255_I4P), R4P)
               gz = real(iand(int(vol%u8(ic, jc, kp), I4P), 255_I4P) - iand(int(vol%u8(ic, jc, km), I4P), 255_I4P), R4P)
            endif
            g2 = gx * gx + gy * gy + gz * gz
            has_grad = .true.
         endif
         if (do_gmod) then
            g_mod = (1.0_R4P - gm_w) + gm_w * min(1.0_R4P, sqrt(g2) * gm_inv)
            sig = sig * g_mod
         endif
      endif

      if (sig > 1.0e-6_R4P) then
         alpha_s = 1.0_R4P - exp(-sig * dt)
         if (is_fp32) then
            c_s = (1.0_R4P - tf_w) * vol%tf%lut_rgb(:, lut_i) + tf_w * vol%tf%lut_rgb(:, lut_i1)
         else
            c_s = vol%tf%lut_rgb(:, lut_i)
         endif
         t_l = 1.0_R4P
         if (do_vshad) t_l = sample_t_light_host(vol%t_light, vol%tlx, vol%tly, vol%tlz, vlo, vhi, p)
         did_sh = .false.
         if (vol%shade .and. has_grad) then
            if ((is_fp32 .and. g2 > 1.0e-12_R4P) .or. (.not. is_fp32 .and. g2 > 1.0_R4P)) then
               did_sh = .true.
               inv_g = 1.0_R4P / sqrt(g2)
               gx = gx * inv_g ; gy = gy * inv_g ; gz = gz * inv_g
               if (-(gx * rd(1) + gy * rd(2) + gz * rd(3)) < 0.0_R4P) then
                  gx = -gx ; gy = -gy ; gz = -gz
               endif
               ndl = max(0.0_R4P, gx * lkey_w(1) + gy * lkey_w(2) + gz * lkey_w(3))
               hvec = lkey_w - rd
               hvec = hvec / max(sqrt(hvec(1)*hvec(1) + hvec(2)*hvec(2) + hvec(3)*hvec(3)), 1.0e-20_R4P)
               ndh = max(0.0_R4P, gx * hvec(1) + gy * hvec(2) + gz * hvec(3))
               if (do_vshad .or. use_hg) then
                  lit_vis = merge((1.0_R4P - sh_str) + sh_str * t_l, 1.0_R4P, do_vshad)
                  lit_dir = merge((1.0_R4P - sh_str) + sh_str * t_l * hg_w, hg_w, do_vshad)
                  shade_f = vol%ambient * lit_vis + vol%diffuse * ndl * lit_dir
                  if (ndl > 0.0_R4P .and. ndh > 1.0e-3_R4P) then
                     spec_f = vol%specular * (ndh**vol%shininess) * t_l
                  else
                     spec_f = 0.0_R4P
                  endif
               else
                  shade_f = vol%ambient + vol%diffuse * ndl
                  if (ndl > 0.0_R4P .and. ndh > 1.0e-3_R4P) then
                     spec_f = vol%specular * (ndh**vol%shininess)
                  else
                     spec_f = 0.0_R4P
                  endif
               endif
               c_s = min(1.0_R4P, c_s * shade_f + spec_f)
            endif
         endif
         if (.not. did_sh .and. (do_vshad .or. use_hg)) then
            if (do_vshad) then
               lit_dir = (1.0_R4P - sh_str) + sh_str * t_l * hg_w
            else
               lit_dir = 0.25_R4P + 0.75_R4P * hg_w
            endif
            c_s = min(1.0_R4P, c_s * lit_dir)
         endif
         one_ma = 1.0_R4P - acc_a
         acc_r = acc_r + one_ma * alpha_s * c_s(1)
         acc_g = acc_g + one_ma * alpha_s * c_s(2)
         acc_b = acc_b + one_ma * alpha_s * c_s(3)
         acc_a = acc_a + one_ma * alpha_s
         if (acc_a >= 0.995_R4P) exit
      endif
      t = t_next
   enddo
   endsubroutine raycast_volume_ray

   subroutine raycast_multivolume_composite(vols, n_vols, cam_pos, cam_right, cam_up, cam_fwd, fov_deg, is_ortho, &
                                            ortho_scale, z_near, w, h, rgb, zbuf, use_gpu, key_light, smap, &
                                            sm_lr, sm_lu, sm_lf, sm_umin, sm_vmin, sm_inv_s, sm_bias)
   !< Simultaneously raycast `n_vols` overlapping 3D volumes (`vols(1:n_vols)`) using additive Beer-Lambert extinction
   !< (`sigma_tot = sum_m sigma_m`) and extinction-weighted color mixing, compositing front-to-back over `(rgb, zbuf)`.
   type(volume_render_item), intent(inout)        :: vols(:)       !< Volume render items (`1:n_vols`).
   integer(I4P),             intent(in)           :: n_vols        !< Number of volume slots.
   real(R8P),                intent(in)           :: cam_pos(3), cam_right(3), cam_up(3), cam_fwd(3)
   real(R8P),                intent(in)           :: fov_deg, ortho_scale, z_near
   logical,                  intent(in)           :: is_ortho
   integer(I4P),             intent(in)           :: w, h
   real(R4P),                intent(inout)        :: rgb(3, w, h)
   real(R4P),                intent(in)           :: zbuf(w, h)
   logical,                  intent(in), optional :: use_gpu
   real(R4P),                intent(in), optional :: key_light(3)
   real(R4P),                intent(in), optional :: smap(:,:)
   real(R4P),                intent(in), optional :: sm_lr(3), sm_lu(3), sm_lf(3)
   real(R4P),                intent(in), optional :: sm_umin, sm_vmin, sm_inv_s, sm_bias

   integer(I4P)              :: act_idx(MAX_VOLUMES), n_act, iv, m, ierr, px, py
   integer(I4P)              :: nx, ny, nz, nbx, nby, nbz, tlx, tly, tlz, ca1, ca2, do_jit_i
   integer(I8P)              :: tot_u8, tot_v32, tot_brk, tot_bow, tot_tl, ncell, nbcell, ntlcell
   integer(I1P), allocatable :: u8_h(:), bow_h(:)
   real(R4P),    allocatable :: v32_h(:), tl_h(:)
   integer(I4P), allocatable :: brk_h(:), dims_h(:,:), bdims_h(:,:), tldims_h(:,:), vflags_h(:,:)
   integer(I8P), allocatable :: off_u8_h(:), off_v32_h(:), off_brk_h(:), off_bow_h(:), off_tl_h(:)
   real(R4P),    allocatable :: vlo_h(:,:), vhi_h(:,:), inv_sp_h(:,:), bsw_h(:,:), vparams_h(:,:)
   real(R4P),    allocatable :: lut_rgb_h(:,:,:), lut_sig_h(:,:)
   integer(I1P), pointer     :: u8_d(:), bow_d(:)
   real(R4P),    pointer     :: v32_d(:), tl_d(:), vlo_d(:,:), vhi_d(:,:), inv_sp_d(:,:), bsw_d(:,:), vparams_d(:,:)
   real(R4P),    pointer     :: lut_rgb_d(:,:,:), lut_sig_d(:,:), rgb_d(:,:,:), zbuf_d(:,:)
   integer(I4P), pointer     :: brk_d(:), dims_d(:,:), bdims_d(:,:), tldims_d(:,:), vflags_d(:,:)
   integer(I8P), pointer     :: off_u8_d(:), off_v32_d(:), off_brk_d(:), off_bow_d(:), off_tl_d(:)
   real(R4P)                 :: cpos(3), cr(3), cu(3), cf(3), lkey_w(3), ulo(3), uhi(3)
   real(R4P)                 :: inv_fy, inv_so, hw, hh, zn, step_w, cam_az(2), r_uv, cos_cut
   real(R4P)                 :: sx, sy, ro(3), rd(3), cos_th, t_op, acc_r, acc_g, acc_b, acc_a, one_ma
   logical                   :: run_gpu, any_jit

   n_act = 0_I4P
   do iv = 1_I4P, min(n_vols, size(vols))
      if (vols(iv)%active .and. vols(iv)%tf%min_visible_u8 <= 255_I4P) then
         if (n_act < MAX_VOLUMES) then
            n_act = n_act + 1_I4P
            act_idx(n_act) = iv
         endif
      endif
   enddo
   if (n_act == 0_I4P) return
   if (n_act == 1_I4P) then
      call raycast_volume_composite(vols(act_idx(1)), cam_pos, cam_right, cam_up, cam_fwd, fov_deg, is_ortho, &
                                    ortho_scale, z_near, w, h, rgb, zbuf, use_gpu=use_gpu, key_light=key_light, &
                                    smap=smap, sm_lr=sm_lr, sm_lu=sm_lu, sm_lf=sm_lf, sm_umin=sm_umin, &
                                    sm_vmin=sm_vmin, sm_inv_s=sm_inv_s, sm_bias=sm_bias)
      return
   endif

   cpos = real(cam_pos, R4P)
   cr = real(cam_right, R4P) ; cu = real(cam_up, R4P) ; cf = real(cam_fwd, R4P)
   zn = real(z_near, R4P)
   hw = 0.5_R4P * real(w, R4P) ; hh = 0.5_R4P * real(h, R4P)
   inv_fy = real(tan(0.5_R8P * min(max(fov_deg, 1.0_R8P), 170.0_R8P) * PI_R8 / 180.0_R8P) / (0.5_R8P * real(h, R8P)), R4P)
   inv_so = real(max(ortho_scale, 1.0e-12_R8P) / (0.5_R8P * real(h, R8P)), R4P)
   if (present(key_light)) then
      lkey_w = key_light / max(sqrt(sum(key_light * key_light)), 1.0e-20_R4P)
   else
      lkey_w = 0.42_R4P * cr + 0.55_R4P * cu - 0.72_R4P * cf
      lkey_w = lkey_w / max(sqrt(sum(lkey_w * lkey_w)), 1.0e-20_R4P)
   endif

   run_gpu = gpu_is_available()
   if (present(use_gpu)) run_gpu = run_gpu .and. use_gpu

   do m = 1_I4P, n_act
      iv = act_idx(m)
      if (vols(iv)%vol_shadows) then
         call vols(iv)%compute_light_transmittance(lkey_w, smap=smap, sm_lr=sm_lr, sm_lu=sm_lu, sm_lf=sm_lf, &
                                                   sm_umin=sm_umin, sm_vmin=sm_vmin, sm_inv_s=sm_inv_s, sm_bias=sm_bias, &
                                                   use_gpu=run_gpu, sync_host=.true.)
      endif
   enddo
   do m = 1_I4P, n_act
      if (vols(act_idx(m))%amr_level > 0_I4P .or. vols(act_idx(m))%clip_active .or. &
          vols(act_idx(m))%grad_opacity > 1.0e-5_R4P) run_gpu = .false.
   enddo

   if (run_gpu) then
      call gpu_init()
      ulo = huge(1.0_R4P) ; uhi = -huge(1.0_R4P)
      step_w = huge(1.0_R4P) ; any_jit = .false.
      tot_u8 = 0_I8P ; tot_v32 = 0_I8P ; tot_brk = 0_I8P ; tot_bow = 0_I8P ; tot_tl = 0_I8P

      allocate(off_u8_h(n_act), off_v32_h(n_act), off_brk_h(n_act), off_bow_h(n_act), off_tl_h(n_act))
      allocate(dims_h(3, n_act), bdims_h(3, n_act), tldims_h(3, n_act), vflags_h(8, n_act))
      allocate(vlo_h(3, n_act), vhi_h(3, n_act), inv_sp_h(3, n_act), bsw_h(3, n_act), vparams_h(11, n_act))
      allocate(lut_rgb_h(3, 256, n_act), lut_sig_h(256, n_act))

      do m = 1_I4P, n_act
         iv = act_idx(m)
         ulo = min(ulo, vols(iv)%lo) ; uhi = max(uhi, vols(iv)%hi)
         step_w = min(step_w, vols(iv)%sample_step * minval(vols(iv)%spacing))
         any_jit = any_jit .or. vols(iv)%jitter
         nx = vols(iv)%nx ; ny = vols(iv)%ny ; nz = vols(iv)%nz
         nbx = vols(iv)%nbx ; nby = vols(iv)%nby ; nbz = vols(iv)%nbz
         ncell = int(nx, I8P) * int(ny, I8P) * int(nz, I8P)
         nbcell = int(nbx, I8P) * int(nby, I8P) * int(nbz, I8P)
         dims_h(:, m) = [nx, ny, nz]
         bdims_h(:, m) = [nbx, nby, nbz]
         vlo_h(:, m) = vols(iv)%lo
         vhi_h(:, m) = vols(iv)%hi
         inv_sp_h(:, m) = vols(iv)%inv_sp
         bsw_h(:, m) = real(BRICK_SIZE, R4P) * vols(iv)%spacing
         off_brk_h(m) = tot_brk ; tot_brk = tot_brk + nbcell
         if (vols(iv)%use_fp32) then
            off_v32_h(m) = tot_v32 ; tot_v32 = tot_v32 + ncell
            off_u8_h(m) = 0_I8P
         else
            off_u8_h(m) = tot_u8 ; tot_u8 = tot_u8 + ncell
            off_v32_h(m) = 0_I8P
         endif
         if (vols(iv)%cutaway .and. vols(iv)%cutaway_angle > 0.0_R4P .and. &
             vols(iv)%cutaway_bow_only .and. vols(iv)%has_bow) then
            off_bow_h(m) = tot_bow ; tot_bow = tot_bow + ncell
         else
            off_bow_h(m) = 0_I8P
         endif
         if (vols(iv)%vol_shadows .and. allocated(vols(iv)%t_light)) then
            tlx = vols(iv)%tlx ; tly = vols(iv)%tly ; tlz = vols(iv)%tlz
            tldims_h(:, m) = [tlx, tly, tlz]
            ntlcell = int(tlx, I8P) * int(tly, I8P) * int(tlz, I8P)
            off_tl_h(m) = tot_tl ; tot_tl = tot_tl + ntlcell
         else
            tldims_h(:, m) = [1_I4P, 1_I4P, 1_I4P]
            off_tl_h(m) = 0_I8P
         endif
         select case (vols(iv)%cutaway_axis)
         case (1_I4P) ; ca1 = 2_I4P ; ca2 = 3_I4P
         case (2_I4P) ; ca1 = 1_I4P ; ca2 = 3_I4P
         case default ; ca1 = 1_I4P ; ca2 = 2_I4P
         endselect
         cam_az = [cpos(ca1), cpos(ca2)]
         r_uv = sqrt(cam_az(1) * cam_az(1) + cam_az(2) * cam_az(2))
         if (r_uv > 1.0e-12_R4P) then ; cam_az = cam_az / r_uv ; else ; cam_az = [1.0_R4P, 0.0_R4P] ; endif
         cos_cut = real(cos(0.5_R8P * real(vols(iv)%cutaway_angle, R8P) * PI_R8 / 180.0_R8P), R4P)
         vflags_h(1, m) = merge(1_I4P, 0_I4P, vols(iv)%use_fp32)
         vflags_h(2, m) = vols(iv)%tf%min_visible_u8
         vflags_h(3, m) = merge(1_I4P, 0_I4P, vols(iv)%shade)
         vflags_h(4, m) = merge(1_I4P, 0_I4P, vols(iv)%cutaway .and. vols(iv)%cutaway_angle > 0.0_R4P)
         vflags_h(5, m) = merge(1_I4P, 0_I4P, vols(iv)%cutaway_bow_only .and. vols(iv)%has_bow)
         vflags_h(6, m) = ca1
         vflags_h(7, m) = ca2
         vflags_h(8, m) = merge(1_I4P, 0_I4P, vols(iv)%vol_shadows .and. allocated(vols(iv)%t_light))
         vparams_h(1, m) = vols(iv)%v_min
         vparams_h(2, m) = vols(iv)%v_inv_span
         vparams_h(3, m) = vols(iv)%ambient
         vparams_h(4, m) = vols(iv)%diffuse
         vparams_h(5, m) = vols(iv)%specular
         vparams_h(6, m) = vols(iv)%shininess
         vparams_h(7, m) = cos_cut
         vparams_h(8, m) = cam_az(1)
         vparams_h(9, m) = cam_az(2)
         vparams_h(10, m) = vols(iv)%vol_shadow_strength
         vparams_h(11, m) = vols(iv)%scattering_g
         lut_rgb_h(:, 1:256, m) = vols(iv)%tf%lut_rgb(:, 0:255)
         lut_sig_h(1:256, m) = vols(iv)%tf%lut_sigma(0:255)
      enddo

      allocate(u8_h(max(tot_u8, 1_I8P)), v32_h(max(tot_v32, 1_I8P)), &
               brk_h(max(tot_brk, 1_I8P)), bow_h(max(tot_bow, 1_I8P)), tl_h(max(tot_tl, 1_I8P)))
      u8_h = 0_I1P ; v32_h = 0.0_R4P ; brk_h = 0_I4P ; bow_h = 0_I1P ; tl_h = 1.0_R4P
      do m = 1_I4P, n_act
         iv = act_idx(m)
         ncell = int(vols(iv)%nx, I8P) * int(vols(iv)%ny, I8P) * int(vols(iv)%nz, I8P)
         nbcell = int(vols(iv)%nbx, I8P) * int(vols(iv)%nby, I8P) * int(vols(iv)%nbz, I8P)
         brk_h(off_brk_h(m) + 1_I8P : off_brk_h(m) + nbcell) = reshape(vols(iv)%brick_max, [nbcell])
         if (vols(iv)%use_fp32) then
            v32_h(off_v32_h(m) + 1_I8P : off_v32_h(m) + ncell) = reshape(vols(iv)%v32, [ncell])
         else
            u8_h(off_u8_h(m) + 1_I8P : off_u8_h(m) + ncell) = reshape(vols(iv)%u8, [ncell])
         endif
         if (vflags_h(4, m) /= 0_I4P .and. vflags_h(5, m) /= 0_I4P) then
            bow_h(off_bow_h(m) + 1_I8P : off_bow_h(m) + ncell) = &
               merge(1_I1P, 0_I1P, reshape(vols(iv)%bow_band, [ncell]))
         endif
         if (vflags_h(8, m) /= 0_I4P) then
            ntlcell = int(vols(iv)%tlx, I8P) * int(vols(iv)%tly, I8P) * int(vols(iv)%tlz, I8P)
            tl_h(off_tl_h(m) + 1_I8P : off_tl_h(m) + ntlcell) = reshape(vols(iv)%t_light, [ntlcell])
         endif
      enddo

      call dev_alloc(fptr_dev=u8_d,      ubounds=[size(u8_h)],      ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=v32_d,     ubounds=[size(v32_h)],     ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=brk_d,     ubounds=[size(brk_h)],     ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=bow_d,     ubounds=[size(bow_h)],     ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=tl_d,      ubounds=[size(tl_h)],      ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=off_u8_d,  ubounds=[n_act],           ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=off_v32_d, ubounds=[n_act],           ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=off_brk_d, ubounds=[n_act],           ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=off_bow_d, ubounds=[n_act],           ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=off_tl_d,  ubounds=[n_act],           ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=dims_d,    ubounds=[3, n_act],        ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=bdims_d,   ubounds=[3, n_act],        ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=tldims_d,  ubounds=[3, n_act],        ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=vflags_d,  ubounds=[8, n_act],        ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=vlo_d,     ubounds=[3, n_act],        ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=vhi_d,     ubounds=[3, n_act],        ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=inv_sp_d,  ubounds=[3, n_act],        ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=bsw_d,     ubounds=[3, n_act],        ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=vparams_d, ubounds=[11, n_act],       ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=lut_rgb_d, ubounds=[3, 256, n_act],   ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=lut_sig_d, ubounds=[256, n_act],      ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=rgb_d,     ubounds=[3, w, h],         ierr=ierr, dev_id=mydev)
      call dev_alloc(fptr_dev=zbuf_d,    ubounds=[w, h],            ierr=ierr, dev_id=mydev)

      call dev_memcpy_to_device(dst=u8_d,      src=u8_h)
      call dev_memcpy_to_device(dst=v32_d,     src=v32_h)
      call dev_memcpy_to_device(dst=brk_d,     src=brk_h)
      call dev_memcpy_to_device(dst=bow_d,     src=bow_h)
      call dev_memcpy_to_device(dst=tl_d,      src=tl_h)
      call dev_memcpy_to_device(dst=off_u8_d,  src=off_u8_h)
      call dev_memcpy_to_device(dst=off_v32_d, src=off_v32_h)
      call dev_memcpy_to_device(dst=off_brk_d, src=off_brk_h)
      call dev_memcpy_to_device(dst=off_bow_d, src=off_bow_h)
      call dev_memcpy_to_device(dst=off_tl_d,  src=off_tl_h)
      call dev_memcpy_to_device(dst=dims_d,    src=dims_h)
      call dev_memcpy_to_device(dst=bdims_d,   src=bdims_h)
      call dev_memcpy_to_device(dst=tldims_d,  src=tldims_h)
      call dev_memcpy_to_device(dst=vflags_d,  src=vflags_h)
      call dev_memcpy_to_device(dst=vlo_d,     src=vlo_h)
      call dev_memcpy_to_device(dst=vhi_d,     src=vhi_h)
      call dev_memcpy_to_device(dst=inv_sp_d,  src=inv_sp_h)
      call dev_memcpy_to_device(dst=bsw_d,     src=bsw_h)
      call dev_memcpy_to_device(dst=vparams_d, src=vparams_h)
      call dev_memcpy_to_device(dst=lut_rgb_d, src=lut_rgb_h)
      call dev_memcpy_to_device(dst=lut_sig_d, src=lut_sig_h)
      call dev_memcpy_to_device(dst=rgb_d,     src=rgb)
      call dev_memcpy_to_device(dst=zbuf_d,    src=zbuf)

      do_jit_i = merge(1_I4P, 0_I4P, any_jit)
      call raycast_multivolume_composite_dev(n_act, size(u8_h, kind=I4P), size(v32_h, kind=I4P), &
                                             size(brk_h, kind=I4P), size(bow_h, kind=I4P), size(tl_h, kind=I4P), w, h, &
                                             u8_d, v32_d, brk_d, bow_d, tl_d, &
                                             off_u8_d, off_v32_d, off_brk_d, off_bow_d, off_tl_d, &
                                             dims_d, bdims_d, tldims_d, vflags_d, vlo_d, vhi_d, inv_sp_d, bsw_d, vparams_d, &
                                             lut_rgb_d, lut_sig_d, rgb_d, zbuf_d, &
                                             ulo(1), ulo(2), ulo(3), uhi(1), uhi(2), uhi(3), step_w, do_jit_i, &
                                             cpos(1), cpos(2), cpos(3), cr(1), cr(2), cr(3), &
                                             cu(1), cu(2), cu(3), cf(1), cf(2), cf(3), &
                                             zn, hw, hh, inv_fy, inv_so, merge(1_I4P, 0_I4P, is_ortho), &
                                             lkey_w(1), lkey_w(2), lkey_w(3))
      call gpu_sync()
      call dev_memcpy_from_device(dst=rgb, src=rgb_d)

      call dev_free(u8_d,      mydev)
      call dev_free(v32_d,     mydev)
      call dev_free(brk_d,     mydev)
      call dev_free(bow_d,     mydev)
      call dev_free(tl_d,      mydev)
      call dev_free(off_u8_d,  mydev)
      call dev_free(off_v32_d, mydev)
      call dev_free(off_brk_d, mydev)
      call dev_free(off_bow_d, mydev)
      call dev_free(off_tl_d,  mydev)
      call dev_free(dims_d,    mydev)
      call dev_free(bdims_d,   mydev)
      call dev_free(tldims_d,  mydev)
      call dev_free(vflags_d,  mydev)
      call dev_free(vlo_d,     mydev)
      call dev_free(vhi_d,     mydev)
      call dev_free(inv_sp_d,  mydev)
      call dev_free(bsw_d,     mydev)
      call dev_free(vparams_d, mydev)
      call dev_free(lut_rgb_d, mydev)
      call dev_free(lut_sig_d, mydev)
      call dev_free(rgb_d,     mydev)
      call dev_free(zbuf_d,    mydev)
      return
   endif

   !$omp parallel do default(none) &
   !$omp shared(w, h, vols, n_vols, cpos, cr, cu, cf, zn, hw, hh, inv_fy, inv_so, is_ortho, lkey_w, rgb, zbuf) &
   !$omp private(px, py, sx, sy, ro, rd, cos_th, t_op, acc_r, acc_g, acc_b, acc_a, one_ma) &
   !$omp schedule(dynamic, 1)
   do py = 1_I4P, h
      sy = hh - (real(py, R4P) - 0.5_R4P)
      do px = 1_I4P, w
         sx = (real(px, R4P) - 0.5_R4P) - hw
         if (is_ortho) then
            ro = cpos + (sx * inv_so) * cr + (sy * inv_so) * cu
            rd = cf ; cos_th = 1.0_R4P
         else
            ro = cpos
            rd = (sx * inv_fy) * cr + (sy * inv_fy) * cu + cf
            cos_th = 1.0_R4P / sqrt(rd(1) * rd(1) + rd(2) * rd(2) + rd(3) * rd(3))
            rd = rd * cos_th
         endif
         if (zbuf(px, py) < Z_INF * 0.5_R4P) then
            t_op = zbuf(px, py) / cos_th
         else
            t_op = Z_INF
         endif
         acc_r = 0.0_R4P ; acc_g = 0.0_R4P ; acc_b = 0.0_R4P ; acc_a = 0.0_R4P
         call raycast_multivolume_ray(vols, n_vols, ro, rd, px, py, zn, t_op, lkey_w, cpos, acc_r, acc_g, acc_b, acc_a)
         if (acc_a > 0.0_R4P) then
            one_ma = 1.0_R4P - acc_a
            rgb(1, px, py) = min(1.0_R4P, max(0.0_R4P, acc_r + one_ma * rgb(1, px, py)))
            rgb(2, px, py) = min(1.0_R4P, max(0.0_R4P, acc_g + one_ma * rgb(2, px, py)))
            rgb(3, px, py) = min(1.0_R4P, max(0.0_R4P, acc_b + one_ma * rgb(3, px, py)))
         endif
      enddo
   enddo
   !$omp end parallel do
   endsubroutine raycast_multivolume_composite

   subroutine raycast_multivolume_ray(vols, n_vols, ro, rd, px, py, t_from, t_to, lkey_w, cpos, &
                                      acc_r, acc_g, acc_b, acc_a, exclude_lo, exclude_hi)
   !< Integrate `n_vols` simultaneous volumes along a single ray over `[t_from, t_to]` with additive Beer-Lambert
   !< extinction (`sigma_tot = sum_m sigma_m`), extinction-weighted color mixing, and optional AMR coarse-masking.
   type(volume_render_item), intent(in)           :: vols(:)
   integer(I4P),             intent(in)           :: n_vols
   real(R4P),                intent(in)           :: ro(3), rd(3), t_from, t_to, lkey_w(3), cpos(3)
   integer(I4P),             intent(in)           :: px, py
   real(R4P),                intent(inout)        :: acc_r, acc_g, acc_b, acc_a
   real(R4P),                intent(in), optional :: exclude_lo(:,:), exclude_hi(:,:)

   integer(I4P) :: act_idx(MAX_VOLUMES), ca1_a(MAX_VOLUMES), ca2_a(MAX_VOLUMES), n_act, iv, m, m2, jv, n_excl, ie
   real(R4P)    :: cam_az_a(2, MAX_VOLUMES), cos_cut_a(MAX_VOLUMES), bsw_a(3, MAX_VOLUMES)
   real(R4P)    :: ulo(3), uhi(3), inv_rd(3), step_w, r_uv, jit_f
   real(R4P)    :: t0x, t1x, t0y, t1y, t0z, t1z, tmin, tmax, t_st, t_ed, t, t_next, dt, t_skip_min, t_skip_m
   real(R4P)    :: p(3), fx, fy, fz, tx, ty, tz, blo_w(3), bhi_w(3), b_ex_x, b_ex_y, b_ex_z
   real(R4P)    :: vm0x, vm1x, vm0y, vm1y, vm0z, vm1z, tm_in, tm_out
   real(R4P)    :: s000, s100, s010, s110, s001, s101, s011, s111, sval, u_lut, tf_w, sig, alpha_s
   real(R4P)    :: sig_tot, cr_tot, cg_tot, cb_tot, inv_sig, c_s(3), gx, gy, gz, g2, inv_g
   real(R4P)    :: ndl, hvec(3), ndh, shade_f, spec_f, u_c, v_c, one_ma
   integer(I4P) :: nx, ny, nz, nbx, nby, nbz, min_vis, nsteps, st, bx, by, bz
   integer(I4P) :: i0, j0, k0, i1, j1, k1, lut_i, lut_i1, ic, jc, kc, im, ip, jm, jp, km, kp, hval
   integer(I8P) :: h64
   logical      :: any_jit, any_active, is_fp32, do_cut, cut_bow, do_vshad, use_hg, did_sh, masked, do_gmod, has_grad
   real(R4P)    :: t_l, sh_str, sg_m, cos_sc, denom_hg, hg_w, lit_vis, lit_dir, cl_d0, cl_dn, gm_w, gm_inv, g_mod

   if (acc_a >= 0.995_R4P .or. t_to <= t_from + 1.0e-6_R4P) return
   n_excl = 0_I4P
   if (present(exclude_lo) .and. present(exclude_hi)) then
      n_excl = min(size(exclude_lo, 2, kind=I4P), size(exclude_hi, 2, kind=I4P))
   endif

   n_act = 0_I4P
   ulo = huge(1.0_R4P) ; uhi = -huge(1.0_R4P)
   step_w = huge(1.0_R4P) ; any_jit = .false.
   do iv = 1_I4P, min(n_vols, size(vols))
      if (vols(iv)%active .and. vols(iv)%tf%min_visible_u8 <= 255_I4P) then
         if (n_act < MAX_VOLUMES) then
            n_act = n_act + 1_I4P
            act_idx(n_act) = iv
            ulo = min(ulo, vols(iv)%lo) ; uhi = max(uhi, vols(iv)%hi)
            step_w = min(step_w, vols(iv)%sample_step * minval(vols(iv)%spacing))
            any_jit = any_jit .or. vols(iv)%jitter
            bsw_a(:, n_act) = real(BRICK_SIZE, R4P) * vols(iv)%spacing
            select case (vols(iv)%cutaway_axis)
            case (1_I4P) ; ca1_a(n_act) = 2_I4P ; ca2_a(n_act) = 3_I4P
            case (2_I4P) ; ca1_a(n_act) = 1_I4P ; ca2_a(n_act) = 3_I4P
            case default ; ca1_a(n_act) = 1_I4P ; ca2_a(n_act) = 2_I4P
            endselect
            cam_az_a(:, n_act) = [cpos(ca1_a(n_act)), cpos(ca2_a(n_act))]
            r_uv = sqrt(cam_az_a(1, n_act)**2 + cam_az_a(2, n_act)**2)
            if (r_uv > 1.0e-12_R4P) then
               cam_az_a(:, n_act) = cam_az_a(:, n_act) / r_uv
            else
               cam_az_a(:, n_act) = [1.0_R4P, 0.0_R4P]
            endif
            cos_cut_a(n_act) = real(cos(0.5_R8P * real(vols(iv)%cutaway_angle, R8P) * PI_R8 / 180.0_R8P), R4P)
         endif
      endif
   enddo
   if (n_act == 0_I4P) return
   if (n_act == 1_I4P) then
      call raycast_volume_ray(vols(act_idx(1)), ro, rd, px, py, t_from, t_to, lkey_w, cam_az_a(:, 1), &
                              cos_cut_a(1), ca1_a(1), ca2_a(1), acc_r, acc_g, acc_b, acc_a)
      return
   endif

   if (abs(rd(1)) > 1.0e-12_R4P) then
      inv_rd(1) = 1.0_R4P / rd(1) ; t0x = (ulo(1) - ro(1)) * inv_rd(1) ; t1x = (uhi(1) - ro(1)) * inv_rd(1)
   else
      inv_rd(1) = 0.0_R4P ; if (ro(1) < ulo(1) .or. ro(1) > uhi(1)) return ; t0x = -Z_INF ; t1x = Z_INF
   endif
   if (abs(rd(2)) > 1.0e-12_R4P) then
      inv_rd(2) = 1.0_R4P / rd(2) ; t0y = (ulo(2) - ro(2)) * inv_rd(2) ; t1y = (uhi(2) - ro(2)) * inv_rd(2)
   else
      inv_rd(2) = 0.0_R4P ; if (ro(2) < ulo(2) .or. ro(2) > uhi(2)) return ; t0y = -Z_INF ; t1y = Z_INF
   endif
   if (abs(rd(3)) > 1.0e-12_R4P) then
      inv_rd(3) = 1.0_R4P / rd(3) ; t0z = (ulo(3) - ro(3)) * inv_rd(3) ; t1z = (uhi(3) - ro(3)) * inv_rd(3)
   else
      inv_rd(3) = 0.0_R4P ; if (ro(3) < ulo(3) .or. ro(3) > uhi(3)) return ; t0z = -Z_INF ; t1z = Z_INF
   endif
   tmin = max(min(t0x, t1x), max(min(t0y, t1y), min(t0z, t1z)))
   tmax = min(max(t0x, t1x), min(max(t0y, t1y), max(t0z, t1z)))
   t_st = max(tmin, t_from)
   t_ed = min(tmax, t_to)
   if (vols(act_idx(1))%clip_active) then
      cl_d0 = (ro(1) - vols(act_idx(1))%clip_origin(1)) * vols(act_idx(1))%clip_normal(1) + &
              (ro(2) - vols(act_idx(1))%clip_origin(2)) * vols(act_idx(1))%clip_normal(2) + &
              (ro(3) - vols(act_idx(1))%clip_origin(3)) * vols(act_idx(1))%clip_normal(3)
      cl_dn = rd(1) * vols(act_idx(1))%clip_normal(1) + rd(2) * vols(act_idx(1))%clip_normal(2) + &
              rd(3) * vols(act_idx(1))%clip_normal(3)
      if (abs(cl_dn) <= 1.0e-12_R4P) then
         if (cl_d0 < 0.0_R4P) return
      elseif (cl_dn > 0.0_R4P) then
         t_st = max(t_st, -cl_d0 / cl_dn)
      else
         t_ed = min(t_ed, -cl_d0 / cl_dn)
      endif
   endif
   if (t_ed <= t_st + 1.0e-6_R4P) return

   if (any_jit) then
      h64 = ieor(int(px, I8P) * 73856093_I8P, int(py, I8P) * 19349663_I8P)
      h64 = ieor(h64, ishft(h64, -13_I4P))
      h64 = mod(abs(h64) * 2654435761_I8P, 2147483647_I8P)
      hval = int(iand(ieor(h64, ishft(h64, -11_I4P)), 65535_I8P), I4P)
      jit_f = (real(hval, R4P) + 0.5_R4P) / 65536.0_R4P
   else
      jit_f = 0.5_R4P
   endif

   t = t_st
   nsteps = int((t_ed - t_st) / step_w, I4P) + 4_I4P
   st = 0_I4P
   do while (t < t_ed .and. st < nsteps)
      st = st + 1_I4P
      if (st == 1_I4P) then ; t_next = min(t + jit_f * step_w, t_ed) ; else ; t_next = min(t + step_w, t_ed) ; endif
      dt = t_next - t
      if (dt <= 1.0e-7_R4P) exit

      p = ro + (t + 0.5_R4P * dt) * rd
      sig_tot = 0.0_R4P ; cr_tot = 0.0_R4P ; cg_tot = 0.0_R4P ; cb_tot = 0.0_R4P
      any_active = .false.
      t_skip_min = Z_INF

      do m = 1_I4P, n_act
         iv = act_idx(m)
         if (p(1) < vols(iv)%lo(1) .or. p(1) > vols(iv)%hi(1) .or. &
             p(2) < vols(iv)%lo(2) .or. p(2) > vols(iv)%hi(2) .or. &
             p(3) < vols(iv)%lo(3) .or. p(3) > vols(iv)%hi(3)) then
            if (abs(rd(1)) > 1.0e-12_R4P) then
               vm0x = (vols(iv)%lo(1) - ro(1)) * inv_rd(1) ; vm1x = (vols(iv)%hi(1) - ro(1)) * inv_rd(1)
            elseif (ro(1) < vols(iv)%lo(1) .or. ro(1) > vols(iv)%hi(1)) then
               cycle
            else
               vm0x = -Z_INF ; vm1x = Z_INF
            endif
            if (abs(rd(2)) > 1.0e-12_R4P) then
               vm0y = (vols(iv)%lo(2) - ro(2)) * inv_rd(2) ; vm1y = (vols(iv)%hi(2) - ro(2)) * inv_rd(2)
            elseif (ro(2) < vols(iv)%lo(2) .or. ro(2) > vols(iv)%hi(2)) then
               cycle
            else
               vm0y = -Z_INF ; vm1y = Z_INF
            endif
            if (abs(rd(3)) > 1.0e-12_R4P) then
               vm0z = (vols(iv)%lo(3) - ro(3)) * inv_rd(3) ; vm1z = (vols(iv)%hi(3) - ro(3)) * inv_rd(3)
            elseif (ro(3) < vols(iv)%lo(3) .or. ro(3) > vols(iv)%hi(3)) then
               cycle
            else
               vm0z = -Z_INF ; vm1z = Z_INF
            endif
            tm_in  = max(min(vm0x, vm1x), max(min(vm0y, vm1y), min(vm0z, vm1z)))
            tm_out = min(max(vm0x, vm1x), min(max(vm0y, vm1y), max(vm0z, vm1z)))
            if (tm_out > tm_in .and. tm_in > t) t_skip_min = min(t_skip_min, tm_in)
            cycle
         endif

         masked = .false.
         do ie = 1_I4P, n_excl
            if (p(1) >= exclude_lo(1, ie) .and. p(1) <= exclude_hi(1, ie) .and. &
                p(2) >= exclude_lo(2, ie) .and. p(2) <= exclude_hi(2, ie) .and. &
                p(3) >= exclude_lo(3, ie) .and. p(3) <= exclude_hi(3, ie)) then
               masked = .true. ; exit
            endif
         enddo
         if (.not. masked) then
            do m2 = 1_I4P, n_act
               jv = act_idx(m2)
               if (vols(jv)%amr_level > vols(iv)%amr_level) then
                  if (p(1) >= vols(jv)%lo(1) .and. p(1) <= vols(jv)%hi(1) .and. &
                      p(2) >= vols(jv)%lo(2) .and. p(2) <= vols(jv)%hi(2) .and. &
                      p(3) >= vols(jv)%lo(3) .and. p(3) <= vols(jv)%hi(3)) then
                     masked = .true. ; exit
                  endif
               endif
            enddo
         endif
         if (masked) cycle

         fx = (p(1) - vols(iv)%lo(1)) * vols(iv)%inv_sp(1)
         fy = (p(2) - vols(iv)%lo(2)) * vols(iv)%inv_sp(2)
         fz = (p(3) - vols(iv)%lo(3)) * vols(iv)%inv_sp(3)
         nbx = vols(iv)%nbx ; nby = vols(iv)%nby ; nbz = vols(iv)%nbz
         bx = min(max(int(floor(fx), I4P) / BRICK_SIZE + 1_I4P, 1_I4P), nbx)
         by = min(max(int(floor(fy), I4P) / BRICK_SIZE + 1_I4P, 1_I4P), nby)
         bz = min(max(int(floor(fz), I4P) / BRICK_SIZE + 1_I4P, 1_I4P), nbz)
         min_vis = vols(iv)%tf%min_visible_u8
         if (vols(iv)%brick_max(bx, by, bz) < min_vis) then
            blo_w(1) = vols(iv)%lo(1) + real(bx - 1_I4P, R4P) * bsw_a(1, m)
            blo_w(2) = vols(iv)%lo(2) + real(by - 1_I4P, R4P) * bsw_a(2, m)
            blo_w(3) = vols(iv)%lo(3) + real(bz - 1_I4P, R4P) * bsw_a(3, m)
            bhi_w = blo_w + bsw_a(:, m)
            b_ex_x = merge((bhi_w(1) - ro(1)) * inv_rd(1), (blo_w(1) - ro(1)) * inv_rd(1), rd(1) >= 0.0_R4P)
            b_ex_y = merge((bhi_w(2) - ro(2)) * inv_rd(2), (blo_w(2) - ro(2)) * inv_rd(2), rd(2) >= 0.0_R4P)
            b_ex_z = merge((bhi_w(3) - ro(3)) * inv_rd(3), (blo_w(3) - ro(3)) * inv_rd(3), rd(3) >= 0.0_R4P)
            if (abs(rd(1)) <= 1.0e-12_R4P) b_ex_x = Z_INF
            if (abs(rd(2)) <= 1.0e-12_R4P) b_ex_y = Z_INF
            if (abs(rd(3)) <= 1.0e-12_R4P) b_ex_z = Z_INF
            t_skip_m = min(b_ex_x, min(b_ex_y, b_ex_z))
            t_skip_min = min(t_skip_min, t_skip_m)
            cycle
         endif

         any_active = .true.
         nx = vols(iv)%nx ; ny = vols(iv)%ny ; nz = vols(iv)%nz
         do_cut = vols(iv)%cutaway .and. vols(iv)%cutaway_angle > 0.0_R4P
         cut_bow = vols(iv)%cutaway_bow_only .and. vols(iv)%has_bow
         if (do_cut) then
            u_c = p(ca1_a(m)) ; v_c = p(ca2_a(m))
            r_uv = sqrt(u_c * u_c + v_c * v_c)
            if (r_uv > 1.0e-6_R4P .and. (u_c * cam_az_a(1, m) + v_c * cam_az_a(2, m)) > r_uv * cos_cut_a(m)) then
               if (.not. cut_bow) then
                  cycle
               else
                  ic = min(max(int(floor(fx), I4P) + 1_I4P, 1_I4P), nx)
                  jc = min(max(int(floor(fy), I4P) + 1_I4P, 1_I4P), ny)
                  kc = min(max(int(floor(fz), I4P) + 1_I4P, 1_I4P), nz)
                  if (vols(iv)%bow_band(ic, jc, kc)) cycle
               endif
            endif
         endif

         fx = fx + 0.5_R4P ; fy = fy + 0.5_R4P ; fz = fz + 0.5_R4P
         i0 = min(max(int(floor(fx), I4P), 1_I4P), nx) ; i1 = min(i0 + 1_I4P, nx)
         tx = min(max(fx - real(i0, R4P), 0.0_R4P), 1.0_R4P)
         j0 = min(max(int(floor(fy), I4P), 1_I4P), ny) ; j1 = min(j0 + 1_I4P, ny)
         ty = min(max(fy - real(j0, R4P), 0.0_R4P), 1.0_R4P)
         k0 = min(max(int(floor(fz), I4P), 1_I4P), nz) ; k1 = min(k0 + 1_I4P, nz)
         tz = min(max(fz - real(k0, R4P), 0.0_R4P), 1.0_R4P)

         is_fp32 = vols(iv)%use_fp32
         if (is_fp32) then
            s000 = vols(iv)%v32(i0, j0, k0) ; s100 = vols(iv)%v32(i1, j0, k0)
            s010 = vols(iv)%v32(i0, j1, k0) ; s110 = vols(iv)%v32(i1, j1, k0)
            s001 = vols(iv)%v32(i0, j0, k1) ; s101 = vols(iv)%v32(i1, j0, k1)
            s011 = vols(iv)%v32(i0, j1, k1) ; s111 = vols(iv)%v32(i1, j1, k1)
            sval = (1.0_R4P - tz) * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s000 + tx * s100) + &
                                     ty             * ((1.0_R4P - tx) * s010 + tx * s110)) + &
                   tz             * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s001 + tx * s101) + &
                                     ty             * ((1.0_R4P - tx) * s011 + tx * s111))
            u_lut = min(1.0_R4P, max(0.0_R4P, (sval - vols(iv)%v_min) * vols(iv)%v_inv_span)) * 255.0_R4P
            lut_i = min(254_I4P, max(0_I4P, int(floor(u_lut), I4P)))
            lut_i1 = lut_i + 1_I4P
            tf_w = u_lut - real(lut_i, R4P)
            sig = (1.0_R4P - tf_w) * vols(iv)%tf%lut_sigma(lut_i) + tf_w * vols(iv)%tf%lut_sigma(lut_i1)
         else
            s000 = real(iand(int(vols(iv)%u8(i0, j0, k0), I4P), 255_I4P), R4P)
            s100 = real(iand(int(vols(iv)%u8(i1, j0, k0), I4P), 255_I4P), R4P)
            s010 = real(iand(int(vols(iv)%u8(i0, j1, k0), I4P), 255_I4P), R4P)
            s110 = real(iand(int(vols(iv)%u8(i1, j1, k0), I4P), 255_I4P), R4P)
            s001 = real(iand(int(vols(iv)%u8(i0, j0, k1), I4P), 255_I4P), R4P)
            s101 = real(iand(int(vols(iv)%u8(i1, j0, k1), I4P), 255_I4P), R4P)
            s011 = real(iand(int(vols(iv)%u8(i0, j1, k1), I4P), 255_I4P), R4P)
            s111 = real(iand(int(vols(iv)%u8(i1, j1, k1), I4P), 255_I4P), R4P)
            sval = (1.0_R4P - tz) * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s000 + tx * s100) + &
                                     ty             * ((1.0_R4P - tx) * s010 + tx * s110)) + &
                   tz             * ((1.0_R4P - ty) * ((1.0_R4P - tx) * s001 + tx * s101) + &
                                     ty             * ((1.0_R4P - tx) * s011 + tx * s111))
            lut_i = min(255_I4P, max(0_I4P, nint(sval, I4P)))
            lut_i1 = lut_i
            tf_w = 0.0_R4P
            sig = vols(iv)%tf%lut_sigma(lut_i)
         endif

         if (sig > 1.0e-6_R4P) then
            gm_w = vols(iv)%grad_opacity
            do_gmod = (gm_w > 1.0e-5_R4P .and. vols(iv)%grad_scale > 1.0e-20_R4P)
            gm_inv = 1.0_R4P / max(vols(iv)%grad_scale, 1.0e-20_R4P)
            has_grad = .false. ; gx = 0.0_R4P ; gy = 0.0_R4P ; gz = 0.0_R4P ; g2 = 0.0_R4P
            if (do_gmod .or. vols(iv)%shade) then
               if (is_fp32) then
                  gx = ((1.0_R4P - tz) * ((1.0_R4P - ty) * (s100 - s000) + ty * (s110 - s010)) + &
                        tz             * ((1.0_R4P - ty) * (s101 - s001) + ty * (s111 - s011))) * vols(iv)%inv_sp(1)
                  gy = ((1.0_R4P - tz) * ((1.0_R4P - tx) * (s010 - s000) + tx * (s110 - s100)) + &
                        tz             * ((1.0_R4P - tx) * (s011 - s001) + tx * (s111 - s101))) * vols(iv)%inv_sp(2)
                  gz = ((1.0_R4P - ty) * ((1.0_R4P - tx) * (s001 - s000) + tx * (s101 - s100)) + &
                        ty             * ((1.0_R4P - tx) * (s011 - s010) + tx * (s111 - s110))) * vols(iv)%inv_sp(3)
               else
                  ic = min(max(nint(fx, I4P), 1_I4P), nx)
                  jc = min(max(nint(fy, I4P), 1_I4P), ny)
                  kc = min(max(nint(fz, I4P), 1_I4P), nz)
                  im = max(1_I4P, ic - 1_I4P) ; ip = min(nx, ic + 1_I4P)
                  jm = max(1_I4P, jc - 1_I4P) ; jp = min(ny, jc + 1_I4P)
                  km = max(1_I4P, kc - 1_I4P) ; kp = min(nz, kc + 1_I4P)
                  gx = real(iand(int(vols(iv)%u8(ip, jc, kc), I4P), 255_I4P) - &
                            iand(int(vols(iv)%u8(im, jc, kc), I4P), 255_I4P), R4P)
                  gy = real(iand(int(vols(iv)%u8(ic, jp, kc), I4P), 255_I4P) - &
                            iand(int(vols(iv)%u8(ic, jm, kc), I4P), 255_I4P), R4P)
                  gz = real(iand(int(vols(iv)%u8(ic, jc, kp), I4P), 255_I4P) - &
                            iand(int(vols(iv)%u8(ic, jc, km), I4P), 255_I4P), R4P)
               endif
               g2 = gx * gx + gy * gy + gz * gz
               has_grad = .true.
            endif
            if (do_gmod) then
               g_mod = (1.0_R4P - gm_w) + gm_w * min(1.0_R4P, sqrt(g2) * gm_inv)
               sig = sig * g_mod
            endif
         endif

         if (sig > 1.0e-6_R4P) then
            if (is_fp32) then
               c_s = (1.0_R4P - tf_w) * vols(iv)%tf%lut_rgb(:, lut_i) + tf_w * vols(iv)%tf%lut_rgb(:, lut_i1)
            else
               c_s = vols(iv)%tf%lut_rgb(:, lut_i)
            endif
            do_vshad = vols(iv)%vol_shadows .and. allocated(vols(iv)%t_light)
            sh_str = vols(iv)%vol_shadow_strength
            sg_m = vols(iv)%scattering_g
            use_hg = abs(sg_m) > 1.0e-4_R4P
            t_l = 1.0_R4P
            if (do_vshad) t_l = sample_t_light_host(vols(iv)%t_light, vols(iv)%tlx, vols(iv)%tly, vols(iv)%tlz, &
                                                    vols(iv)%lo, vols(iv)%hi, p)
            if (use_hg) then
               cos_sc = min(1.0_R4P, max(-1.0_R4P, rd(1) * lkey_w(1) + rd(2) * lkey_w(2) + rd(3) * lkey_w(3)))
               denom_hg = max(1.0_R4P + sg_m * sg_m - 2.0_R4P * sg_m * cos_sc, 1.0e-5_R4P)
               hg_w = (1.0_R4P - sg_m * sg_m) / (denom_hg * sqrt(denom_hg))
            else
               hg_w = 1.0_R4P
            endif
            did_sh = .false.
            if (vols(iv)%shade .and. has_grad) then
               if ((is_fp32 .and. g2 > 1.0e-12_R4P) .or. (.not. is_fp32 .and. g2 > 1.0_R4P)) then
                  did_sh = .true.
                  inv_g = 1.0_R4P / sqrt(g2)
                  gx = gx * inv_g ; gy = gy * inv_g ; gz = gz * inv_g
                  if (-(gx * rd(1) + gy * rd(2) + gz * rd(3)) < 0.0_R4P) then
                     gx = -gx ; gy = -gy ; gz = -gz
                  endif
                  ndl = max(0.0_R4P, gx * lkey_w(1) + gy * lkey_w(2) + gz * lkey_w(3))
                  hvec = lkey_w - rd
                  hvec = hvec / max(sqrt(hvec(1)*hvec(1) + hvec(2)*hvec(2) + hvec(3)*hvec(3)), 1.0e-20_R4P)
                  ndh = max(0.0_R4P, gx * hvec(1) + gy * hvec(2) + gz * hvec(3))
                  if (do_vshad .or. use_hg) then
                     lit_vis = merge((1.0_R4P - sh_str) + sh_str * t_l, 1.0_R4P, do_vshad)
                     lit_dir = merge((1.0_R4P - sh_str) + sh_str * t_l * hg_w, hg_w, do_vshad)
                     shade_f = vols(iv)%ambient * lit_vis + vols(iv)%diffuse * ndl * lit_dir
                     if (ndl > 0.0_R4P .and. ndh > 1.0e-3_R4P) then
                        spec_f = vols(iv)%specular * (ndh**vols(iv)%shininess) * t_l
                     else
                        spec_f = 0.0_R4P
                     endif
                  else
                     shade_f = vols(iv)%ambient + vols(iv)%diffuse * ndl
                     if (ndl > 0.0_R4P .and. ndh > 1.0e-3_R4P) then
                        spec_f = vols(iv)%specular * (ndh**vols(iv)%shininess)
                     else
                        spec_f = 0.0_R4P
                     endif
                  endif
                  c_s = min(1.0_R4P, c_s * shade_f + spec_f)
               endif
            endif
            if (.not. did_sh .and. (do_vshad .or. use_hg)) then
               if (do_vshad) then
                  lit_dir = (1.0_R4P - sh_str) + sh_str * t_l * hg_w
               else
                  lit_dir = 0.25_R4P + 0.75_R4P * hg_w
               endif
               c_s = min(1.0_R4P, c_s * lit_dir)
            endif
            sig_tot = sig_tot + sig
            cr_tot = cr_tot + sig * c_s(1)
            cg_tot = cg_tot + sig * c_s(2)
            cb_tot = cb_tot + sig * c_s(3)
         endif
      enddo

      if (.not. any_active) then
         if (t_skip_min >= Z_INF * 0.5_R4P) exit
         t = max(t_next, min(t_skip_min + 1.0e-4_R4P * step_w, t_ed))
         cycle
      endif

      if (sig_tot > 1.0e-6_R4P) then
         alpha_s = 1.0_R4P - exp(-sig_tot * dt)
         inv_sig = 1.0_R4P / sig_tot
         one_ma = 1.0_R4P - acc_a
         acc_r = acc_r + one_ma * alpha_s * (cr_tot * inv_sig)
         acc_g = acc_g + one_ma * alpha_s * (cg_tot * inv_sig)
         acc_b = acc_b + one_ma * alpha_s * (cb_tot * inv_sig)
         acc_a = acc_a + one_ma * alpha_s
         if (acc_a >= 0.995_R4P) exit
      endif
      t = t_next
   enddo
   endsubroutine raycast_multivolume_ray
endmodule foresight_volume_render
