# 3D CFD Extraction and Headless Rendering

`foresight` extracts 3D flow structures directly from block-structured AMR, rectilinear, curvilinear (`mesh_object`), and unstructured 3D meshes (`unstructured_mesh_object`: tetrahedra, hexahedra, wedges, pyramids) and exports them as VTK PolyData (`.vtp` / `.vtkhdf`) or renders them headlessly on CPU (OpenMP) or GPU ([FUNDAL](https://github.com/szaghi/FUNDAL) OpenACC / OpenMP-target) without Python, ParaView, or OpenGL/EGL.

## Marching Cubes and Marching Tetrahedra 3D Isosurfaces

`isosurface_object` (`foresight_isosurface`, re-exported by `foresight`) extracts smooth indexed triangle meshes via slab-streaming Marching Cubes (structured/AMR) and watertight Marching Tetrahedra (`extract_unstructured` on `unstructured_mesh_object`, plus exterior surface extraction via `extract_boundary`) with:

- **$O(N^2)$ slab edge deduplication & edge hashing**: shared cube edges (Marching Cubes) and shared unstructured mesh edges (Marching Tetrahedra with deterministic min-vertex-ID quad-face diagonal splitting) reuse vertex indices with zero cracks across mixed hex/wedge/pyramid/tet interfaces.
- **Smooth unit gradient normals**: outward vertex normals $-\nabla f / \|\nabla f\|$ computed by central differences (structured), metric Jacobians (curvilinear), or 2nd-order Hessian defect-corrected weighted least-squares nodal gradients (`nodal_gradient`, unstructured), with automatic area-weighted facet fallback where $\|\nabla f\| \approx 0$.
- **Secondary scalar coloring**: any second derived field expression (for example `helicity(u,v,w)` or `vorticity(u,v,w)` on a `q_criterion(u,v,w)` isosurface) is interpolated linearly along every cut edge.
- **Exterior boundary extraction (`extract_boundary`)**: extracts the outward-oriented exterior boundary surface of any 3D `unstructured_mesh_object` (with optional scalar coloring) for direct rendering or `scene { boundary mesh 'case.vtu' ... }`.
- **Multi-block AMR seam stitching**: internal block faces with ghost cells extract the shared seam interval once without duplication or gaps.
- **Pure-Fortran `.vtp` / `.vtkhdf` PolyData I/O**: `write_vtp` and `read_vtp` read and write ParaView-compatible PolyData via `VTKFortran` (`binary`, `ascii`, or `vtkhdf`), preserving `Normals` and secondary scalar arrays.

```fortran
use foresight, only : isosurface_object, mesh_object, I4P, R8P

type(mesh_object)             :: mesh
type(isosurface_object)       :: q_iso
integer(I4P)                  :: iostat
character(len=:), allocatable :: iomsg

call q_iso%extract_mesh(mesh, 'q_criterion(u,v,w)', level=0.25_R8P, iostat=iostat, iomsg=iomsg, &
                        color_expr='helicity(u,v,w)', color_name='helicity')
call q_iso%write_vtp('q_criterion.vtp', iostat, iomsg, format='binary')
```

## Oblique Slices, Multi-Plane Ortho Slices, and 3D Streamtubes

- **Oblique planes (`mesh_oblique_plane`, `slice_oblique_field`)**: extract any 3D field expression on an arbitrary plane `(origin, normal)` with automatic orthonormal `(u_axis, v_axis)` basis, AABB block culling, and exact trilinear interpolation (machine-exact $\le 10^{-12}$ on linear fields). Convert to a renderable 3D sheet via `oblique_to_mesh`.
- **Multi-plane ortho slices (`ortho_slices`)**: extract X, Y, and Z slices intersecting at a given 3D point in one call; convert any `mesh_plane` to a 3D sheet via `plane_to_mesh`.
- **3D RK4 streamlines & Bishop-frame streamtubes (`streamline3d_set`, `trace_streamlines_3d`, `mesh_streamlines_3d`, `trace_unstructured_streamlines_3d`, `streamlines_to_tubes`)**: normalized arc-length 4th-order Runge-Kutta integration across uniform grids, multi-block AMR meshes, or 3D unstructured meshes (BVH-accelerated) with optional STL solid-body masking, swept into twist-free parallel-transport (Bishop-frame) `isosurface_object` streamtubes with smooth unit outward normals and per-vertex scalar coloring.

## AMR Volume Pooling and Axisymmetric Slice Revolution

`volume_object` (`foresight_volume`, re-exported by `foresight`) implements the pure-Fortran equivalent of IRIS's 3D shock-volume preparation pipeline:

- **`pool_mesh`**: max-pool (`mode='max'`, preserving sharp shock peaks across AMR refinement jumps) or average-pool (`mode='avg'`) any derived field expression (e.g. `grad(r)`) across multi-level AMR blocks onto a uniform 3D grid.
- **`clean_body_radius` / `clean_body_surface`**: remove the immersed-boundary stair-stepped skin around axisymmetric profiles or arbitrary 3D STL bodies (`surface_object`).
- **`gaussian_blur`**: separable 3D Gaussian smoothing with edge padding (`sigma = 0.65` cells).
- **`percentile` & `to_u8`**: linear-interpolated percentile normalization (e.g. 99.8th percentile of positive voxels), log-scale tone mapping ($\log(1 + k g/g_{\max})/\log(1+k)$), downstream cosine fade-out, 8-bit quantization, and optional quarter-to-full mirroring.
- **`detect_bow_band`**: meridian-plane outermost strong shock detection with a 7-column running median along $x$ and cylindrical band mask for camera-azimuth wedge cutaways.
- **`revolve_slice`**: axisymmetric `(x, r) -> (x, y, z)` revolution with linear radial interpolation for transient 3D shock rendering from meridian slices.

## Headless OpenMP-Tiled 3D Mesh Rasterizer

`scene3d_object` (`foresight_render3d`, re-exported by `foresight`) renders multi-million-triangle CFD scenes (STL bodies, Q-criterion isosurfaces, oblique/ortho slices, 3D streamtubes) headlessly on the CPU to standalone PNG (`sc%save`) or `figure_object` panels (`sc%embed_in_figure`):

- **Perspective & orthographic cameras (`camera3d_object`)** with view-space near-plane clipping.
- **Deterministic 32×32 screen-space tile binning** in ascending triangle order for **100% bit-identical output across OpenMP thread counts** (1, 8, 16 threads).
- **Deferred FP32 tile rasterization + studio Blinn-Phong lighting + deterministic SSAO** cavity darkening and optional 2×2 supersampling (`ssaa=.true.`).
- **Alpha-blended translucent meshes (`opacity < 1.0`)**: deterministic per-tile bounded K-buffer (`K = 8` depth-sorted fragments per pixel) compositing nested translucent isosurfaces, STL shells, and semi-transparent slices front-to-back over opaque geometry with exact opaque Z-buffer rejection and depth-interleaved volume raycasting (`opacity` / `alpha` in `add_surface`, `add_isosurface`, `add_plane`, `add_oblique`, and `scene { ... }`).
- **Directional key-light soft shadows (`set_shadows`, `shadows on`)**: orthographic shadow map rendered from the key-light direction with slope-scaled normal bias and 3×3 PCF soft filtering (`size`, `bias`, `strength` configurable from Fortran or the `scene { ... }` DSL), giving crisp depth cues for lifted vortex cores and immersed bodies over background slice planes.
- **Surface-with-edges wireframe overlay (`edges=.true.`)**: screen-space anti-aliased barycentric triangle edges (`edges`, `edge_color`, `edge_width`) on any STL body, isosurface, slice sheet, or exterior boundary.
- **Geometric 3D clip plane (`set_clip_plane`, `clear_clip_plane`)**: exact half-space clipping `(p - origin)·normal >= 0` across opaque/translucent meshes, shadow maps, and direct volume raycasting.
- **3D vector glyphs (`foresight_glyphs`, `add_glyphs`)**: arrow, cone, and sphere triangle meshes (`glyphs_to_mesh`, `mesh_sample_glyphs`) with smooth unit normals and magnitude/scalar coloring.
- **3D scene annotations & native HUD (`foresight_render3d_annot`)**: 12-edge 3D bounding-box wireframe axes with automatic outer-silhouette tick placement (`foresight_ticks`), painter-sorted corner XYZ orientation triad gizmo, focal-plane physical scale bar, native 3D title & physical timestamp pills, and up to `MAX_COLORBARS3D = 4` vertical/horizontal scalar colorbars rendered directly via compiled-in vector glyph outlines (`set_axes_box`, `set_triad`, `set_scalebar`, `set_title`, `set_timestamp`, `add_colorbar`, and `axes` / `triad` / `scalebar` / `title` / `timestamp` / `colorbar` in `scene { ... }`).
- **Declarative `scene { ... }` DSL (`foresight_scene_dsl`)**, usable directly from `.gp` scripts via `script_object` or `run_scene_dsl`:

```gnuplot
scene {
   size 1280, 720
   background '#ffffff'
   ssao on
   camera pos 12.5,-9.5,7.5 focal 3.14,3.14,3.14 up 0,0,1 fov 32
   surface 'body.stl' color '#5a5a5a' specular 0.4
   isosurface mesh 'run.vti' field 'q_criterion(u,v,w)' level 0.22 color_field 'vorticity(u,v,w)' palette 'viridis'
   # Unstructured .vtu/.pvtu/.vtkhdf meshes auto-dispatch in isosurface, slice, oblique, and boundary:
   # boundary mesh 'wing.vtu' field 'cp' palette 'vik'
   # Nonlinear curved-ray Gladstone-Dale optical raytracing (irradiance|schlieren|interferogram|bos):
   # optical_raytrace mesh 'run.vti' field 'r' origin 0,0,-2 dir 0,0,1 nu 256 nv 256 gd 0.04 mode irradiance output 'caustic.png'
   output 'q_wake.png'
}
```

![Headless 3D Taylor-Green Q-criterion isosurface colored by vorticity](/examples/cb_q_isosurface.png)

![Headless 3D mixed-cell unstructured Taylor-Green Q-criterion isosurface, streamtubes, and slice](/examples/cb_unstructured_3d.png)

![Headless 3D helical vortex streamtubes colored by speed](/examples/cb_streamtubes_3d.png)

![Nested translucent 3D isosurfaces and semi-transparent slice over an opaque core](/examples/cb_3d_translucent.png)

![Directional key-light 3x3 PCF soft shadows cast onto a 3D slice floor](/examples/cb_3d_shadows.png)

![Annotated 3D Q-criterion isosurface with bounding-box axes, XYZ triad gizmo, and physical scale bar](/examples/cb_3d_annotated.png)

## Direct Volume Raycasting with Z-Buffer Interop and Wedge Cutaway

`transfer_function_object` (`foresight_volume_render`, re-exported by `foresight_render3d` and `foresight`) and `scene3d_object%add_volume` composite translucent 3D scalar volumes directly against the opaque Z-buffer produced by the mesh rasterizer:

```mermaid
flowchart LR
    M["AMR mesh_object / 2D slice"] --> V["volume_object<br/>pool_mesh / revolve_slice<br/>clean_body · blur · to_u8 · bow_band"]
    V --> I["volume_render_item<br/>u8(nx,ny,nz) + 8×8×8 brick_max<br/>256-entry TF (lut_rgb, lut_sigma)"]
    I --> D{"Scene mode"}
    D -->|"Opaque + Volume"| GPU["raycast_volume_composite<br/>FUNDAL GPU (FP32) or OpenMP CPU"]
    D -->|"Translucent K=8 + Volume"| CPU["render_translucent_kbuf_dev<br/>FUNDAL GPU (FP32) or OpenMP CPU"]
    D -->|"MPI In-Situ"| MPI["mpi_insitu_render3d<br/>O(log P) Z-buf + disjoint tree / slab Beer–Lambert AMR"]
    GPU --> OUT["RGBA + 3D annotations → PNG"]
    CPU --> OUT
    MPI --> OUT
```

### Optical & Shading Formulation

- **Transfer function (`transfer_function_object`)**: 256-entry lookup tables `lut_rgb(3, 0:255)` (sampled from any named `foresight` palette) and opacity `lut_alpha(0:255)`, built via piecewise-linear knots (`set_piecewise`), contour-like Gaussian opacity bands (`add_gaussian_band(center, peak, width)` overlaying $\max(\alpha,\, p\exp(-\tfrac{1}{2}((x-c)/w)^2))$), IRIS's 5-band shock preset (`set_iris_shock_preset`: bands at `0.50, 0.60, 0.70, 0.80, 0.90` with `peak=0.75, width=0.012`), or direct linear Beer–Lambert extinction (`set_extinction`).
- **Beer–Lambert extinction & front-to-back compositing**:
  $$\sigma_i = -\frac{\ln(1 - \alpha_i)}{d_{\text{unit}}}, \qquad \alpha_s = 1 - e^{-\sigma\,\Delta t}$$
  Along each camera ray (perspective or orthographic, midpoint step $\Delta t = \text{sample\_step}\cdot\min(\Delta x, \Delta y, \Delta z)$), trilinearly interpolated `u8` samples accumulate front-to-back via Porter–Duff `OVER`:
  $$\mathbf{C} \leftarrow \mathbf{C} + (1 - A)\,\alpha_s\,\mathbf{c}_s, \qquad A \leftarrow A + (1 - A)\,\alpha_s$$
  terminating early once $A \ge 0.995$.
- **Exact Z-buffer termination**: rays intersect the volume AABB $[v_{\text{lo}}, v_{\text{hi}}]$ safely (zero-component guarded under FP traps) and stop strictly at
  $$t_{\text{end}} = \min\!\left(t_{\text{exit}},\; \frac{z_{\text{buf}}(p_x, p_y)}{\cos\theta}\right)$$
  guaranteeing zero bleed-through behind opaque STL bodies, slices, or $Q$-criterion isosurfaces.
- **8×8×8 brick empty-space skipping**: `volume_render_item%setup` builds a brick max-value grid `brick_max` (`BRICK_SIZE = 8`, padded by `+1` voxel on every face to bound the trilinear footprint). Whenever `brick_max(bx, by, bz) < min_visible_u8`, the ray computes the brick's exact slab exit $t_{\text{skip}}$ and jumps directly past empty space.
- **Deterministic SplitMix64 ray jitter**: each pixel's first step is offset by a 64-bit SplitMix hash of `(px, py)` (`jit_f * step_w`), eliminating wood-grain slicing artifacts while remaining **100% bit-identical across thread counts and repeated runs**.
- **Zero-trig camera-azimuth wedge cutaway**: projects sample point $\mathbf{p}$ onto the plane perpendicular to `cutaway_axis` (`1=x, 2=y, 3=z`) and tests $(u_c, v_c)\cdot\hat{\mathbf{a}}_{\text{cam}} > r_{uv}\cos(\theta_{\text{cut}}/2)$ (default `90°`). When `cutaway_bow_only = .true.`, only voxels inside `vol%bow_band` are skipped so interior wake cores stay intact.
- **Two-sided 3D gradient Blinn–Phong shading**: central-difference gradient of `u8` (oriented toward the viewer $-\mathbf{r}_d$) lit by the scene's upper-right key light.

### Parameters & Defaults (`transfer_function_object`, `volume_render_item`)

| Parameter | Default | Meaning |
| :--- | :--- | :--- |
| `use_fp32`, `v_range` | `.false.`, auto `[min, max]` | Raycast continuous FP32 `vol%v` directly with linear LUT interpolation & FP32 physical gradients (no 8-bit loss) |
| `unit_distance` | `0.06` | Reference optical length $d_{\text{unit}}$ converting `lut_alpha` to Beer–Lambert extinction $\sigma$ |
| `sample_step` | `0.5` voxels | Ray-marching step multiplier (clamped $\ge 0.05$; use `0.25` for very thin shocks) |
| `BRICK_SIZE` | `8` voxels | Empty-space skipping brick size (`brick_max` padded by `+1` voxel for trilinear safety) |
| `shade` | `.true.` | Enable two-sided central-difference 3D gradient Blinn–Phong shading |
| `ambient`, `diffuse`, `specular`, `shininess` | `0.50`, `0.55`, `0.12`, `20.0` | Volume Blinn–Phong lighting coefficients (matching IRIS VTK defaults) |
| `jitter` | `.true.` | Deterministic 64-bit SplitMix per-pixel ray-start jitter |
| `cutaway`, `cutaway_axis`, `cutaway_angle` | `.false.`, `1` (`x`), `90.0°` | Camera-azimuth wedge cutaway settings |
| `cutaway_bow_only` | `.true.` (if `bow_band` present) | Restrict cutaway wedge to the detected outer bow-shock shell |
| `vol_shadows`, `vol_shadow_strength` | `.false.`, `0.75` | Precomputed 3D key-light transmittance grid $T_{\text{light}}$ (`<= 128³`) with opaque shadow-map occlusion (DSL: `vol_shadows on shadow_strength S`) |
| `scattering_g` | `0.0` (isotropic) | Henyey–Greenstein single-scattering anisotropy $g \in (-0.95, 0.95)$ (`> 0` forward silver-lining, `< 0` backscatter; DSL: `scattering G`) |
| `grad_opacity`, `grad_scale` | `0.0`, auto (`0.35·max|∇f|`) | Gradient-magnitude opacity modulation weight in `[0, 1]` suppressing flat constant interiors while preserving sharp shock/interface fronts (DSL: `grad_opacity W`) |
| `set_key_light(dir)` | studio upper-right | Override world-space key-light direction for opaque shadows, 3D `T_light`, and HG scattering (DSL: `key_light X Y Z`) |

### Execution Paths & Current Engine Boundaries

- **Opaque meshes + volume (CPU or FUNDAL GPU)**: dispatches to `raycast_volume_composite` (single volume, zero overhead) or `raycast_multivolume_composite` (`2..MAX_VOLUMES` simultaneous overlapping volumes) — running FP32 `*_dev` kernels on GPU (`DEV_OAC` / `DEV_OMP`, with persistent `upload_volumes_device()` buffers reused across orbit frames and freed automatically by Fortran `final :: volume_render_item_finalize`) or OpenMP CPU (`default(none)`, `schedule(dynamic, 1)`). When multiple volumes overlap at a ray sample, extinctions add physically ($\sigma_{\text{tot}} = \sum_m \sigma_m$) and colors mix by extinction weight ($\mathbf{c}_{\text{eff}} = (\sum_m \sigma_m \mathbf{c}_m)/\sigma_{\text{tot}}$), making compositing strictly order-invariant.
- **Translucent meshes (`opacity < 1`) + volume (CPU or FUNDAL GPU)**: dispatches to `render_translucent_gpu` (`render_translucent_kbuf_dev`, `DEV_OAC` / `DEV_OMP`, zero GPU atomics) when GPU is available (single active volume or translucent-only meshes) or OpenMP CPU otherwise, collecting up to `K_TRANS = 8` depth-sorted mesh fragments per pixel directly over device-resident `(rgb_dev, zbuf_dev)` and interleaving front-to-back FP32/`u8` volume ray-marching across every depth interval $[t_{\text{prev}}, t_{\text{frag}}]$ between translucent shells.
- **Distributed MPI sort-last (`mpi_insitu_render3d`)**: reduces opaque Z-buffers in $O(\log P)$ stages, broadcasts the global `zbuf` and each rank's volume AABB + `amr_level` (`MPI_Allgather`). When rank boxes are depth-separable along the view axis, runs the fast single-pass $O(\log P)$ binary-tree Porter–Duff `OVER` merge; when rank boxes overlap along the view axis or carry nested `amr_level` refinement, partitions the global view-depth span into slabs combining overlapping ranks via order-invariant additive Beer–Lambert optical-depth mixing ($\tau_{\text{tot}} = \sum_r \tau_r$) while masking coarser ranks (`amr_level` lower) inside finer ranks' AABBs ($O(W\cdot H)$ per slab, zero full-volume gather).

**Current engine boundaries:**
1. **Up to `MAX_VOLUMES = 4` simultaneous overlapping volumes per `scene3d_object`**: calling `sc%add_volume(...)` multiple times registers independent grids and transfer functions (each `u8` or continuous FP32) composited simultaneously with order-invariant additive Beer–Lambert extinction.
2. **8-bit `u8` or continuous FP32 `v32` storage**: `u8` stays compact for large shock volumes (`to_u8`), while `use_fp32=.true.` (optionally with explicit `v_range=[vmin, vmax]`) raycasts continuous FP32 scalars with linear LUT interpolation and exact physical central-difference gradients (eliminating 8-bit gradient banding on smooth fields).
3. **Volumetric self-shadowing & Henyey–Greenstein single scattering**: enabling `vol_shadows=.true.` precomputes a 3D key-light transmittance grid $T_{\text{light}}(x, y, z) = V_{\text{opaque}}\,\exp(-\int_0^\infty \sigma(\mathbf{x} + s\,\mathbf{l}_{\text{key}})\,ds)$ on CPU OpenMP or FUNDAL GPU (combining volume extinction with 3×3 PCF opaque shadow-map visibility so solid bodies cast shadow shafts into surrounding clouds) and pairs with the normalized Henyey–Greenstein phase function `hg_phase(cos_th, g)` ($\int_{4\pi} p\,d\Omega = 1$, default isotropic $g = 0$). Multiple scattering remains out of scope.
4. **Mixed K-buffer (`K = 8`) translucent meshes + single FP32/`u8` volume runs on both CPU OpenMP and FUNDAL GPU** (`render_translucent_kbuf_dev`); scenes combining translucent meshes with `2..4` simultaneous volumes fall back automatically to CPU OpenMP.
5. **General overlapping & nested-AMR MPI sort-last volume compositing (`amr_level`)**: `mpi_insitu_render3d` automatically detects depth-interval overlap and higher-level AMR nesting across MPI ranks, combining overlapping slabs via additive Beer–Lambert optical-depth reduction and masking coarse sub-volumes inside finer boxes with `100% <= 1/255` parity against serial rendering.

![Nested 2-level AMR volume with coarse-masking and overlapping additive Beer-Lambert plume compositing](/examples/cb_insitu_amr_composite.png)

![Nested translucent isosurface shells, opaque core, and embedded FP32 volume rendered via GPU/CPU K-buffer compositing](/examples/cb_3d_kbuf_volume.png)

![Headless 3D shock volume with 5-band magma transfer function, opaque body, and 90-degree wedge cutaway](/examples/cb_volume_shock.png)

![Composite 3D Q-criterion wake isosurface inside translucent conical shock volume](/examples/cb_volume_q_composite.png)

![Simultaneous dual-volume FP32 raycasting: magma bow-shock shell and overlapping oslo ionized wake around an opaque reentry capsule](/examples/cb_3d_multivol.png)

![Volumetric self-shadowing, opaque-to-volume shadow shaft, and Henyey-Greenstein forward scattering on a turbulent plume](/examples/cb_3d_vol_shadows.png)

## Headless IRIS 3D Showcase & OpenMP Scaling (G6)

Running `bash scripts/mesh_figures.sh --iris-3d` builds `scripts/iris_3d_demo.F90` with OpenMP against `libforesight.a`, loads `fig-259`'s real STL body (`body.stl`), pools `grad(r)` across a 2-level 3D AMR mesh, applies the IRIS volume pipeline (`clean_body_radius`, `gaussian_blur(0.65)`, `percentile(99.8)`, `to_u8` with log scale + cosine fade + quarter-to-full mirror, `detect_bow_band`), and renders three `1280×720` stills headlessly on CPU with **0 byte diffs** across 1, 8, and 16 threads:

| Scene (`1280×720`) | 1 thread | 8 threads | 16 threads | Peak speedup | Thread parity |
| :--- | ---: | ---: | ---: | ---: | :--- |
| `fig-259-3d-front.png` (STL + 5-band `magma` volume + 90° wedge) | 1.053 s | 0.165 s | 0.166 s | **6.4×** | 0 byte diffs |
| `fig-259-3d-rear.png` (rear camera + rotated 90° wedge) | 1.951 s | 0.295 s | 0.263 s | **7.4×** | 0 byte diffs |
| `fig-259-3d-q-wake.png` (3D Q-criterion wake + STL, SSAO + 2×2 SSAA) | 0.112 s | 0.030 s | 0.066 s | **3.7×** | 0 byte diffs |

![Headless 3D IRIS front view](/examples/fig-259-3d-front.png)

![Headless 3D IRIS rear view](/examples/fig-259-3d-rear.png)

![Headless 3D Q-criterion wake behind opaque STL body](/examples/fig-259-3d-q-wake.png)

## OpenMP Block & Tile Parallelism

All numeric CFD extraction and 3D rendering hot paths use `default(none)` OpenMP regions with deterministic serial reduction/assembly order, guaranteeing **0 bit difference** across thread counts (`1..16` threads) on `gfortran`, `nvfortran`, and `ifx` (with zero deferred-length string operations inside parallel regions per GCC PR 113797):

- **Block-parallel CFD extraction**: `paint_plane` (axis-aligned slices), `accumulate_plane_los` (3D-to-2D LOS slab integration), `slice_oblique_field`, `isosurface_object%extract_mesh` (Marching Cubes + deterministic ascending-block merge), and `volume_object%pool_mesh`.
- **Voxel & tile-parallel 3D kernels**: `volume_object%gaussian_blur` (X/Y/Z separable passes), `volume_object%to_u8` (quantization + symmetry mirrors), `scene3d_object` 32×32 tile rasterization + SSAO + SSAA, and `raycast_volume_composite` (`schedule(dynamic, 1)`).

Build modes in `fobos`:
- `fobis build --mode foresight-gnu-omp` / `foresight-intel-omp` — OpenMP-enabled CLI binary.
- `fobis build --mode threads-nvf` / `threads-intel` / `threads-gnu-cfd` — bit-identity & scaling verification (`foresight_threads_test`).
- `fobis build --mode tests-nvf-oac` / `foresight-nvf-oac` — **FUNDAL OpenACC GPU offload** (`-DDEV_OAC -DCOMPILER_NVF`, NVIDIA HPC SDK).
- `fobis build --mode tests-nvf-omp` / `foresight-nvf-omp` — **FUNDAL OpenMP target GPU offload** (`-DDEV_OMP -DCOMPILER_NVF`, portable GPU offload).

## FUNDAL GPU Offload (OpenACC & OpenMP Target)

3D GPU acceleration uses **[FUNDAL](https://github.com/szaghi/FUNDAL)** (`#include "fundal.H"`) with paired OpenACC (`DEV_OAC`) and OpenMP target (`DEV_OMP`) directives in module-level FP32 `*_dev` kernels (`foresight_volume_render_kernels.F90`, `foresight_render3d_kernels.F90`, `foresight_isosurface_kernels.F90`, managed by `foresight_gpu.F90`):

- **Zero GPU overhead in serial builds**: when neither `DEV_OAC` nor `DEV_OMP` is defined (`foresight-gnu`, `foresight-intel`, `fpm`), FUNDAL compiles in CPU fallback mode with zero CUDA/OpenACC/OpenMP-offload runtime libraries linked.
- **Zero-atomic GPU tile, shadow-map & K-buffer rasterization**: `render_opaque_gpu` and `render_translucent_gpu` bin projected triangles on CPU into deterministic `16×16` screen-space tiles in ascending ID order and rasterize the opaque FP32 G-buffer (`rasterize_tiles_dev`), directional shadow map (`rasterize_shadow_map_dev`), deferred Blinn-Phong + 12-tap SSAO + 3×3 PCF shading (`shade_deferred_dev`), and `K = 8` depth-sorted translucent shells with inline FP32/`u8` volume raycasting (`render_translucent_kbuf_dev`) directly on device — eliminating `W×H` host-to-device G-buffer/shadow-map PCIe uploads.
- **Persistent GPU buffers across orbits**: `volume_render_item%upload_device()` and `render3d_gpu_cache` keep quantized volumes, 8×8×8 brick grids, transfer-function LUTs, projected triangle SoAs, and G-buffers resident on device across multi-frame `render_orbit` loops, releasing them automatically via Fortran `final`izers (`live_allocs = 0`).
- **Two-pass atomic-free isosurfaces**: Marching Cubes (`extract_grid_gpu_mc`) and pure-tet Marching Tetrahedra (`extract_tets_gpu_mt`) count active cells/tets in Pass 1, prefix-sum a compact active list, and emit triangles in Pass 2 with zero GPU atomics — guaranteeing exact triangle counts, surface area parity ($\le 3.1 \times 10^{-8}$), and 0 bit differences across runs.
- **Runtime toggle & synchronization**: set `FORESIGHT_NO_GPU=1` or call `gpu_set_enabled(.false.)` to force CPU execution for bit-level parity checks; call `gpu_sync()` before `system_clock` reads for wait-bracketed GPU timing.

Measured wait-bracketed performance on **NVIDIA GeForce RTX 4070 (`sm_89`, Ada, NVHPC 26.9)** vs `i9-13900KF` CPU (`foresight_gpu_bench`, all 10 checks `<= 1/255` on `100.0000%` of pixels, `0` 2-run diffs, `live_allocs = 0`):

| Kernel (`foresight_gpu_bench`) | CPU 1T | CPU 4T | RTX 4070 OpenACC | RTX 4070 OpenMP-target | Peak speedup | Parity vs CPU |
| :--- | ---: | ---: | ---: | ---: | ---: | :---: |
| Volume raycast `u8` (`256³`, `1280×720`, 5-band + cutaway) | 2.423 s | 0.635 s | **0.0170 s** | **0.0116 s** | **209× (54.9× vs 4T)** | `100.00% <= 1/255` |
| Direct FP32 volume raycast (`256³`, `1280×720`) | 2.588 s | 0.674 s | **0.0126 s** | **0.0082 s** | **316× (82.3× vs 4T)** | `100.00% <= 1/255` |
| Volumetric `T_light` shadows + HG scattering (`256³`, `1280×720`) | 4.825 s | 1.198 s | **0.0424 s** | **0.0142 s** | **340× (84.1× vs 4T)** | `100.00% <= 1/255` |
| Curved-ray Gladstone–Dale optical (`128³`, `512×512` RK4) | 7.728 s | 1.805 s | **0.0380 s** | **0.0188 s** | **411× (95.9× vs 4T)** | **`0.00` bit-exact** |
| K-buffer (`K = 8`) translucent + FP32 volume (`128³`, `720p`) | 1.940 s | 0.446 s | **0.0248 s** | **0.0108 s** | **180× (41.2× vs 4T)** | `100.00% <= 1/255` |
| Opaque tile raster + shadow map (`500k` tris, `720p` 2×2 SSAA) | 0.672 s | 0.194 s | **0.0779 s** | **0.0647 s** | **10.4× (3.00× vs 4T)** | `100.00% <= 1/255` |
| Marching Cubes (`160³`, 77,828 tris + scalar) | 0.174 s | 0.173 s | **0.0325 s** | **0.0302 s** | **5.7×** | exact tris, `3.1e-8` area |
| Deferred shading + SSAO + 3×3 PCF (`1280×720`, device G-buf) | 0.0683 s | 0.0199 s | **0.0082 s** | **0.0042 s** | **16.3× (4.73× vs 4T)** | `100.00% <= 1/255` |
| Marching Tetrahedra (`135k` tets, 7,232 tris) | 0.0372 s | 0.0124 s | **0.0358 s** | **0.0114 s** | **3.3×** | exact tris, `3.3e-9` area |

<Plot name="cb_gpu_speedup" svg :width="880" :height="380" />

Measured scaling on an 8-core / 16-thread CPU (`i9-13900KF`, 64-block $20^3$ 3D mesh + $1280\times 720$ composite volume/isosurface render, `gfortran 16.2.0 -O2 -fopenmp`):

| Kernel | 1 thread | 4 threads | 8 threads | 16 threads | Peak speedup | Bit-exact |
| :--- | ---: | ---: | ---: | ---: | ---: | :---: |
| LOS shadowgraph (`laplacian(r)`) | 3.0 ms | 0.7 ms | 0.5 ms | 0.5 ms | **6.6×** | 0 diffs |
| 3D Q-criterion Marching Cubes (`q_criterion` + `helicity`) | 31.0 ms | 8.7 ms | 6.3 ms | 3.8 ms | **8.2×** | 0 diffs |
| Volume pool + blur + `to_u8` + `1280×720` raycast | 874.0 ms | 226.0 ms | 127.0 ms | 94.0 ms | **9.3×** | 0 diffs |
| Combined 4-stage CFD/3D pipeline | 908.0 ms | 235.0 ms | 137.0 ms | 150.0 ms | **6.7×** | 0 diffs |

## Aerodynamic Wall Cp/Cf, Loads and Surface Oil-Flow

`foresight_lic` (re-exported by `foresight`) also provides 3D aerodynamic wall post-processing matching FOSSIL's outward-normal sign convention ($\mathbf{F} = \int (-p\,\mathbf{n} + \boldsymbol{\tau}_w)\,dA$, $\mathbf{M} = \int (\mathbf{x} - \mathbf{x}_{\text{ref}}) \times d\mathbf{F}$):

- **`surface_to_indexed(surf, vertices, triangles [, tol])`**: welds raw STL triangles from a `surface_object` into an indexed mesh `(vertices, triangles)` via spatial hashing.
- **`surface_cp_cf(vertices, triangles, p_vert, u_off, delta_n, p_inf, q_inf, mu, loads [, order, ref_point, s_ref, l_ref, iso_cp, iso_cf])`**: evaluates wall pressure coefficient $C_p = (p - p_\infty)/q_\infty$, viscous wall shear $\boldsymbol{\tau}_w = (\mu/\delta_n)\,\mathbf{u}_t$, skin-friction coefficient $C_f = |\boldsymbol{\tau}_w|/q_\infty$, Dunavant order 1–3 triangle quadrature force/moment integrals (`loads%force`, `loads%moment`, `loads%cf_force`, `loads%cf_moment`, `loads%wetted_area`) with Neumaier compensated summation, Neumaier area-weighted vertex projection (`loads%cp_vert`, `loads%cf_vert`, `loads%tau_vert`), and optional `isosurface_object` wall meshes ready for `scene3d_object%add_isosurface`.
- **`integrate_surface_loads(vertices, triangles, p_face, tau_face, force, moment, wetted_area [, order, ref_point])`**: direct per-facet Dunavant order 1–3 load integrator with Neumaier compensation.
- **`trace_surface_streamlines(vertices, triangles, vec_vert, seeds, lines [, ribbons, step, max_steps, max_length, direction, ribbon_width, normal_offset])`**: integrates tangent-projected 3D oil-flow streamlines strictly constrained to the triangulated surface manifold via half-edge triangle adjacency traversal, returning a `streamline3d_set` and an optional surface-conforming `isosurface_object` ribbon mesh lifted along local wall normals.

![3D wall Cp distribution and manifold-constrained surface oil-flow ribbons](/examples/cb_3d_oilflow.png)

<<< @/examples/snippets/cb_3d_oilflow-oilflow.f90{fortran}

## Native Multi-View 3D Plates (`scene3d_grid_object`)

`foresight_render3d_grid` (re-exported by `foresight`) composes a `rows × cols` grid of independent `scene3d_object` viewports — orthographic front/top/side/isometric plates, parameter sweeps, or solver-vs-solver comparisons — into a single publication PNG (and synchronized multi-viewport WebGL HTML) with panel divider borders, per-panel corner label pills, a global title banner, and unobstructed shared colorbars (`add_shared_colorbar`). All viewports preserve deterministic OpenMP tile rasterization (0 byte diffs across 1..N threads) and are also scriptable via the `scene_grid { ... }` DSL.

![2x2 multi-view 3D vortex wake plate (Isometric, Top, Side, Downstream) with shared colorbar](/examples/cb_3d_multiview.png)

<<< @/examples/snippets/cb_3d_multiview-multiview_3d.f90{fortran}

See also [Simulation Meshes](/guide/mesh) for `mesh_object` loading and derived field operators (`q_criterion`, `lambda2`, `omega_criterion`, `vorticity`, `helicity`), [Optical Flow Visualization](/guide/optical) for 2D/3D line-of-sight shadowgraph, schlieren, and interferogram rendering, and [Animations & Batch](/guide/animations) for 360° orbits and transient sequences.
