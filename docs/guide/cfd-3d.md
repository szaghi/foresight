# 3D CFD Extraction and Headless Rendering

`foresight` extracts 3D flow structures directly from block-structured AMR, rectilinear, curvilinear (`mesh_object`), and unstructured 3D meshes (`unstructured_mesh_object`: tetrahedra, hexahedra, wedges, pyramids) and exports them as VTK PolyData (`.vtp` / `.vtkhdf`) or renders them headlessly on the CPU without Python, ParaView, or OpenGL/EGL.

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
- **3D scene annotations (`foresight_render3d_annot`)**: 12-edge 3D bounding-box wireframe axes with automatic outer-silhouette tick placement (`foresight_ticks`), painter-sorted corner XYZ orientation triad gizmo, and focal-plane physical scale bar rendered via compiled-in vector glyph outlines (`set_axes_box`, `set_triad`, `set_scalebar`, and `axes` / `triad` / `scalebar` in `scene { ... }`).
- **Declarative `scene { ... }` DSL** (per decision D4), usable directly from `.gp` scripts via `script_object` or `run_scene_dsl`:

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

- **Piecewise + Gaussian-band transfer functions**: `set_piecewise`, `add_gaussian_band`, `set_iris_shock_preset` (reproducing IRIS's 5-band `magma` shock ramp on white), and `set_extinction` (exact Beer–Lambert extinction).
- **8×8×8 brick empty-space skipping**: skips freestream bricks via slab intersection and terminates early at $\alpha \ge 0.995$.
- **Exact Z-buffer termination**: rays stop strictly at `zbuf(px, py) / cos_theta`, guaranteeing zero bleed-through behind opaque STL bodies and $Q$-criterion isosurfaces.
- **Camera-azimuth wedge cutaway**: opens a configurable wedge (default 90°) toward the camera about the symmetry axis, optionally restricted to `vol%bow_band` so inner wake structures stay whole.
- **Gradient shading & deterministic jitter**: central-difference 3D volume normals with two-sided Blinn–Phong lighting and thread-independent per-pixel jitter.

![Headless 3D shock volume with 5-band magma transfer function, opaque body, and 90-degree wedge cutaway](/examples/cb_volume_shock.png)

![Composite 3D Q-criterion wake isosurface inside translucent conical shock volume](/examples/cb_volume_q_composite.png)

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
- **Persistent GPU buffers across orbits**: `volume_render_item%upload_device()` and `render3d_gpu_cache` keep quantized volumes, 8×8×8 brick grids, transfer-function LUTs, and G-buffers resident on device across multi-frame `render_orbit` loops, releasing them automatically via Fortran `final`izers (`live_allocs = 0`).
- **Two-pass atomic-free isosurfaces**: Marching Cubes (`extract_grid_gpu_mc`) and pure-tet Marching Tetrahedra (`extract_tets_gpu_mt`) count active cells/tets in Pass 1, prefix-sum a compact active list, and emit triangles in Pass 2 with zero GPU atomics — guaranteeing exact triangle counts, surface area parity ($\le 3.1 \times 10^{-8}$), and 0 bit differences across runs.
- **Runtime toggle & synchronization**: set `FORESIGHT_NO_GPU=1` or call `gpu_set_enabled(.false.)` to force CPU execution for bit-level parity checks; call `gpu_sync()` before `system_clock` reads for wait-bracketed GPU timing.

Measured wait-bracketed performance on **NVIDIA GeForce RTX 4070 (`sm_89`, Ada, NVHPC 26.9)** vs `i9-13900KF` CPU (`foresight_gpu_bench`, all checks `<= 1/255` on `100.0000%` of pixels, `0` 2-run diffs, `live_allocs = 0`):

| Kernel (`foresight_gpu_bench`) | CPU 1T | CPU 16T | RTX 4070 OpenACC | RTX 4070 OpenMP-target | Peak speedup | Parity vs CPU |
| :--- | ---: | ---: | ---: | ---: | ---: | :---: |
| Volume raycast (`256³`, `1280×720`, 5-band + cutaway) | 2.280 s | 0.220 s | **0.0243 s** | **0.0219 s** | **104× (10.0× vs 16T)** | `100.00% <= 1/255` |
| Marching Cubes (`160³`, 77,828 tris + scalar) | 0.168 s | 0.177 s | **0.0310 s** | **0.0300 s** | **5.9×** | exact tris, `3.1e-8` area |
| Deferred shading + SSAO + 3×3 PCF (`1280×720`) | 0.0666 s | 0.0114 s | 0.0276 s | 0.0144 s | **2.4× vs 1T** (PCIe-bound) | `100.00% <= 1/255` |
| Marching Tetrahedra (`135k` tets, 7,232 tris) | 0.0370 s | 0.0104 s | 0.0362 s | 0.0233 s | PCIe/WLS-bound at 135k | exact tris, `3.3e-9` area |

<Plot name="cb_gpu_speedup" svg :width="740" :height="360" />

Measured scaling on an 8-core / 16-thread CPU (`i9-13900KF`, 64-block $20^3$ 3D mesh + $1280\times 720$ composite volume/isosurface render, `gfortran 16.2.0 -O2 -fopenmp`):

| Kernel | 1 thread | 4 threads | 8 threads | 16 threads | Peak speedup | Bit-exact |
| :--- | ---: | ---: | ---: | ---: | ---: | :---: |
| LOS shadowgraph (`laplacian(r)`) | 3.0 ms | 0.7 ms | 0.5 ms | 0.5 ms | **6.6×** | 0 diffs |
| 3D Q-criterion Marching Cubes (`q_criterion` + `helicity`) | 31.0 ms | 8.7 ms | 6.3 ms | 3.8 ms | **8.2×** | 0 diffs |
| Volume pool + blur + `to_u8` + `1280×720` raycast | 874.0 ms | 226.0 ms | 127.0 ms | 94.0 ms | **9.3×** | 0 diffs |
| Combined 4-stage CFD/3D pipeline | 908.0 ms | 235.0 ms | 137.0 ms | 150.0 ms | **6.7×** | 0 diffs |

See also [Simulation Meshes](/guide/mesh) for `mesh_object` loading and derived field operators (`q_criterion`, `lambda2`, `omega_criterion`, `vorticity`, `helicity`), [Optical Flow Visualization](/guide/optical) for 2D/3D line-of-sight shadowgraph, schlieren, and interferogram rendering, and [Animations & Batch](/guide/animations) for 360° orbits and transient sequences.
