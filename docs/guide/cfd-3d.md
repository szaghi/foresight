# 3D CFD Extraction and Headless Rendering

`foresight` extracts 3D flow structures directly from block-structured AMR, rectilinear, and curvilinear CFD meshes (`mesh_object`) and exports them as VTK PolyData (`.vtp` / `.vtkhdf`) or renders them headlessly on the CPU without Python, ParaView, or OpenGL/EGL.

## Marching Cubes 3D Isosurfaces

`isosurface_object` (`foresight_isosurface`, re-exported by `foresight`) extracts smooth indexed triangle meshes via slab-streaming Marching Cubes with:

- **$O(N^2)$ slab edge deduplication**: shared cube edges reuse vertex indices within each block, reducing vertex counts by 3–6× and memory to two $z$-slabs.
- **Smooth unit gradient normals**: outward vertex normals $-\nabla f / \|\nabla f\|$ computed by central differences (and metric Jacobians on curvilinear blocks), with automatic area-weighted facet fallback where $\|\nabla f\| \approx 0$.
- **Secondary scalar coloring**: any second derived field expression (for example `helicity(u,v,w)` or `vorticity(u,v,w)` on a `q_criterion(u,v,w)` isosurface) is interpolated linearly along every cut edge.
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
- **3D RK4 streamlines & Bishop-frame streamtubes (`streamline3d_set`, `trace_streamlines_3d`, `mesh_streamlines_3d`, `streamlines_to_tubes`)**: normalized arc-length 4th-order Runge-Kutta integration across uniform grids or multi-block AMR meshes with optional STL solid-body masking, swept into twist-free parallel-transport (Bishop-frame) `isosurface_object` streamtubes with smooth unit outward normals and per-vertex scalar coloring.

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
- **Declarative `scene { ... }` DSL** (per decision D4), usable directly from `.gp` scripts via `script_object` or `run_scene_dsl`:

```gnuplot
scene {
   size 1280, 720
   background '#ffffff'
   ssao on
   camera pos 12.5,-9.5,7.5 focal 3.14,3.14,3.14 up 0,0,1 fov 32
   surface 'body.stl' color '#5a5a5a' specular 0.4
   isosurface mesh 'run.vti' field 'q_criterion(u,v,w)' level 0.22 color_field 'vorticity(u,v,w)' palette 'viridis'
   output 'q_wake.png'
}
```

![Headless 3D Taylor-Green Q-criterion isosurface colored by vorticity](/examples/cb_q_isosurface.png)

![Headless 3D helical vortex streamtubes colored by speed](/examples/cb_streamtubes_3d.png)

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

See also [Simulation Meshes](/guide/mesh) for `mesh_object` loading and derived field operators (`q_criterion`, `lambda2`, `omega_criterion`, `vorticity`, `helicity`), and [Optical Flow Visualization](/guide/optical) for 2D/3D line-of-sight shadowgraph, schlieren, and interferogram rendering.
