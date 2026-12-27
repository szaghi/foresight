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

See also [Simulation Meshes](/guide/mesh) for `mesh_object` loading and derived field operators (`q_criterion`, `lambda2`, `omega_criterion`, `vorticity`, `helicity`), and [Optical Flow Visualization](/guide/optical) for 2D/3D line-of-sight shadowgraph, schlieren, and interferogram rendering.
