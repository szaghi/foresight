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

See also [Simulation Meshes](/guide/mesh) for `mesh_object` loading and derived field operators (`q_criterion`, `lambda2`, `omega_criterion`, `vorticity`, `helicity`), and [Optical Flow Visualization](/guide/optical) for 2D/3D line-of-sight shadowgraph, schlieren, and interferogram rendering.
