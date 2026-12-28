---
title: 3D Isosurfaces and Bishop-Frame Streamtubes
---

# 1. 3D Isosurfaces and Bishop-Frame Streamtubes

**Goal:** Extract smooth 3D vortex structures ($Q$-criterion, $\lambda_2$, $\Omega$) and 3D RK4 streamtubes from
structured AMR or unstructured CFD meshes and render them headlessly on the CPU — no ParaView, no Python, no OpenGL.

## Marching Cubes Isosurfaces (`isosurface_object`)

`isosurface_object%extract_mesh` runs slab-streaming Marching Cubes across all blocks of a `mesh_object` with $O(N^2)$
edge deduplication, smooth unit gradient normals $-\nabla f / \|\nabla f\|$, optional secondary scalar coloring along
cut edges, and deterministic ascending-block OpenMP merging:

<<< @/examples/snippets/cb_q_isosurface-render.f90{fortran}

<Plot name="cb_q_isosurface" png :width="960" :height="640" />

To inspect the same triangle mesh in ParaView or reuse it across renders, export directly to VTK PolyData (`.vtp` or
`.vtkhdf`):

```fortran
call iso%write_vtp('q_vortices.vtp', ios, msg, format='binary')
```

## 3D RK4 Streamlines and Bishop-Frame Streamtubes

`trace_streamlines_3d` (uniform grids), `mesh_streamlines_3d` (multi-block AMR with optional STL body masking), and
`trace_unstructured_streamlines_3d` (unstructured 3D grids) integrate normalized arc-length RK4 streamlines with
per-point speed `s(:)`. `streamlines_to_tubes` sweeps each curve into a twist-free parallel-transport (Bishop-frame)
`isosurface_object` ready for `scene3d_object%add_isosurface`:

<<< @/examples/snippets/cb_streamtubes_3d-render.f90{fortran}

<Plot name="cb_streamtubes_3d" png :width="960" :height="640" />

## Camera, SSAO, and 2×2 Supersampling (`scene3d_object`)

- **`sc%init(width, height, background, ssao, ssao_radius, ssao_strength, ssaa)`**: configures the canvas. Enable
  `ssao=.true.` for hemisphere ambient occlusion in vortex crevices and `ssaa=.true.` for 2×2 supersampled anti-aliasing
  on publication stills.
- **`sc%set_camera(position, focal, up, fov_deg, orthographic, ortho_scale)`**: perspective or orthographic camera with
  automatic near/far clipping planes.
- **Bit-exact OpenMP tiling:** 32×32 screen-space tiles are binned in ascending triangle order, guaranteeing **0 byte
  difference** across 1, 8, or 16 OpenMP threads.

## Pitfalls

- **Color range (`clim`) across transient frames:** Always pass explicit `clim=[vmin, vmax]` to `sc%add_isosurface` when
  rendering a time series or orbit so the colormap scale stays locked between frames.
- **Zero-triangle isosurfaces:** Check `iso%n_triangles > 0` if your `level` might exceed the peak vortex strength at
  early iterations.

**Next:** [3D slices, STL bodies, and composite publication scenes →](./02-slices-and-composite-scenes)
