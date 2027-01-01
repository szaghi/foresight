---
title: 3D Isosurfaces, Edges, Clip Planes, Glyphs, and Streamtubes
---

# 1. 3D Isosurfaces, Edges, Clip Planes, Glyphs, and Streamtubes

**Goal:** Build your first complete headless 3D CFD visualization in pure Fortran and in a declarative `.gp` script —
no ParaView, no Python, no OpenGL/EGL — extracting Marching Cubes $Q$-criterion isosurfaces, overlaying anti-aliased
mesh edges, slicing open the flow with a 3D clip plane, placing 3D velocity glyphs, and sweeping twist-free
Bishop-frame streamtubes.

```mermaid
flowchart LR
   M["3D Mesh<br/>.vti / .vtkhdf / XH5F / .vtu"] --> ISO["isosurface_object<br/>Marching Cubes / Tets"]
   M --> GL["mesh_sample_glyphs<br/>3D arrows / cones / spheres"]
   M --> ST["mesh_streamlines_3d<br/>→ streamlines_to_tubes"]
   ISO & GL & ST --> SC["scene3d_object<br/>Camera + SSAO + Clip + HUD"]
   SC --> OUT["PNG (CPU OpenMP / GPU)<br/>or WebGL HTML"]
```

## Complete Fortran Program

Save as `tut8_01_scene3d.f90`. It builds a 3D Taylor–Green vortex dataset, writes `tut8_tgv.vti` (reused across the
rest of Tutorial 8), extracts a $Q$-criterion isosurface colored by speed, samples strided 3D arrow glyphs, enables a
geometric half-space clip plane and surface-with-edges wireframe overlay, attaches a native 3D title, colorbar, and
triad, and renders `tut8_01_iso.png`:

<<< @/examples/snippets/tut8_01_scene3d.f90{fortran}

<Plot name="tut8_01_iso" png :width="900" :height="580" />

### Building and running it

```bash
fobis build --mode foresight-static-gnu
gfortran -O2 -I lib/mod tut8_01_scene3d.f90 lib/libforesight.a -o tut8_01_scene3d
./tut8_01_scene3d                 # writes tut8_tgv.vti and tut8_01_iso.png
```

## Complete Script Equivalent (`.gp`)

The exact same clipped isosurface with edges, 3D arrow glyphs, title, colorbar, and triad runs straight from a `.gp`
script with zero Fortran compilation:

<<< @/examples/snippets/tut8_01_iso.gp{gp}

```bash
foresight tut8_01_iso.gp          # writes tut8_01_script.png
```

<Plot name="tut8_01_script" png :width="860" :height="540" />

## Camera Coordinate System & Projection

`sc%set_camera(position, focal, up, fov_deg, orthographic, ortho_scale)` builds an orthonormal right-handed basis
`(right, cam_up, forward)` with automatic near/far clip planes (`1e-3 * dist` to `1e3 * dist`):

- **`position(3)`**: camera eye coordinates in physical world space.
- **`focal(3)`**: world point the camera looks at (usually the centroid of your CFD body or vortex region).
- **`up(3)`**: world vertical hint (default `[0, 0, 1]`, z-up).
- **`fov_deg`**: vertical field of view in degrees (default `30°`; `25–35°` avoids wide-angle distortion on technical
  geometries).
- **`orthographic=.true.`**: switches to parallel engineering projection (optional `ortho_scale` sets vertical
  half-height in world units).

## Blinn–Phong Materials, SSAO, Edges, Clip Planes & 3D Glyphs

| Parameter | Default | Role |
|---|---|---|
| `ambient`, `diffuse`, `specular`, `shininess` | `0.28, 0.68, 0.25, 32` | Studio 3-point Blinn–Phong lighting (key + fill + rim) |
| `ssao`, `ssao_radius`, `ssao_strength` | `.true., auto, 0.55` | Deterministic 12-tap hemisphere ambient occlusion in vortex crevices |
| `ssaa` | `.false.` | 2×2 supersampled anti-aliasing (4× pixel count, crisp publication stills) |
| `edges`, `edge_color`, `edge_width` | `.false., #14141a, 1.0` | Screen-space anti-aliased barycentric wireframe edge overlay |
| `sc%set_clip_plane(origin, normal)` | off | Keeps half-space `(p - origin) · normal >= 0` on **all** meshes, shadows, and volumes |
| `sc%add_glyphs(pts, vecs, kind=, scale=)` | `kind='arrow'` | Instanced 3D `'arrow'`, `'cone'`, or `'sphere'` glyphs colored by vector magnitude or scalar |

<Plot name="cb_3d_clip_glyphs" png :width="960" :height="640" caption="Cookbook example: clipped Q-isosurface with edges, cividis floor slice, and 3D velocity glyphs" />

## 3D RK4 Streamlines & Bishop-Frame Streamtubes

`trace_streamlines_3d`, `mesh_streamlines_3d`, and `trace_unstructured_streamlines_3d` integrate arc-length RK4
streamlines with per-point speed `s(:)`. `streamlines_to_tubes` sweeps each curve into a twist-free parallel-transport
(Bishop-frame) `isosurface_object` ready for `sc%add_isosurface` (or VTK `.vtp` export via `iso%write_vtp`):

<<< @/examples/snippets/cb_streamtubes_3d-render.f90{fortran}

<Plot name="cb_streamtubes_3d" png :width="960" :height="640" />

## Why it works

- `isosurface_object%extract_mesh` runs slab-streaming Marching Cubes across all AMR blocks with $O(N^2)$ edge
  deduplication, smooth gradient normals $-\nabla f/\|\nabla f\|$, and deterministic ascending-block OpenMP merging.
- `scene3d_object` bins projected triangles into 32×32 screen tiles in ascending `(mesh, triangle)` order, guaranteeing
  **0-byte difference** between 1, 4, and 16 OpenMP threads.
- `set_clip_plane` applies Sutherland–Hodgman polygon clipping before near-plane projection and analytical ray-interval
  clipping inside volume raycasters, so meshes, shadows, and volumes slice identically.

## Try this

- Flip the sign of `normal=[-1.0_R8P, 0.3_R8P, 0.0_R8P]` in `tut8_01_scene3d.f90` to inspect the opposite half of the
  vortex lattice, or call `call sc%clear_clip_plane()` to reveal the whole box.
- Change `kind='arrow'` to `kind='cone'` or `kind='sphere'` in `sc%add_glyphs`.
- Export the extracted surface to ParaView with `call q_iso%write_vtp('q_vortices.vtp', ios, msg, format='binary')`.

## Pitfalls

- **Lock `clim` across orbits/transients:** Always pass explicit `clim=[vmin, vmax]` to `add_isosurface` and
  `add_colorbar` so color scales never jump between frames.
- **Check `iso%n_triangles > 0`:** When an isosurface threshold exceeds the peak field value at early solver steps,
  `extract_mesh` returns an empty mesh cleanly (`n_triangles == 0`).

Reference: [3D CFD & Rendering](/guide/cfd-3d), [Scene DSL Reference](/guide/scene-dsl).
**Next:** [3D slices, STL bodies, shadows, wall $C_p$/oil-flow & native HUD →](./02-slices-and-composite-scenes)
