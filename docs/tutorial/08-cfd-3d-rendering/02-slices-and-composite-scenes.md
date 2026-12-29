---
title: 3D Slices, STL Bodies, and Composite Scenes
---

# 2. 3D Slices, STL Bodies, and Composite Scenes

**Goal:** Combine opaque CAD/STL immersed bodies, orthogonal and oblique 3D field slices, isosurfaces, and translucent
shock shells inside one headless 3D scene, then embed it in a `figure_object` with publication colorbar pills.

## Adding Opaque STL Bodies and 3D Slice Sheets

`scene3d_object` composites arbitrary mixes of triangle meshes in a single Z-buffered pass:

- **`sc%add_surface(surf, color, ambient, diffuse, specular, shininess, opacity)`** — STL (`surface_object`) immersed body (opaque by default, or alpha-blended when `opacity < 1.0`).
- **`sc%add_isosurface(iso, ..., opacity)`** — solid or scalar-colored isosurface, optionally translucent via the deterministic per-tile K-buffer (`K = 8` sorted fragments per pixel, depth-interleaved with volume raycasting).
- **`sc%add_plane(plane, palette, clim, opacity)`** — converts any axis-aligned `mesh_plane` (`slice_field` or
  `slice_unstructured`) into a 3D colored sheet via `plane_to_mesh`.
- **`sc%add_oblique(oplane, palette, clim, opacity)`** — converts any arbitrary oblique cut (`slice_oblique_field` or
  `slice_oblique_unstructured`) into a 3D colored sheet via `oblique_to_mesh`.
- **`sc%embed_in_figure(fig)`** — renders the 3D scene and embeds it directly into a `figure_object` panel so you can
  overlay `plate_colorbar_pill`, titles, and callout annotations.

## Multi-Layer 3D Shock-Sphere Composite with Dual Colorbars

Inspired by ADAM's `3D-view-11`, this program layers an opaque metallic sphere, translucent bow-shock volume shells,
and two orthogonal back-wall slices (floor schlieren in `magma` and rear wall temperature in `vik`), then embeds the
render in `figure_object` with dual translucent colorbar pills:

<<< @/examples/snippets/cb_adam_3d_composite-render.f90{fortran}

<Plot name="cb_adam_3d_composite" png :width="1024" :height="620" />

## Turbulent Q-Criterion Wake Behind an Opaque STL Body

Combining a real triangulated CAD body (`body.stl`) with a 3D $Q$-criterion wake isosurface colored by helicity gives
instant 3D flow topology on the CPU (rendered in `30 ms` at `1280×720` on 8 OpenMP threads):

<Plot name="fig-259-3d-q-wake" png :width="1280" :height="720" />

## Nested Translucent Isosurfaces and Semi-Transparent Slices

Passing `opacity` in `(0, 1)` to `add_isosurface`, `add_surface`, `add_plane`, or `add_oblique` renders layered
translucent shells in exact front-to-back Porter–Duff order over opaque bodies (draw-order independent, 0 bleed-through
behind opaque surfaces):

<<< @/examples/snippets/cb_3d_translucent-translucent.f90{fortran}

<Plot name="cb_3d_translucent" png :width="960" :height="640" />

## Directional Key-Light Soft Shadows

Enable orthographic key-light shadow mapping with `sc%set_shadows(.true., size=1024, bias=0.004_R8P, strength=0.68_R8P)`
(or `shadows on size 1024 strength 0.68` in `scene { ... }`). The shadow pass uses slope-scaled normal bias (zero
flat-surface shadow acne) and 3×3 PCF filtering to ground lifted vortex arches, wakes, and immersed bodies over floor
slices:

<<< @/examples/snippets/cb_3d_shadows-shadows.f90{fortran}

<Plot name="cb_3d_shadows" png :width="960" :height="640" />

## 3D Bounding-Box Axes, XYZ Triad Gizmo, and Physical Scale Bar

Make standalone 3D renders publication-ready without post-editing by enabling `set_axes_box` (12-edge bounding-box
wireframe with auto-selected outer silhouette ticks from `foresight_ticks`), `set_triad` (painter-sorted corner XYZ
orientation gizmo), and `set_scalebar` (focal-plane calibrated physical scale bar):

<<< @/examples/snippets/cb_3d_annotated-annotate.f90{fortran}

<Plot name="cb_3d_annotated" png :width="960" :height="640" />

## Pitfalls

- **Back-wall slice placement:** Place orthogonal background slice planes slightly behind the geometry (e.g.
  `z = z_min + eps` and `y = y_max - eps`) so the Z-buffer never z-fights with the body or bounding planes.
- **High ambient on 3D slice sheets:** `add_plane` and `add_oblique` default to `ambient=0.65, diffuse=0.35, specular=0.05`
  so colormap values remain faithful to the colorbar without harsh specular glare.

**Next:** [Direct 3D volume raycasting and wedge cutaways →](./03-volume-raycasting)
