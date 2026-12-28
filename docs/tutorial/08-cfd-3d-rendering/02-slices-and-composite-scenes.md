---
title: 3D Slices, STL Bodies, and Composite Scenes
---

# 2. 3D Slices, STL Bodies, and Composite Scenes

**Goal:** Combine opaque CAD/STL immersed bodies, orthogonal and oblique 3D field slices, isosurfaces, and translucent
shock shells inside one headless 3D scene, then embed it in a `figure_object` with publication colorbar pills.

## Adding Opaque STL Bodies and 3D Slice Sheets

`scene3d_object` composites arbitrary mixes of triangle meshes in a single Z-buffered pass:

- **`sc%add_surface(surf, color, ambient, diffuse, specular, shininess)`** — opaque STL (`surface_object`) immersed body.
- **`sc%add_plane(plane, palette, clim)`** — converts any axis-aligned `mesh_plane` (`slice_field` or
  `slice_unstructured`) into a 3D colored sheet via `plane_to_mesh`.
- **`sc%add_oblique(oplane, palette, clim)`** — converts any arbitrary oblique cut (`slice_oblique_field` or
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

## Pitfalls

- **Back-wall slice placement:** Place orthogonal background slice planes slightly behind the geometry (e.g.
  `z = z_min + eps` and `y = y_max - eps`) so the Z-buffer never z-fights with the body or bounding planes.
- **High ambient on 3D slice sheets:** `add_plane` and `add_oblique` default to `ambient=0.65, diffuse=0.35, specular=0.05`
  so colormap values remain faithful to the colorbar without harsh specular glare.

**Next:** [Direct 3D volume raycasting and wedge cutaways →](./03-volume-raycasting)
