---
title: 3D Slices, STL Bodies, Shadows, Wall Oil-Flow & Native HUD
---

# 2. 3D Slices, STL Bodies, Shadows, Wall Oil-Flow & Native HUD

**Goal:** Combine opaque CAD/STL bodies, axis-aligned and oblique 3D slices, order-independent translucent surfaces
(`K = 8` K-buffer), directional 3×3 PCF soft shadows, 3D aerodynamic wall $C_p$/$C_f$ & surface oil-flow ribbons, and
complete native 3D HUD overlays (`title`, `timestamp`, `colorbar`, `axes_box`, `triad`, `scalebar`).

## Complete Fortran Program

Save as `tut8_02_composite.f90` (reads `tut8_tgv.vti` from [Chapter 8.1](./01-isosurfaces-and-streamtubes)). It layers
an opaque triangulated sphere, a floor vorticity slice, a translucent oblique density slice, a translucent $Q$-criterion
isosurface, directional soft shadows, and the full 3D HUD into `tut8_02_composite.png`:

<<< @/examples/snippets/tut8_02_composite.f90{fortran}

<Plot name="tut8_02_composite" png :width="920" :height="600" />

### Building and running it

```bash
gfortran -O2 -I lib/mod tut8_02_composite.f90 lib/libforesight.a -o tut8_02_composite
./tut8_02_composite               # writes tut8_02_composite.png
```

## Complete Script Equivalent (`.gp`)

The same layered slices, translucent isosurface, 3×3 PCF soft shadows, bounding-box axes, triad, title, and colorbar
from a `.gp` script:

<<< @/examples/snippets/tut8_02_composite.gp{gp}

```bash
foresight tut8_02_composite.gp    # writes tut8_02_script.png
```

<Plot name="tut8_02_script" png :width="860" :height="540" />

## Order-Independent Translucency (`K = 8` K-Buffer) & Soft Shadows

Passing `opacity` in `(0, 1)` to `add_surface`, `add_isosurface`, `add_plane`, or `add_oblique` renders layered
translucent shells in exact front-to-back Porter–Duff order over opaque geometry with **zero draw-order sensitivity**
and **zero bleed-through** behind opaque surfaces. Enabling `sc%set_shadows(.true., size=1024, bias=0.004, strength=0.60)`
adds a slope-biased 3×3 PCF directional shadow map that grounds lifted wakes over floor slices:

<div class="fs-gallery">
  <Plot name="cb_3d_translucent" png :width="960" :height="640" caption="Nested translucent shells (opacity 0.22 / 0.48) and semi-transparent slice over opaque core" />
  <Plot name="cb_3d_shadows" png :width="960" :height="640" caption="3x3 PCF directional key-light shadows grounding a lifted vortex arch on a cividis floor slice" />
</div>

## 3D Aerodynamic Wall $C_p$ / $C_f$, Dunavant Loads & Surface Oil-Flow

`foresight_lic` computes wall pressure coefficient $C_p$, skin-friction magnitude $C_f$, wall shear vectors
$\boldsymbol{\tau}_w$, 3-point Dunavant surface-integrated lift/drag/moment loads (`integrate_surface_loads`), and
manifold-constrained surface oil-flow ribbons (`trace_surface_streamlines`) directly on any STL `surface_object`:

<<< @/examples/snippets/cb_3d_oilflow-oilflow.f90{fortran}

<Plot name="cb_3d_oilflow" png :width="960" :height="600" caption="Wall Cp distribution with manifold-constrained surface oil-flow ribbons, native 3D title, and colorbar" />

## Native 3D HUD & Multi-Layer Publication Composites

Every 3D render carries standalone publication overlays drawn with compiled-in vector fonts and anti-aliased SDF
strokes (zero need to embed in a 2D `figure_object` unless composing multi-panel plates):

| Method (`scene3d_object`) | Purpose |
|---|---|
| `set_title(text, corner=, font_size=, pill=)` | Title banner (`top-center`, `top-left`, `top-right`, `bottom-center`) |
| `set_timestamp(text= \| time=, unit=, corner=)` | Physical time / iteration readout pill |
| `add_colorbar(palette, clim, label=, position=, vertical=)` | Up to `MAX_COLORBARS3D = 4` stacked scalar colorbars |
| `set_axes_box(.true., xlabel=, ylabel=, zlabel=)` | 12-edge 3D wireframe bounding box with automatic outer silhouette ticks |
| `set_triad(.true., corner=, size_px=)` | Painter-sorted corner XYZ orientation triad |
| `set_scalebar(.true., length=, unit=, corner=)` | Focal-plane calibrated physical scale bar |

<div class="fs-gallery">
  <Plot name="cb_3d_annotated" png :width="960" :height="640" caption="Standalone 3D scene with axes box, triad, scale bar, native title, and colorbar" />
  <Plot name="cb_adam_3d_composite" png :width="1024" :height="620" caption="Multi-layer shock-sphere composite embedded in figure_object with dual colorbar pills" />
</div>

## Multi-View 3D Plates (`scene3d_grid_object` & `scene_grid` DSL)

To lay out orthographic front/top/side/isometric views or side-by-side solver comparisons with a single shared colorbar and global title banner, use `scene3d_grid_object` (or the `scene_grid { ... }` script block):

<<< @/examples/snippets/cb_3d_multiview-multiview_3d.f90{fortran}

<Plot name="cb_3d_multiview" png :width="1160" :height="740" caption="2x2 multi-view 3D plate (Isometric, Top XY, Side XZ, Downstream YZ) rendered by scene3d_grid_object with shared colorbar" />

## Why it works

- `add_plane` and `add_oblique` default to high ambient (`0.65`) and low specular (`0.05`) so slice colormaps stay
  faithful to their colorbar without harsh glare.
- Native 3D HUD elements compute ink contrast automatically against `scene%background` luminance, so the same scene
  code remains legible on both dark (`#0f172a`) and light (`#ffffff`) backgrounds.
- All K-buffer translucent fragments are sorted per pixel by linear view-space depth and interleaved seamlessly with
  direct volume raycasting when volumes are present.

## Try this

- Add a second colorbar (`call sc%add_colorbar(palette='cividis', clim=[0.0_R8P, 2.2_R8P], label='floor |omega|', position='bottom', vertical=.false.)`) to `tut8_02_composite.f90`.
- Change `background='#f8fafc'` to `'#0f172a'` — watch the axes box, ticks, title, timestamp, and colorbar pills flip
  automatically to light ink!
- Steer the shadow direction with `call sc%set_key_light([0.7_R8P, -0.4_R8P, 0.6_R8P])`.

## Pitfalls

- **Back-wall slice placement:** Offset floor/wall slices slightly inside or outside geometry bounds (`z_min + eps`) so
  coplanar faces never z-fight.
- **Shadow acne on large domains:** `shadow_bias` is expressed as a fraction of the scene diagonal (`0.004` default);
  if very thin plates self-shadow, nudge it to `0.006–0.008`.

Reference: [3D CFD & Rendering](/guide/cfd-3d), [Scene DSL Reference](/guide/scene-dsl).
**Next:** [Direct 3D volume raycasting (progressive 4-stage guide) →](./03-volume-raycasting)
