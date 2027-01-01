---
title: Interactive Zero-CDN WebGL 3D HTML Viewer
---

# 5. Interactive Zero-CDN WebGL 3D HTML Viewer

**Goal:** Export any `scene3d_object` to a single self-contained HTML5 + WebGL file (`sc%save('scene.html')` or
`scene { output 'scene.html' }`) that opens offline straight from disk (`file://`) — orbit, pan, zoom, scrub a
real-time hardware 3D clip plane, toggle wireframe edges, and copy exact camera coordinates straight back into your
headless PNG/orbit scripts.

```mermaid
flowchart LR
   A["Explore in Browser<br/>sc%save('preview.html')"] --> B["Orbit / Pan / Zoom /<br/>Clip Slider / Presets"]
   B --> C["Click 'Copy camera'<br/>camera pos ... focal ... up ... fov ..."]
   C --> D["Paste into scene.gp<br/>or Fortran set_camera()"]
   D --> E["Headless High-Res PNG /<br/>360° Orbit / MPI Batch"]
```

## Complete Fortran Program

Save as `cb_3d_interactive.f90`. Calling `sc%save('cb_3d_interactive.png', ...)` and
`sc%save('cb_3d_interactive.html', ...)` on the **exact same `scene3d_object`** exports both a static publication PNG
and an interactive zero-CDN WebGL page:

<<< @/examples/snippets/cb_3d_interactive.f90{fortran}

<Plot name="cb_3d_interactive" png :width="960" :height="600" caption="Static PNG render of cb_3d_interactive — click the link below to open the live WebGL 3D HTML page" />

Open the live standalone WebGL page directly: **[`cb_3d_interactive.html`](/examples/cb_3d_interactive.html)** (works
100% offline with zero CDN dependencies).

### Building and running it

```bash
gfortran -O2 -I lib/mod cb_3d_interactive.f90 lib/libforesight.a -o cb_3d_interactive
./cb_3d_interactive               # writes cb_3d_interactive.png and cb_3d_interactive.html
```

## Complete Script Equivalent (`.gp`)

Exporting interactive 3D HTML from `scene { ... }` requires only changing the output file extension to `.html`:

<<< @/examples/snippets/tut8_05_html.gp{gp}

```bash
foresight tut8_05_html.gp         # writes tut8_05_interactive.html
```

Open the generated page: **[`tut8_05_interactive.html`](/examples/tut8_05_interactive.html)**.

## Synchronized Multi-Viewport 3D WebGL Grid (`scene3d_grid_object`)

Calling `call sg%save('cb_3d_multiview.html', ios, msg)` on a `rows × cols` `scene3d_grid_object` (or `output 'plate.html'` inside `scene_grid { ... }`) exports all panels into a **single WebGL context** using `gl.scissor` and `gl.viewport` with a **Link Cameras (`L`)** toggle (dragging or zooming any panel orbits/pans/zooms all panels together, or unlinks to inspect one active panel independently):

Open the live 2×2 synchronized multi-view WebGL plate: **[`cb_3d_multiview.html`](/examples/cb_3d_multiview.html)**.

## Interactive Controls & HUD Features

| Control | Action |
|---|---|
| **Left drag** | Spherical orbit around focal point |
| **Right drag** (or **Shift + Left drag**) | Pan focal point in camera plane |
| **Mouse wheel** | Smooth dolly zoom |
| **`+X`, `-X`, `+Y`, `-Y`, `+Z`, `-Z`, `Iso`, `Reset`** | Engineering view presets (`R` key resets to Fortran camera) |
| **`Edges` (`E` key)** | Overlay triangle wireframe edges with polygon offset (zero z-fighting) |
| **`Persp` / `Ortho`** | Toggle perspective and orthographic projection |
| **Clip plane (`Off` / `X` / `Y` / `Z` + `Flip` + slider)** | Real-time hardware WebGL fragment clip plane across all meshes |
| **`Copy camera`** | Copies exact `camera pos ... focal ... up ... fov ...` line ready for `scene { ... }` |
| **`PNG`** | Downloads current WebGL canvas as `scene3d.png` |

## Why it works

- `foresight_render3d_html` packs every mesh's FP32 vertex positions and smooth normals, LUT-baked 8-bit RGB vertex
  colors, and Uint16 (or Uint32 for `> 65,535` vertices) triangle indices into compact base64 JSON blocks inside a
  single HTML file — zero `Three.js`, zero external `<script src>`, zero network requests.
- Two-sided Blinn–Phong key/fill/rim lighting matches `scene3d_object`'s CPU rasterizer, and translucent meshes
  (`opacity < 1`) render in a dedicated alpha-blended pass after opaque geometry.
- The HTML output is 100% deterministic (zero random IDs or timestamps), so repeated runs write byte-identical files.

## Try this

- Open [`cb_3d_interactive.html`](/examples/cb_3d_interactive.html), enable the **X** clip plane, drag the slider
  through the helical vortex tubes, press **E** to inspect the Marching Cubes triangulation, and click **Copy camera**.
- Paste the copied `camera pos ...` line straight into `tut8_04_dsl.gp` and re-run `foresight tut8_04_dsl.gp` to render
  a matching high-resolution `ssaa on` PNG with SSAO and soft shadows!
- Add `call sc%set_clip_plane(origin=[1.0_R8P, 0.0_R8P, 0.0_R8P], normal=[1.0_R8P, 0.0_R8P, 0.0_R8P])` before saving
  `.html` — the WebGL viewer initializes its clip slider to that exact plane automatically.

## Pitfalls

- **Direct volume raycasting in HTML:** WebGL HTML renders all triangle meshes (STL, isosurfaces, streamtubes, slices,
  glyphs, wall $C_p$/oil-flow) with full hardware shading, while attached `add_volume` grids are displayed as orange
  wireframe AABB bounding boxes with an informational badge — export `.png` for full Beer–Lambert volume raycasting.
- **Mesh size for browser smoothness:** Browser WebGL handles up to ~1–2M triangles comfortably; for very dense AMR
  isosurfaces (`> 5M` triangles), keep the HTML preview at coarser stride/resolution to find the camera angle, then
  render the full-resolution dataset headlessly to `.png`.

Reference: [Interactive Viewer](/guide/viewer),
[Output Formats](/guide/output-formats).
**Next:** [Tutorial 9: Batch Animations, OpenMP & MPI HPC →](/tutorial/09-batch-hpc/01-camera-orbits)
