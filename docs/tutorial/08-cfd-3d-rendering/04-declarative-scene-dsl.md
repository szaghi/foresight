---
title: Declarative 3D Scene DSL
---

# 4. Declarative 3D Scene DSL (`scene { ... }`)

**Goal:** Drive every feature of `foresight`'s 3D rendering engine — STL bodies, structured/unstructured isosurfaces
with edges, clip planes, streamtubes, 3D vector glyphs, wall $C_p$/$C_f$ & surface oil-flow, slices, multi-volumes,
curved-ray optics, shadows, native HUD, and interactive WebGL HTML — from a plain-text `.gp` script without writing
or recompiling Fortran.

## Complete Runnable `scene { ... }` Script

Save as `tut8_04_dsl.gp` (reads `tut8_tgv.vti` from [Chapter 8.1](./01-isosurfaces-and-streamtubes)) and run with
`foresight tut8_04_dsl.gp`:

<<< @/examples/snippets/tut8_04_dsl.gp{gp}

```bash
foresight tut8_04_dsl.gp          # writes tut8_04_dsl.png
```

<Plot name="tut8_04_dsl" png :width="900" :height="560" />

## Building a `scene { ... }` Block Step by Step

1. **Canvas & lighting:** Set `size W H`, `background '#rrggbb'`, `ssao on`, `shadows on`, and optional `ssaa on` or
   `key_light X Y Z`.
2. **Camera & optional clip plane:** Specify `camera pos X,Y,Z focal X,Y,Z up 0,0,1 fov 33` (or copy the exact string
   from the [Interactive 3D WebGL Viewer](./05-interactive-3d-html)!), and optionally `clip origin X,Y,Z normal NX,NY,NZ`.
3. **Add 3D primitives:** Combine any number of `surface`, `vtp`, `isosurface` (with `edges on`), `boundary`, `slice`,
   `oblique`, `streamtubes`, `glyphs`, `wall_cp` / `wall_cf`, `oilflow`, and up to 4 `volume` layers (with `fp32`,
   `grad_opacity`, `amr_level`, `vol_shadows on`, `scattering`).
4. **Add native HUD:** Attach `title`, `timestamp`, up to 4 `colorbar` bars, `axes`, `triad`, and `scalebar`.
5. **Choose output format:** `output 'scene.png'` renders a headless CPU/GPU PNG; `output 'scene.html'` exports a
   self-contained zero-CDN WebGL interactive 3D page!

## Calling the DSL from Fortran (`run_scene_dsl` / `build_scene_dsl`)

You can also evaluate any `scene { ... }` text inside a Fortran solver or post-processor:

```fortran
use foresight, only : I4P, run_scene_dsl
character(len=:), allocatable :: msg
integer(I4P)                  :: ios

call run_scene_dsl(scene_text, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
```

Or use `build_scene_dsl(scene_text, sc, ...)` to parse geometry once into a `scene3d_object` and then sweep it through
a 360° camera orbit (`render_orbit`) — which is exactly what the CLI flag below does automatically:

```bash
foresight --orbit 36,22 --out-dir frames --encode orbit.gif --fps 12 tut8_04_dsl.gp
```

## Quick Directive Map

For the complete grammar, every keyword, and default values, see the dedicated
[Scene DSL Reference (`/guide/scene-dsl`)](/guide/scene-dsl).

| Group | Directives |
|---|---|
| Canvas & Camera | `size`, `background`, `camera`, `ssao`, `ssaa`, `shadows`, `key_light`, `clip` |
| Meshes & Flow | `surface`, `vtp`, `isosurface`, `boundary`, `slice`, `oblique`, `streamtubes`, `glyphs`, `wall_cp`, `wall_cf`, `oilflow` |
| Volumes & Optics | `volume` (up to 4, `fp32`, `cutaway`, `amr_level`, `grad_opacity`, `vol_shadows`, `scattering`), `optical_raytrace` |
| Native 3D HUD | `title`, `timestamp`, `colorbar` (up to 4), `axes`, `triad`, `scalebar` |
| Output | `output 'file.png'` or `output 'file.html'` |

## Why it works

- `foresight_scene_dsl` auto-dispatches structured (`.vti`/`.vtr`/`.vts`/`.vtm`/`.vtkhdf`/XH5F) and unstructured
  (`.vtu`/`.pvtu`/`.vtkhdf`) files transparently for `isosurface`, `slice`, and `oblique`.
- The exact same script renders static high-res PNGs, interactive WebGL HTML previews, and 360° animated orbits
  (`.gif`, `.apng`, or `.mp4`) with zero code changes.

## Try this

- Change `output 'tut8_04_dsl.png'` in `tut8_04_dsl.gp` to `output 'tut8_04_dsl.html'` and open it directly in your
  browser to orbit and slice the scene interactively.
- Add `clip origin 3.1416,3.1416,3.1416 normal 1,0,0` to cut open the Taylor–Green vortices cleanly.
- Add `--orbit 24,25 --encode tgv_orbit.gif --fps 12` on the command line to render a zero-`ffmpeg` animated GIF orbit!

## Pitfalls

- **Quote expressions containing commas or spaces:** Always write `field 'q_criterion(u,v,w)'` in quotes so commas
  inside the expression are not split as separate tokens.
- **Vectors as comma-separated triples or 3 tokens:** Both `pos 13.0,-10.8,8.0` and `pos 13.0 -10.8 8.0` are accepted;
  consistent comma triples make long lines easier to scan.

Reference: [Scene DSL Reference](/guide/scene-dsl), [3D CFD & Rendering](/guide/cfd-3d).
**Next:** [Interactive zero-CDN WebGL 3D HTML viewer →](./05-interactive-3d-html)
