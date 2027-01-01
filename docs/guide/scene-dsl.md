---
title: Declarative 3D Scene DSL (scene { ... })
---

# Declarative 3D Scene DSL (`scene { ... }`)

`foresight_scene_dsl` lets you render complete 3D CFD stills, interactive WebGL HTML pages, and 360° camera orbits
directly from a `.gp` text script via `foresight scene.gp` (or from Fortran via `run_scene_dsl` / `build_scene_dsl`)
with zero Fortran recompilation.

For a progressive, step-by-step walkthrough from a 5-line script to a multi-layer scene, see
[Tutorial 8.4: Declarative 3D Scene DSL](/tutorial/08-cfd-3d-rendering/04-declarative-scene-dsl).

## Syntax Rules

- Wrap directives in `scene { ... }` inside any `.gp` script (or pass the inner body directly to `run_scene_dsl`).
- Statements are separated by newlines or `;`. Comments start with `#`.
- Commas and whitespace both delimit tokens outside quotes; **always quote expressions containing commas or spaces**
  (e.g. `field 'q_criterion(u,v,w)'`, `title 'Mach 3.0 Bow Shock'`).
- File paths auto-dispatch structured VTK (`.vti`, `.vtr`, `.vts`, `.vtm`, `.vthb`, `.vtkhdf`), MOTIOn/ADAM HDF5
  (`.h5`), and unstructured VTK (`.vtu`, `.pvtu`, `.vtkhdf`).

## Complete Directive Reference

### Canvas, Lighting, Shadows & Clip Plane

| Directive | Syntax | Description |
|---|---|---|
| `size` | `size W H` | Output image resolution in pixels (default `1280 720`). |
| `background` / `bg` | `background '#rrggbb'` | Canvas background hex or named color (default `'#ffffff'`). |
| `camera` | `camera pos X Y Z focal FX FY FZ [up UX UY UZ] [fov DEG] [ortho [SCALE]]` | Perspective or orthographic 3D camera. |
| `ssao` | `ssao on\|off [radius R] [strength S]` | Deterministic 12-tap hemisphere Screen-Space Ambient Occlusion. |
| `ssaa` | `ssaa on\|off` | 2×2 supersampling anti-aliasing. |
| `key_light` / `light` | `key_light X Y Z` or `key_light reset` | World-space unit direction pointing toward the key light (shared by shading, shadows, `T_light`, and HG scattering). |
| `shadows` / `shadow` | `shadows on\|off [size N] [bias B] [strength S]` | Orthographic key-light shadow map with slope-scaled bias and 3×3 PCF soft filtering. |
| `clip` / `clip_plane` | `clip origin X Y Z normal NX NY NZ` or `clip off` | Geometric half-space clip plane keeping `(p - origin) · normal >= 0` across all meshes, shadow maps, and volumes. |

### Geometry & Flow Primitives

| Directive | Syntax | Description |
|---|---|---|
| `surface` / `stl` | `surface 'body.stl' [color C] [ambient A] [diffuse D] [specular S] [shininess P] [opacity A] [edges] [edge_color C] [edge_width W]` | Opaque or translucent STL surface with optional screen-space wireframe edges. |
| `vtp` | `vtp 'mesh.vtp' [palette P] [clim LO HI] [color C] [specular S] [opacity A] [edges] [edge_color C] [edge_width W]` | Pre-extracted VTK PolyData (`.vtp` / `.vtkhdf`). |
| `isosurface` / `iso` | `isosurface mesh 'FILE' field 'EXPR' level V [color_field 'E'] [palette P] [clim LO HI] [color C] [specular S] [opacity A] [edges] [edge_color C] [edge_width W]` | Marching Cubes (structured/AMR) or watertight Marching Tetrahedra (unstructured) 3D isosurface. |
| `boundary` | `boundary mesh 'FILE.vtu' [field 'EXPR'] [palette P] [clim LO HI] [color C] [specular S] [opacity A] [edges] [edge_color C] [edge_width W]` | Outward-oriented exterior boundary surface of a 3D unstructured mesh. |
| `slice` | `slice mesh 'FILE' field 'EXPR' axis x\|y\|z pos P [palette P] [clim LO HI] [opacity A] [edges] [edge_color C] [edge_width W]` | Axis-aligned 3D colored slice sheet (structured or unstructured). |
| `oblique` | `oblique mesh 'FILE' field 'EXPR' origin X Y Z normal NX NY NZ [palette P] [clim LO HI] [opacity A] [edges] [edge_color C] [edge_width W]` | Arbitrary oblique 3D colored slice sheet (structured or unstructured). |
| `streamtubes` | `streamtubes mesh 'FILE' [u 'u' v 'v' w 'w'] [rake X0 Y0 Z0 X1 Y1 Z1 N \| seed X Y Z] [radius R] [sides N] [step DS] [max_steps N] [direction forward\|backward\|both] [palette P] [clim LO HI] [color C] [opacity A]` | 3D RK4 streamlines swept into twist-free Bishop-frame streamtubes (structured or unstructured). |
| `glyphs` | `glyphs mesh 'FILE' [u 'u' v 'v' w 'w'] [stride S] [kind arrow\|cone\|sphere] [scale L] [radius R] [color_field 'E'] [palette P] [clim LO HI] [color C] [opacity A]` | Stride-sampled 3D arrow, cone, or sphere vector glyphs colored by speed or `color_field`. |
| `wall_cp` / `wall_cf` | `wall_cp surface 'body.stl' mesh 'flow.vti' [p_field 'p'] [u 'u' v 'v' w 'w'] [p_inf P0] [q_inf Q0] [mu MU] [dn DN] [field cp\|cf] [palette 'vik'] [clim LO HI] [edges] [opacity A]` | Samples pressure/velocity off an STL wall and colors the body by wall $C_p$ or skin friction $C_f$. |
| `oilflow` | `oilflow surface 'body.stl' mesh 'flow.vti' [u 'u' v 'v' w 'w'] [dn DN] [seeds N] [step DS] [max_steps N] [width W] [offset D] [direction both] [color '#f7f3e3'] [opacity A]` | Manifold-constrained 3D surface oil-flow ribbons integrated along tangent wall shear. |

### Volumes & Curved-Ray Optics

| Directive | Syntax | Description |
|---|---|---|
| `volume` | `volume mesh 'FILE' field 'EXPR' [palette P] [spacing S] [step DS] [cutaway [ANG]] [linear] [fp32] [range LO HI] [vol_shadows on\|off] [shadow_strength S] [scattering G] [shade on\|off] [amr_level L] [grad_opacity W] [grad_scale S]` | Direct 3D volume raycasting (up to 4 overlapping volumes per scene) with Z-buffer interop, FP32 mode, `T_light` self-shadows, Henyey–Greenstein scattering, AMR level masking, and gradient-magnitude opacity modulation. |
| `optical_raytrace` | `optical_raytrace mesh 'FILE' field 'EXPR' [origin X Y Z] [dir DX DY DZ] [up UX UY UZ] [width W] [height H] [nu NU] [nv NV] [spacing S] [gd K] [ref R0] [step DS] [screen L] [standoff L] [paraxial] [mode irradiance\|schlieren\|interferogram\|bos] [palette 'inferno'] output 'out.png'` | Nonlinear RK4 Gladstone–Dale curved-ray (or oblique paraxial) 3D optical integration. |

### 3D Annotations, Native HUD & Output

| Directive | Syntax | Description |
|---|---|---|
| `axes` / `axes_box` | `axes on\|off [xlabel X] [ylabel Y] [zlabel Z] [color C] [font PX] [ticks on\|off] [bounds X0 Y0 Z0 X1 Y1 Z1]` | 12-edge 3D bounding-box wireframe axes with automatic outer-silhouette ticks. |
| `triad` | `triad on\|off [corner bottom-left\|bottom-right\|top-left\|top-right] [size PX]` | Painter-sorted corner XYZ orientation triad gizmo. |
| `scalebar` | `scalebar on\|off [length L] [unit U] [corner bottom-right\|...] [color C]` | Focal-plane calibrated physical scale bar. |
| `title` | `title 'TEXT' [corner top-center\|top-left\|top-right\|bottom-center] [color C] [size PX] [pill on\|off]` | Native 3D HUD title banner (`title off` to disable). |
| `timestamp` | `timestamp 't = 1.25 s' [corner top-right\|top-left\|bottom-right\|bottom-left] [color C] [size PX] [pill on\|off]` | Native 3D HUD physical-time / iteration pill (`timestamp off` to disable). |
| `colorbar` / `cbar` | `colorbar palette P clim LO HI [label L] [position right\|left\|bottom\|top\|bottom-right\|...] [vertical\|horizontal] [color C] [font PX] [length FRAC] [thickness PX] [pill on\|off]` | Up to 4 native 3D scalar colorbars with automatic `linear_ticks` (`colorbar clear` to reset). |
| `output` / `save` | `output 'scene.png'` or `output 'scene.html'` | Renders and writes a standalone PNG or self-contained interactive WebGL HTML viewer. |

## Multi-View `scene_grid { ... }` DSL

Compose a `rows × cols` grid of independent 3D viewports with shared title, panel borders, per-panel labels, and unobstructed shared colorbars directly from `.gp` scripts (`run_scene_grid_dsl`):

```gnuplot
scene_grid {
  rows 2 cols 2
  size 1160 740
  background "#0f172a"
  title "Multi-View 3D Wake"
  gap 4
  colorbar plasma 0.4 1.2 "u / U_inf" position right
  panel 1 1 label "(a) Isometric" {
    background "#0f172a"
    camera pos 4.6 -3.4 2.2 focal 1.1 0 0 up 0 0 1 fov 28
    isosurface mesh "wake.vti" field "Q" level 0.45 color_field "u" palette plasma clim 0.4 1.2
  }
  panel 1 2 label "(b) Top (XY)" {
    background "#0f172a"
    camera pos 1.1 0 5.4 focal 1.1 0 0 up 0 1 0 fov 28
    isosurface mesh "wake.vti" field "Q" level 0.45 color_field "u" palette plasma clim 0.4 1.2
  }
  output "wake_2x2.png"
}
```

Every `panel r c [label '...'] { ... }` block accepts the full `scene { ... }` directive grammar above.
