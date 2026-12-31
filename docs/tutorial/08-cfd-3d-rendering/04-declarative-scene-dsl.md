---
title: Declarative 3D Scene DSL
---

# 4. Declarative 3D Scene DSL (`scene { ... }`)

**Goal:** Render complete 3D CFD stills — STL bodies, structured/unstructured isosurfaces, exterior boundaries, slices,
oblique cuts, and translucent volumes — directly from a text script via `foresight scene.gp`, without writing or
recompiling Fortran.

## Complete `scene { ... }` Script

Place a `scene { ... }` block inside any `.gp` script and run it with `foresight scene.gp` (or call `run_scene_dsl` /
`build_scene_dsl` from Fortran):

```gnuplot
scene {
   size 1280 720
   background '#ffffff'
   ssao on radius 0.15 strength 0.55
   shadows on size 1024 strength 0.60
   ssaa on

   camera pos 10.5 -6.2 8.2 focal 3.14 3.14 3.14 up 0 0 1 fov 34

   # Opaque STL body
   surface 'body.stl' color '#5a5a5a' specular 0.4 shininess 40

   # Pre-extracted ParaView .vtp surface
   vtp 'wake_tubes.vtp' palette 'plasma' clim 0.0 2.5

   # Marching Cubes (structured .vti/.vtr/.vts/.vtkhdf/.h5) or Marching Tetrahedra (unstructured .vtu/.pvtu/.vtkhdf)
   isosurface mesh 'run.vtu' field 'q_criterion(u,v,w)' level 0.30 color_field 'helicity(u,v,w)' palette 'vik' clim -1 1

   # Exterior boundary of a 3D unstructured mesh
   boundary mesh 'run.vtu' field 'cp' palette 'viridis'

   # Axis-aligned and oblique 3D cut planes
   slice   mesh 'run.vtu' field 'vorticity(u,v,w)' axis z pos 0.05 palette 'inferno'
   oblique mesh 'run.vtu' field 'Mach' origin 0,0,0 normal 0,1,0.3 palette 'magma' clim 0 3.5

   # Translucent 3D volumes (up to 4 simultaneous overlapping volumes, FP32, self-shadows & HG scattering)
   key_light -0.75 0.50 0.45
   volume  mesh 'amr.vtkhdf' field 'grad(r)' palette 'magma' step 0.5 cutaway 90 fp32 range 0 1 vol_shadows on scattering 0.5
   volume  mesh 'amr.vtkhdf' field 'T' palette 'oslo' step 0.5 linear fp32 range 300 2400

   # 3D annotations: bounding-box axes, corner XYZ triad, focal-plane scale bar
   axes on xlabel 'x [m]' ylabel 'y [m]' zlabel 'z [m]'
   triad on corner bottom-left size 44
   scalebar on length 1.0 unit 'm' corner bottom-right

   output 'scene_3d.png'
}
```

## Directive Reference

| Directive | Arguments | Notes |
|---|---|---|
| `size` | `W H` | Output PNG dimensions in pixels |
| `background` / `bg` | `'#rrggbb'` or named color | Canvas background |
| `ssao` | `on\|off [radius R] [strength S]` | Screen-Space Ambient Occlusion |
| `shadows` / `shadow` | `on\|off [size N] [bias B] [strength S]` | Orthographic key-light shadow map with slope-scaled bias and 3×3 PCF soft filtering |
| `key_light` / `light` | `X Y Z` or `reset` | Override world-space key-light direction (pointing toward light) for shadows, shading, and HG scattering |
| `ssaa` | `on\|off` | 2×2 supersampling anti-aliasing |
| `camera` | `pos X Y Z focal X Y Z [up X Y Z] [fov DEG] [ortho [SCALE]]` | Perspective or orthographic projection |
| `surface` / `stl` | `'FILE' [color C] [ambient A] [diffuse D] [specular S] [shininess P] [opacity A]` | Triangulated STL surface (opaque or translucent) |
| `vtp` | `'FILE' [color C] [palette P] [clim LO HI] [specular S] [opacity A]` | VTK PolyData `.vtp` or `.vtkhdf` |
| `isosurface` / `iso` | `mesh 'FILE' field 'EXPR' level V [color_field 'E'] [palette P] [clim LO HI] [color C] [specular S] [opacity A]` | Auto-dispatches Marching Cubes (structured/AMR) or Marching Tetrahedra (unstructured) |
| `boundary` | `mesh 'FILE' [field 'EXPR'] [palette P] [clim LO HI] [color C] [specular S] [opacity A]` | Exterior boundary surface of a 3D unstructured mesh |
| `slice` | `mesh 'FILE' field 'EXPR' axis x\|y\|z pos P [palette PAL] [clim LO HI] [opacity A]` | Axis-aligned 3D colored sheet (structured & unstructured) |
| `oblique` | `mesh 'FILE' field 'EXPR' origin X,Y,Z normal NX,NY,NZ [palette PAL] [clim LO HI] [opacity A]` | Arbitrary oblique 3D sheet (structured & unstructured) |
| `volume` | `mesh 'FILE' field 'EXPR' [palette PAL] [spacing S] [step DS] [cutaway [ANG]] [linear] [fp32] [range LO HI] [vol_shadows on\|off] [shadow_strength S] [scattering G] [shade on\|off]` | Direct 3D volume raycasting (up to 4 overlapping volumes per scene) with Z-buffer interop, FP32 mode, 3D `T_light` shadows, and HG scattering |
| `axes` / `axes_box` | `on\|off [xlabel X] [ylabel Y] [zlabel Z] [color C] [ticks on\|off] [bounds X0,Y0,Z0,X1,Y1,Z1]` | 3D bounding-box wireframe axes with automatic ticks |
| `triad` | `on\|off [corner bottom-left\|bottom-right\|top-left\|top-right] [size PX]` | Painter-sorted corner XYZ orientation triad gizmo |
| `scalebar` | `on\|off [length L] [unit U] [corner bottom-right\|...] [color C]` | Focal-plane calibrated physical scale bar |
| `output` / `save` | `'FILE.png'` | Renders and writes standalone PNG |

## Combining `scene { ... }` with CLI Batch Flags

The same `.gp` scene script drives 360° camera orbits and transient checkpoint animations directly from the command
line without editing a single line of Fortran:

```bash
foresight --orbit 72,22 --out-dir frames --encode orbit.mp4 --fps 30 scene.gp
```

## Pitfalls

- **Quoting expressions with spaces or commas:** Always quote `field 'q_criterion(u,v,w)'` and file paths inside
  `scene { ... }` so commas inside expressions are not split as directive delimiters.
- **Missing `output`:** `run_scene_dsl` returns a non-zero error if no `output 'file.png'` directive is present;
  `build_scene_dsl` (used by `render_orbit`) intentionally parses the scene without writing immediately so it can
  re-render the same geometry across hundreds of camera angles.

**Next:** [Tutorial 9: Batch Animations, OpenMP, and MPI HPC →](/tutorial/09-batch-hpc/01-camera-orbits)
