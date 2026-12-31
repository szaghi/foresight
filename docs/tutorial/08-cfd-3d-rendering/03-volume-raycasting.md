---
title: Direct 3D Volume Raycasting and Wedge Cutaways
---

# 3. Direct 3D Volume Raycasting and Wedge Cutaways

**Goal:** Prepare 3D AMR shock volumes (`volume_object`), configure piecewise and Gaussian-band transfer functions
(`transfer_function_object`), and raycast translucent 3D shock envelopes against opaque STL bodies and isosurfaces with
exact Z-buffer occlusion and camera-azimuth wedge cutaways.

## Preparing a 3D Shock Volume (`volume_object`)

`volume_object` reproduces the full IRIS 3D shock-volume pipeline in pure Fortran:

1. **Populate the 3D grid:** `vol%pool_mesh(mesh, 'grad(r)', lo, hi, spacing, mode='max')` (max-pooling preserves sharp
   shock peaks across AMR levels) or `vol%revolve_slice(plane, ...)` (axisymmetric meridian revolution).
2. **Clean the body skin:** `vol%clean_body_radius` or `vol%clean_body_surface(surf, skin)` removes immersed-boundary
   stair-stepping around the solid wall.
3. **Smooth & log-quantize:** `vol%gaussian_blur(0.65)` → `gmax = vol%percentile(99.8, positive_only=.true.)` →
   `vol%to_u8(gmax, k_log=20.0)` with optional downstream cosine fade and quarter-to-full mirroring.
4. **Detect bow shock band:** `vol%detect_bow_band` isolates the outer bow shock shell so a 90° camera-azimuth cutaway
   slices open only the outer bow while leaving inner wake structures intact.

<<< @/examples/snippets/cb_volume_shock-render.f90{fortran}

<Plot name="cb_volume_shock" png :width="960" :height="560" />

## Exact Z-Buffer Interop with Opaque Isosurfaces

When a scene holds both opaque meshes (`add_surface`, `add_isosurface`) and a translucent volume (`add_volume`),
`scene3d_object` rasterizes all opaque meshes first to produce the linear depth buffer `last_zbuf`, then launches the
OpenMP 8×8×8 brick-skipping raycaster terminating every ray strictly at `last_zbuf(px, py) / cos_theta` — guaranteeing
zero bleed-through behind solid bodies or vortex cores:

<<< @/examples/snippets/cb_volume_q_composite-render.f90{fortran}

<Plot name="cb_volume_q_composite" png :width="960" :height="560" />

## Camera-Azimuth Wedge Cutaway from Front and Rear Views

Because the wedge cutaway automatically tracks the camera's azimuth angle about the symmetry axis, orbiting from front
to rear keeps the interior cross-section open toward the viewer in every frame:

<div class="fs-gallery">
  <Plot name="fig-259-3d-front" png :width="1280" :height="720" caption="Front view: opaque STL body, 5-band magma shock volume, and 90° camera-azimuth bow cutaway" />
  <Plot name="fig-259-3d-rear" png :width="1280" :height="720" caption="Rear view: same volume, cutaway automatically rotated toward the rear camera" />
</div>

## Simultaneous Multi-Volume Compositing

Call `sc%add_volume(...)` up to `MAX_VOLUMES = 4` times on the same `scene3d_object` to render overlapping physical
fields together (for example, a bow-shock density shell in `magma` overlapping an ionized wake plume in `oslo` around
an opaque capsule). Wherever volumes overlap, `foresight` integrates their combined Beer–Lambert extinction
$\sigma_{\text{tot}} = \sum_m \sigma_m$ and extinction-weighted radiance $(\sum_m \sigma_m \mathbf{c}_m)/\sigma_{\text{tot}}$
simultaneously on CPU OpenMP and FUNDAL GPU (`DEV_OAC` / `DEV_OMP`), so the result is completely independent of volume
registration order:

<<< @/examples/snippets/cb_3d_multivol-multivol.f90{fortran}

<Plot name="cb_3d_multivol" png :width="960" :height="640" />

## Volumetric Self-Shadowing and Henyey-Greenstein Scattering

Pass `vol_shadows=.true.`, `vol_shadow_strength`, and `scattering_g` (`-0.95..0.95`) to `sc%add_volume` (optionally
steering the sun direction with `sc%set_key_light([lx, ly, lz])`) to precompute a 3D key-light transmittance grid
$T_{\text{light}}$ on CPU OpenMP or FUNDAL GPU. Opaque meshes automatically cast soft 3×3 PCF shadow tunnels straight
into the surrounding volume, and positive `scattering_g` produces crisp forward-scattered silver linings on backlit
plumes:

<<< @/examples/snippets/cb_3d_vol_shadows-vol_shadows.f90{fortran}

<Plot name="cb_3d_vol_shadows" png :width="960" :height="640" />

## Customizing Transfer Functions (`transfer_function_object`)

- **`tf%set_iris_shock_preset(palette='magma', unit_distance=0.06_R8P)`** — ready-made 5-band Gaussian opacity ramp (`0.50..0.90`, `peak=0.75`, `width=0.012`) tuned for bow shocks on a white background.
- **`tf%init(palette, unit_distance)` + `tf%set_piecewise(knots_x, knots_op)` + `tf%add_gaussian_band(center, peak, width)`** — build any multi-shell opacity transfer function (e.g. separate shells for bow shock, shear layer, and Mach disk; note argument order: normalized `center`, `peak` opacity, Gaussian `width`).
- **`tf%set_extinction(sigma_max, palette)`** — exact linear Beer–Lambert extinction $\sigma(u_8) = \sigma_{\max}\,u_8/255$ for semi-transparent volumetric clouds.
- **Direct FP32 mode (`use_fp32=.true., v_range=[vmin, vmax]` in `sc%add_volume`)** — raycasts directly from `vol%v` without 8-bit quantization, using continuous linear transfer-function interpolation and exact physical central-difference normals (ideal for smooth plumes, weak acoustic waves, and analytical Beer–Lambert clouds).

See [Direct Volume Raycasting internals](/guide/cfd-3d#direct-volume-raycasting-with-z-buffer-interop-and-wedge-cutaway) for the full Beer–Lambert formulation, default lighting parameters, FUNDAL GPU vs. CPU K-buffer execution paths, and engine boundaries.

## Pitfalls

- **Ray step (`sample_step`):** Default `0.5` voxels balances crisp shock shells and speed; reduce to `0.25` for very
  thin shock sheets (cost scales linearly with `1/sample_step`).
- **Argument order of `add_gaussian_band`:** The signature is `(center, peak, width)` — passing a narrow width (`0.012`)
  as the second argument will produce a nearly invisible shell.
- **Background color choice:** On white backgrounds (`#ffffff`), keep low-density opacity strictly `0.0` below your
  noise floor (`v < 0.12`) so freestream voxels never tint the canvas gray.

**Next:** [Driving 3D scenes with the declarative `scene { ... }` DSL →](./04-declarative-scene-dsl)
