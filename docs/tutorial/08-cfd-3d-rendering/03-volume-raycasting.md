---
title: Direct 3D Volume Raycasting (Progressive Guide)
---

# 3. Direct 3D Volume Raycasting (Progressive Guide)

**Goal:** Master `foresight`'s pure-Fortran Beer–Lambert direct volume raycaster in four progressive stages — from a
20-line FP32 volume render to gradient-opacity modulation, IRIS 8-bit shock volumes with 90° camera-azimuth wedge
cutaways, multi-volume compositing with 3D self-shadowing and Henyey–Greenstein scattering, and FUNDAL GPU offload.

```mermaid
flowchart LR
   S1["Stage 1<br/>FP32 pool_mesh +<br/>linear extinction"] --> S2["Stage 2<br/>Gaussian bands +<br/>unit_distance +<br/>grad_opacity"]
   S2 --> S3["Stage 3<br/>IRIS u8 shock +<br/>clean_body +<br/>90° wedge cutaway"]
   S3 --> S4["Stage 4<br/>Multi-volume (≤4) +<br/>T_light shadows +<br/>HG scattering + GPU"]
```

## Stage 1 & 2 — Complete Runnable Fortran Program (FP32 + Gaussian Bands + Grad-Opacity + Self-Shadows)

Save as `tut8_03_volume.f90` (reads `tut8_tgv.vti` from [Chapter 8.1](./01-isosurfaces-and-streamtubes)). It pools
`grad(r)` onto a uniform FP32 grid, builds a two-band Gaussian transfer function, modulates opacity by local gradient
magnitude (`grad_opacity`), and enables 3D volumetric self-shadowing and Henyey–Greenstein forward scattering:

<<< @/examples/snippets/tut8_03_volume.f90{fortran}

<Plot name="tut8_03_volume" png :width="900" :height="560" />

### Building and running it

```bash
gfortran -O2 -I lib/mod tut8_03_volume.f90 lib/libforesight.a -o tut8_03_volume
./tut8_03_volume                  # writes tut8_03_volume.png
```

## Complete Script Equivalent (`.gp`)

The exact same FP32 volume raycast with `grad_opacity`, `vol_shadows`, and `scattering` runs from a `.gp` script:

<<< @/examples/snippets/tut8_03_volume.gp{gp}

```bash
foresight tut8_03_volume.gp       # writes tut8_03_script.png
```

<Plot name="tut8_03_script" png :width="860" :height="540" />

## Understanding Transfer Functions & Beer–Lambert Opacity

Every voxel sample $v \in [0, 1]$ maps to color $\mathbf{c}(v)$ and reference opacity $\alpha(v)$ at optical distance
$d_0 = \text{unit\_distance}$. `foresight` converts $\alpha(v)$ to exact Beer–Lambert extinction:

$$\sigma(v) = -\frac{\ln\!\bigl(1 - \alpha(v)\bigr)}{d_0}, \qquad \alpha_{\text{step}} = 1 - \exp(-\sigma\,\Delta s)$$

Because $\Delta s$ enters exponentially, halving `sample_step` sharpens thin shocks **without changing overall visual
opacity**!

| Method / Parameter | Meaning & Tuning Rule |
|---|---|
| `tf%init(palette, unit_distance)` | Set colormap and optical depth scale $d_0$ (smaller $d_0$ = denser/more opaque volume) |
| `tf%set_piecewise(x, op)` | Piecewise-linear baseline opacity (`op = 0` below noise floor keeps freestream 100% clear) |
| `tf%add_gaussian_band(center, peak, width)` | Isolates crisp thin shells (shocks, flame fronts, shear layers); **note exact argument order `(center, peak, width)`** |
| `tf%set_extinction(sigma_max, palette)` | Exact linear $\sigma(v) = \sigma_{\max} v$ for analytical Beer–Lambert clouds |
| `use_fp32=.true., v_range=[lo, hi]` | Raycasts continuous FP32 `vol%v` directly with zero 8-bit quantization banding |
| `grad_opacity`, `grad_scale` | Scales extinction by $(1 - w) + w\,\min(1, \|\nabla v\| / g_{\text{scale}})$ to emphasize sharp interfaces while suppressing uniform interiors |
| `amr_level` | Refinement priority for overlapping AMR volumes (finer level masks coarser level cleanly) |

## Stage 3 — IRIS 8-Bit Shock Volumes, Z-Buffer Interop & 90° Wedge Cutaways

For high-dynamic-range supersonic shocks around STL bodies, `volume_object` reproduces the full IRIS pipeline:
`pool_mesh(..., mode='max')` → `clean_body_surface` → `gaussian_blur` → `percentile(99.8)` → `to_u8(gmax, k_log=20.0)`
→ `detect_bow_band`, paired with `tf%set_iris_shock_preset`:

<<< @/examples/snippets/cb_volume_shock-render.f90{fortran}

<div class="fs-gallery">
  <Plot name="cb_volume_shock" png :width="960" :height="560" caption="5-band magma bow-shock volume with 90° camera-azimuth wedge cutaway" />
  <Plot name="cb_volume_q_composite" png :width="960" :height="560" caption="Exact Z-buffer interop: opaque Q-criterion wake inside translucent conical shock volume" />
</div>

Because the wedge cutaway tracks the camera azimuth automatically, orbiting from front to rear keeps the interior
cross-section open toward the viewer in every frame:

<div class="fs-gallery">
  <Plot name="fig-259-3d-front" png :width="1280" :height="720" caption="Front view: opaque STL body, 5-band magma shock volume, and 90° bow cutaway" />
  <Plot name="fig-259-3d-rear" png :width="1280" :height="720" caption="Rear view: same volume, cutaway rotated smoothly toward the rear camera" />
</div>

## Stage 4 — Multi-Volume Compositing, Volumetric Shadows, K-Buffer Interop & FUNDAL GPU

### Simultaneous Multi-Volume Compositing

Call `sc%add_volume(...)` up to `MAX_VOLUMES = 4` times on one `scene3d_object` to mix overlapping physical fields
simultaneously ($\sigma_{\text{tot}} = \sum_m \sigma_m$, order-independent).

### Volumetric Self-Shadowing and Henyey-Greenstein Scattering

Add `vol_shadows=.true.` + `scattering_g` for 3D $T_{\text{light}}$ self-shadowing and backlit silver linings, and
interleave translucent isosurfaces with embedded volumes via the `K = 8` K-buffer:

<div class="fs-gallery">
  <Plot name="cb_3d_multivol" png :width="960" :height="640" caption="Dual-volume FP32 raycasting: magma bow shock + oslo ionized wake around an opaque capsule" />
  <Plot name="cb_3d_vol_shadows" png :width="960" :height="640" caption="3D T_light self-shadowing, opaque sphere shadow tunnel, and HG forward scattering (g = 0.52)" />
  <Plot name="cb_3d_kbuf_volume" png :width="800" :height="560" caption="K=8 translucent isosurfaces depth-interleaved with an embedded FP32 volume and opaque core" />
</div>

### Running on GPU via FUNDAL (OpenACC or OpenMP Target)

The exact same Fortran program and `.gp` script offload rasterization, K-buffer compositing, `T_light` shadow grids,
and volume raycasting to NVIDIA/AMD GPUs with zero code changes:

```bash
# NVIDIA HPC SDK (nvfortran) with OpenACC or OpenMP target offload:
fobis build --mode foresight-nvf-oac      # defines -DDEV_OAC
fobis build --mode foresight-nvf-omp      # defines -DDEV_OMP
./bin/foresight tut8_03_volume.gp         # automatically uploads volumes & renders on GPU
```

## Why it works

- An 8×8×8 brick min/max acceleration grid skips empty freestream space in $O(1)$ per brick before entering trilinear
  stepping.
- Opaque meshes rasterize first into `last_zbuf`; every volume ray terminates strictly at `last_zbuf(px, py) / cos_theta`,
  giving **0-pixel bleed-through** behind solid bodies and vortex cores.
- Deterministic per-pixel ray-start jitter (`jitter=.true.`) eliminates wood-grain slicing artifacts while remaining
  100% reproducible across threads and CPU/GPU runs.

## Try this

- Set `grad_opacity=0.0_R8P` vs `0.9_R8P` in `tut8_03_volume.f90` to see how gradient-magnitude modulation strips away
  homogeneous interior haze and isolates sharp surfaces.
- Add `call sc%set_clip_plane(origin=[PI, PI, PI], normal=[1.0_R8P, 0.0_R8P, 0.0_R8P])` before `sc%save(...)` to slice
  the volume cleanly in half!
- Reduce `sample_step` from `0.45` to `0.25` for ultra-crisp thin shock shells.

## Pitfalls

- **Argument order of `add_gaussian_band`:** Always `(center, peak, width)` — swapping `peak` and `width` makes the
  shell nearly invisible.
- **FP32 `v_range` tuning:** If your rendered volume looks faint or blank, print `minval(vol%v)` and `maxval(vol%v)`
  and set `v_range` to bracket the active feature range.
- **Noise floor on light backgrounds:** On `#ffffff` canvases, keep `set_piecewise` opacity strictly `0.0` below your
  freestream noise floor so the background stays pure white.

Reference: [3D CFD & Rendering](/guide/cfd-3d#direct-volume-raycasting-with-z-buffer-interop-and-wedge-cutaway),
[Scene DSL Reference](/guide/scene-dsl).
**Next:** [Driving 3D scenes with the declarative `scene { ... }` DSL →](./04-declarative-scene-dsl)
