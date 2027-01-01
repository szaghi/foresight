---
title: 2D Fast-LIC, Streamlines, and Publication CFD Plates
---

# 4. 2D Fast-LIC, Streamlines, and Publication CFD Plates

**Goal:** Visualize dense continuous 2D vector-field topology with Fast Line Integral Convolution (`lic_2d`,
`color_lic`), overlay RK4 streamlines (`seed_inflow_rake`, `trace_streamlines`, `trace_streamlines_even`), and compose
full-bleed publication plates with AMR grid overlays, colorbar pills, and zoomed insets.

## Complete Fortran Program (Color-LIC + RK4 Streamlines)

Save as `tut6_04_lic_streamlines.f90` (reads `tut6_flow.vti` from [Chapter 6.1](./01-loading-meshes)). It computes
Hann-windowed Fast-LIC (`lic_2d`), blends it with velocity magnitude via `color_lic`, traces inflow RK4 streamlines,
and composites both into `tut6_04_lic_plate.png`:

<<< @/examples/snippets/tut6_04_lic_streamlines.f90{fortran}

<Plot name="tut6_04_lic_plate" png dark :width="860" :height="520" />

### Building and running it

```bash
gfortran -O2 -I lib/mod tut6_04_lic_streamlines.f90 lib/libforesight.a -o tut6_04_lic_streamlines
./tut6_04_lic_streamlines         # writes tut6_04_lic_plate.png
```

## Complete Script Equivalent (`.gp`)

For rapid command-line inspection of velocity magnitude on the same slice:

<<< @/examples/snippets/tut6_04_plate.gp{gp}

```bash
foresight tut6_04_plate.gp        # writes tut6_04_script.png
```

<Plot name="tut6_04_script" png dark :width="800" :height="480" />

## Grayscale Fast-LIC vs. Color-LIC (`lic_2d`, `color_lic`)

Line Integral Convolution advects deterministic white noise forward and backward along local streamlines with a smooth
Hann kernel of half-length `length` pixels. Unlike discrete arrow plots, LIC reveals saddle points, separation bubbles,
and counter-rotating wake eddies at full pixel resolution without clutter:

<Plot name="cb_optical_lic" png dark :width="1040" :height="440" caption="Grayscale Fast-LIC (left) and Color-LIC modulated by speed (right) around an immersed cylinder" />

| LIC Parameter | Typical Range | Effect |
|---|---|---|
| `length` | `10` – `24` px | Integration half-length of the Hann kernel: longer values yield silkier streaks; shorter values preserve tight vortex cores |
| `step` | `0.5` px | RK2 arc-length step in pixels (default `0.5` avoids grid aliasing) |
| `contrast` | `1.0` – `1.4` | Sigmoid/linear contrast stretch on the convolved texture |
| `blend` (`color_lic`) | `0.65` – `0.80` | Balance between colormap saturation and LIC luminance modulation |

## RK4 Streamlines with Jobard–Lefer Wake Filling

`seed_inflow_rake` clusters seeds near the stagnation line (`cluster > 1`), `trace_streamlines` integrates C¹
Catmull–Rom RK4 curves, and `trace_streamlines_even` fills recirculating wakes at uniform minimum spacing `spacing`
while stopping strictly outside solid masks:

<Plot name="cb_streamlines" svg :width="640" :height="380" />

## Full-Bleed Publication Plates (`foresight_plates`)

`foresight_plates` (`plate_begin`, `plate_split`, `plate_amr_levels`, `plate_body_overlay`, `plate_colorbar_pill`,
`plate_inset`) eliminates outer figure margins and builds ADAM/IRIS-grade multi-layer plates directly into pure-Fortran
PNGs (zero `libcairo`, `libpng`, or Python):

<Plot name="cb_adam_amr_split" png :width="920" :height="760" caption="Full-bleed split plate with color-coded AMR refinement levels and translucent colorbar pills" />

<Plot name="cb_iris_schlieren_plate" png :width="960" :height="700" caption="Photographic schlieren (top) paired with inflow + wake streamlines (bottom)" />

<Plot name="cb_cfd_inset" png :width="900" :height="500" caption="Zoomed stagnation-apex inset with callout box via plate_inset" />

## Why it works

- `lic_2d` uses a deterministic SplitMix64 white-noise field (`lic_white_noise`) so LIC textures are 100% reproducible
  and thread-independent across OpenMP runs.
- `trace_streamlines` returns all curves concatenated in `slines%x(:)` and `slines%y(:)` separated by `NaN` sentinels,
  so a single `fig%plot(slines%x, slines%y, with='lines', ...)` call renders hundreds of streamlines with zero loop
  overhead.
- `plate_colorbar_pill` paints a rounded translucent backing behind tick labels so scales remain crisp over both dark
  shock cores and bright freestream backgrounds.

## Try this

- Increase `length=12_I4P` to `22_I4P` and change `palette='plasma'` to `'vik'` in `tut6_04_lic_streamlines.f90` to
  see longer, silkier flow ribbons.
- Replace `cluster=1.0_R8P` with `cluster=2.0_R8P` in `seed_inflow_rake` to concentrate streamlines near the centerline.
- Add `call trace_streamlines_even(...)` on top of `slines` to automatically seed closed wake recirculation zones.

## Pitfalls

- **Non-uniform slice aspect ratios (`dx`, `dy`):** Always pass `dx=u_pl%spacing(1), dy=u_pl%spacing(2)` to `lic_2d`
  whenever the grid cells are non-square; omitting them skews LIC streak angles.
- **Solid-body clearance:** Expand solid body masks by ~0.5–1 cell when seeding streamlines near immersed boundaries so
  RK4 stages never sample inside ghost cells.

Reference: [Optical Flow Visualization](/guide/optical), [CFD Fields](/guide/mesh).
**Next:** [Curved-ray Gladstone–Dale optics & synthetic BOS →](./05-curved-ray-and-bos)
