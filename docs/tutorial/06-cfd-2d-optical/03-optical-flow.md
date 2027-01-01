---
title: Optical Flow Diagnostics (Schlieren, Shadowgraph, Interferogram)
---

# 3. Optical Flow Diagnostics (Schlieren, Shadowgraph, Interferogram)

**Goal:** Convert 2D CFD density slices or 3D line-of-sight integrals into publication-grade wind-tunnel schlieren
(vertical, horizontal, and oblique knife-edge, Toepler dark-field, and rainbow HSV), shadowgraphs (`linear`, `tanh`,
signed `log1p`), and infinite- or finite-fringe Mach–Zehnder interferograms — with full control over every optical
parameter.

```mermaid
flowchart LR
   R["2D density r(x,y)<br/>or 3D LOS integral"] --> G["Gradients (gx, gy)<br/>or Laplacian ∇²r"]
   G --> S["Schlieren<br/>knife / darkfield / rainbow"]
   G --> SH["Shadowgraph<br/>linear / tanh / log1p"]
   R --> I["Interferogram<br/>infinite / finite carrier"]
   S & SH & I --> P["Optional: body_mask,<br/>film_grain, vignette"]
```

## Complete Fortran Program

Save as `tut6_03_optical.f90`. It loads `tut6_flow.vti`, extracts $r$, $\partial r/\partial x$, $\partial r/\partial y$,
and $\nabla^2 r$, and builds a 2×2 comparison plate covering vertical/horizontal knife schlieren, signed `log1p`
shadowgraph, and a tilted-mirror finite-fringe interferogram:

<<< @/examples/snippets/tut6_03_optical.f90{fortran}

<Plot name="tut6_03_optical" png dark :width="980" :height="640" />

### Building and running it

```bash
gfortran -O2 -I lib/mod tut6_03_optical.f90 lib/libforesight.a -o tut6_03_optical
./tut6_03_optical                 # writes tut6_03_optical.png
```

## Complete Script Equivalent (`.gp`)

Every optical preset — including 45° oblique knife, Toepler dark-field, rainbow HSV (`with rgbimage`), and `log1p`
shadowgraph — runs straight from a `.gp` script with zero Fortran compilation:

<<< @/examples/snippets/tut6_03_optical.gp{gp}

```bash
foresight tut6_03_optical.gp      # writes tut6_03_script.png
```

<Plot name="tut6_03_script" png dark :width="960" :height="640" />

## Schlieren Knife-Edge, Dark-Field, and Rainbow Modes

Real wind-tunnel Toepler schlieren systems place a razor blade (knife edge) at angle $\theta$, a central circular stop
(dark-field), or a banded color filter (rainbow) in the focal plane. Given `(gx, gy)` $= (\partial\rho/\partial x,
\partial\rho/\partial y)$, `schlieren_directional` projects onto the knife normal
$g_\theta = g_x \cos\theta + g_y \sin\theta$:

<Plot name="cb_optical_schlieren_knives" png dark :width="1140" :height="620" caption="2x3 knife-edge gallery: magnitude, 0° vertical, 90° horizontal, 45° oblique, Toepler dark-field, and rainbow HSV" />

### Schlieren Parameter Tuning Table

| Parameter (Fortran / `.gp`) | Default | Physical Meaning & Tuning Guidance |
|---|---|---|
| `knife_angle` / `knife DEG` | `0.0` | Knife orientation [deg]: `0` senses $\partial\rho/\partial x$ (symmetric bow shock), `90` senses $\partial\rho/\partial y$ (opposite polarity top/bottom), `45` diagonal relief |
| `cutoff` / `cutoff F` | `0.5` | Undisturbed beam transmission $\in [0, 1]$: `0.5` = neutral mid-gray background; lower (`0.25–0.35`) increases sensitivity to weak acoustic waves |
| `gain` / `gain G` | `1.5` (dir) / `5.0` (exp) | Contrast amplification factor: `1.5–3.0` for directional `tanh` schlieren; `4.0–8.0` for exponential magnitude `exp(-gain * |∇ρ|/scale)` |
| `exp_map` | `.true.` (`schlieren_filter`) | Beer–Lambert exponential tone curve $1 - \exp(-G |\nabla\rho|/s)$ preventing weak wake eddies from disappearing next to Mach 5 shocks |
| `gamma` / `gamma G` | `1.0` | Output gamma correction $I^{1/\gamma}$ (`< 1` deepens dark shock lines; `> 1` lifts midtones) |
| `mode='darkfield'` / `darkfield` | off | Blocks undisturbed beam (`0.0` black background); highlights all shock and shear deflections brightly regardless of sign |
| `schlieren_rainbow` / `rainbow` | off | Maps gradient azimuth $\mathrm{atan2}(g_y, g_x)$ to HSV hue (180° opposite colors for opposite signs) and magnitude to saturation |
| `clip_hi` / `percentile` | `99.0` | Percentile normalization scale $s$ computed over unmasked fluid cells (always pass `mask=mask` around solid bodies!) |

## Shadowgraph & Interferogram Parameter Tuning

Shadowgraphs respond to the second derivative $-\nabla^2\rho$ (`shadowgraph_filter`), revealing crisp bright/dark
doublets across shock fronts and fine turbulent micro-structures. Mach–Zehnder interferograms map optical path
difference directly to cosine intensity fringes (`interferogram_filter` for infinite-fringe isopycnics,
`interferogram_finite` for tilted-mirror reference carrier fringes):

<Plot name="cb_optical_shadow_interf" png dark :width="1020" :height="680" caption="2x2 comparison: tanh shadowgraph, signed log1p shadowgraph, infinite-fringe and finite-fringe interferograms" />

| Filter & Parameter | Options / Typical Values | Effect & When to Use |
|---|---|---|
| `shadowgraph_filter(..., tone=)` | `'linear'`, `'tanh'`, `'log1p'` | `'tanh'` mimics classic photographic film; `'log1p'` compresses 3+ orders of magnitude so strong shocks and weak turbulent wakes stay visible simultaneously |
| `blur_sigma` / `blur S` | `0.0` – `1.2` px | Pre-filter Gaussian smoothing on $\nabla^2\rho$ to suppress grid-scale second-derivative noise (start at `0.6–0.8` px) |
| `interferogram_filter(..., fringe=)` | $\Delta\rho$ per fringe | Density jump producing one $2\pi$ fringe cycle; use `fringe_count(rho, n_fringes)` to choose $\Delta\rho$ automatically for a target fringe count (e.g. `12`) |
| `interferogram_finite(..., carrier_spacing=, carrier_angle=)` | spacing in world units, angle [deg] | Tilted reference mirror creating parallel undisturbed carrier fringes that bend quantitatively across shocks and boundary layers |
| `film_grain` + `vignette` | `sigma = 0.02–0.04` | Deterministic SplitMix64 archival wind-tunnel film grain and radial optical falloff (0-bit identical across compilers) |

<Plot name="cb_iris_interferogram" png :width="820" :height="660" caption="Archival interferogram plate with body mask, film grain, and optical vignette" />

## Symmetry Parity Reference (`mirror`)

When reflecting a half- or quarter-domain simulation across $y = 0$ (or $z = 0$), **field parity matters**:

| Quantity | Parity across $y = 0$ | Command |
|---|---|---|
| `r`, `p`, `grad(r)`, `laplacian(r)`, `ddx(r)` | **Even** (`+f`) | `pl%mirror(2, odd=.false.)` / `mirror y even` |
| `ddy(r)` (horizontal knife component) | **Odd** (`-f`) | `pl%mirror(2, odd=.true.)` / `mirror y odd` |
| Full directional / rainbow schlieren | Mirror `r` **even** first, then differentiate | `plot ... field 'r' slice z 0 mirror y even optical schlieren knife 90` |

## Why it works

- Every optical filter computes its percentile normalization scale (`clip_hi`) exclusively over **unmasked fluid
  pixels**, preventing immersed-boundary wall discontinuities from crushing shock contrast.
- `schlieren_directional`, `shadowgraph_filter`, and `interferogram_*` operate on plain 2D `R8P` arrays, so they work
  identically on 2D slices, 3D `los_field` projections, unstructured slices, or curved-ray `optical_raytrace_volume`
  outputs.

## Try this

- Change `knife_angle=0.0_R8P` to `45.0_R8P` and `cutoff=0.25_R8P` in `tut6_03_optical.f90` to accentuate weak wake
  waves behind the bow shock.
- Switch `tone='log1p'` to `tone='tanh'` in `tut6_03_optical.f90` and compare dynamic range between the bow shock and
  the trailing vortex core.
- In `tut6_03_optical.gp`, replace `slice z 0.0` with `los z` to see the 3D line-of-sight integrated optics of the same
  flow.

## Pitfalls

- **Rainbow schlieren requires `with rgbimage` in scripts:** Unlike grayscale knife/darkfield/shadowgraph filters (which
  emit scalar `0..1` fields for `with image`), `optical schlieren rainbow` emits 3-channel RGB data and must be plotted
  with `with rgbimage`.
- **Always mask the solid body:** Pass `mask=solid_mask` (or `body_mask(surf, pl)`) into every optical filter; an
  unmasked solid wall jump dominates the 99th percentile and turns the fluid flat gray.

Reference: [Optical Flow Visualization](/guide/optical), [CFD Fields](/guide/mesh).
**Next:** [2D Fast-LIC, streamlines, and publication plates →](./04-streamlines-and-plates)
