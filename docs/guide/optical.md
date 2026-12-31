---
title: Optical Flow Visualization
---

# Optical Flow Visualization

`foresight_optical` (re-exported by `foresight`) provides pure-Fortran wind-tunnel optical diagnostics — **schlieren**
(directional knife-edge, omnidirectional magnitude, Toepler dark-field, and Howes HSV rainbow), **shadowgraph** (linear,
photographic `tanh`, and signed `log1p`), and **interferograms** (infinite-fringe and tilted-mirror finite-fringe
Mach–Zehnder) — plus composable 2D image filters, with numerical parity ($\le 10^{-12}$) against
[ADAM](https://github.com/szaghi/adam)'s IRIS optical scripts and zero external image-processing dependencies.

<Plot name="cb_optical_trio" svg :width="960" :height="340" />

The three-panel bow-shock recipe is in the [cookbook](/tutorial/cookbook#optical-flow-trio-shadowgraph-schlieren-interferogram).

## Physical Optics Foundation

In a compressible gas with refractive index $n = 1 + K\rho$ (Gladstone–Dale relation), a collimated beam traversing a
test section along line-of-sight axis $s$ experiences three measurable optical responses:

| Technique | Physical observable | Primary CFD field | Sensitivity |
|---|---|---|---|
| **Interferogram** | Optical path length difference $\Delta\phi = \frac{2\pi K}{\lambda}\int (\rho - \rho_{\text{ref}})\,ds$ | `r` (density) | Absolute density change (isopycnic fringes) |
| **Schlieren** | Angular ray deflection $\varepsilon_\theta = K\int \frac{\partial\rho}{\partial n_\theta}\,ds$ | `ddx(r)`, `ddy(r)`, `grad(r)` | First derivative of density (shocks, shear layers, wakes) |
| **Shadowgraph** | Second-derivative irradiance shift $\frac{\Delta I}{I} \propto -K\int \nabla_\perp^2\rho\,ds$ | `laplacian(r)` | Sharp curvature peaks (shock fronts, contact discontinuities) |

In 2D simulations the integral reduces to the slice value; in 3D simulations use `los_field` (Fortran) or `los AXIS`
(script) to integrate across all AMR blocks in deterministic geometric order before applying the optical filter.

---

## Schlieren Modes & Knife-Edge Settings

<Plot name="cb_optical_schlieren_knives" png dark :width="1140" :height="620" />

### Directional Knife-Edge, Magnitude, and Toepler Dark-Field (`schlieren_directional`)

```fortran
call schlieren_directional(gx, gy, out, &
   knife_angle=0.0_R8P, mode='knife', cutoff=0.5_R8P, exp_map=.true., gain=1.6_R8P, &
   gamma=1.0_R8P, clip_lo=1.0_R8P, clip_hi=99.0_R8P, invert=.false., &
   blur_sigma=0.0_R8P, grain=0.0_R8P, grain_seed=1729_I8P, vignette_strength=0.0_R8P, &
   mask=mask, vmin=vmin, vmax=vmax)
```

Given the 2D density gradient components `(gx, gy)` ($=\partial\rho/\partial x, \partial\rho/\partial y$):

- **`mode = 'knife'`** (default): projects the gradient onto the knife-edge normal $\hat{\mathbf{n}}(\theta) = (\cos\theta, \sin\theta)$ where `knife_angle` $= \theta$ in degrees:
  $$g_\theta = g_x \cos\theta + g_y \sin\theta$$
  - `knife_angle = 0` — vertical knife edge, sensitive to horizontal gradients $\partial\rho/\partial x$ (normal shocks, bow shocks).
  - `knife_angle = 90` — horizontal knife edge, sensitive to vertical gradients $\partial\rho/\partial y$ (shear layers, boundary layers, wakes; upper and lower bow shock branches appear with opposite polarity).
  - `knife_angle = 45` (or any angle) — oblique knife edge highlighting asymmetric wave systems; shifting by `180°` reverses bright/dark polarity (`1 - out` at `cutoff = 0.5`).
  - **`cutoff`** $\in [0, 1]$ (default `0.5`) — fraction of the collimated light source transmitted in undisturbed flow (`0.5` = 50% knife cutoff, mid-gray background; `0.25` = 75% cutoff, darker background with stronger highlight headroom).
  - Normalized by the symmetric percentile scale $s = \max(|P_{\text{clip\_lo}}(g_\theta)|, |P_{\text{clip\_hi}}(g_\theta)|)$:
    - `exp_map = .true.` (default, smooth highlight roll-off): $I = \mathrm{clamp}\!\left(c + \frac{1}{2}\tanh(\mathrm{gain}\,g_\theta / s),\,0,\,1\right)$ (default `gain = 1.6`).
    - `exp_map = .false.` (strictly linear knife response): $I = \mathrm{clamp}\!\left(c + \frac{1}{2} g_\theta / s,\,0,\,1\right)$.
- **`mode = 'magnitude'`**: omnidirectional $|\nabla\rho| = \sqrt{g_x^2 + g_y^2}$ mapped identically to `schlieren_filter`.
- **`mode = 'darkfield'`** (Toepler central-stop dark-field schlieren): blocks undisturbed rays completely (black background `0.0`) and lights up any deflection exceeding the circular stop threshold `cutoff` (default `0.05` of $P_{\text{clip\_hi}}(|\nabla\rho|)$) symmetrically regardless of sign or orientation:
  $$g_{\text{df}} = \frac{\max(|\nabla\rho|/s - c,\,0)}{\max(1 - c,\,10^{-12})}, \qquad I = 1 - e^{-\mathrm{gain}\,g_{\text{df}}}$$

### Magnitude & Delegating Preset (`schlieren_filter`)

```fortran
call schlieren_filter(grad_img, out, &
   exp_map=.true., gain=6.0_R8P, clip_lo=1.0_R8P, clip_hi=99.7_R8P, mask=mask, &
   vmin=vmin, vmax=vmax, cutoff=0.0_R8P, gamma=1.0_R8P, invert=.false., &
   blur_sigma=0.0_R8P, grain=0.0_R8P, grain_seed=1729_I8P, vignette_strength=0.0_R8P, &
   knife_angle=0.0_R8P, mode='magnitude', gy=gy)
```

- When `gy` is omitted: operates on scalar `grad_img` (e.g. $|\nabla\rho|$ or a single directional derivative). Default `exp_map = .true.` applies $I = (1 - \exp(-\mathrm{gain}\,g_{\text{eff}}))^{\mathrm{gamma}}$ with `scale = P_{clip_hi}` (`99.7`) and optional low-gradient deadband `cutoff` (`0.0`); `invert = .true.` produces bright-background / dark-shock photographic plates (matching ADAM's inverted schlieren).
- When `gy` is provided: delegates directly to `schlieren_directional(grad_img, gy, ...)`.

### Howes Rainbow Color Schlieren (`schlieren_rainbow`)

```fortran
call schlieren_rainbow(gx, gy, r, g, b, &
   gain=4.0_R8P, cutoff=0.0_R8P, gamma=1.0_R8P, clip_hi=99.5_R8P, &
   blur_sigma=0.0_R8P, grain=0.0_R8P, grain_seed=1729_I8P, vignette_strength=0.0_R8P, &
   invert=.false., mask=mask)
```

Maps gradient direction $\phi = \mathrm{atan2}(g_y, g_x)$ onto the HSV hue wheel $H = \mathrm{mod}(\phi / (2\pi), 1)$ so
opposite density-gradient directions map to exact 180° complementary colors (e.g., red vs. cyan), and maps normalized
gradient magnitude $m/P_{\text{clip\_hi}}$ via $S = (1 - \exp(-\mathrm{gain}\,m_{\text{eff}}))^{\mathrm{gamma}}$:

- `invert = .false.` (default, bright-field rainbow): undisturbed flow ($m = 0$) is crisp white (`V = 1`, `S = 0`).
- `invert = .true.` (dark-field rainbow): undisturbed flow is black (`V = S`, `S = 1`).

---

## Shadowgraph Modes & Tone Curves (`shadowgraph_filter`)

<Plot name="cb_optical_shadow_interf" png dark :width="1020" :height="680" />

```fortran
call shadowgraph_filter(lap, out, &
   clip_lo=1.0_R8P, clip_hi=99.0_R8P, tanh_map=.false., gain=1.6_R8P, &
   blur_sigma=0.0_R8P, mask=mask, vmin=vmin, vmax=vmax, &
   tone='linear', invert=.false., grain=0.0_R8P, grain_seed=1729_I8P, vignette_strength=0.0_R8P)
```

Operates on `lap` ($=\nabla^2\rho$, negated internally so positive curvature peaks darken and negative troughs brighten,
matching physical shadowgraphy):

| `tone` | Formula | Defaults | Best for |
|---|---|---|---|
| `'linear'` | Symmetric clip of `-lap` to `[-m, m]`, $m = \max(|P_{\text{clip\_lo}}|, |P_{\text{clip\_hi}}|)$ | `clip_lo=1`, `clip_hi=99` | Quantitative comparisons, `shadowgraph.py` parity |
| `'tanh'` (or `tanh_map=.true.`) | $0.5 + 0.5\tanh(\mathrm{gain}\cdot\mathrm{blur}(-\nabla^2\rho / P_{\text{clip\_hi}}))$ | `gain=1.6`, `clip_hi=99.3` | Classic photographic wind-tunnel plates |
| `'log1p'` | $0.5 + 0.5\,\mathrm{sgn}(u)\,\frac{\ln(1 + \mathrm{gain}\,|u|)}{\ln(1 + \mathrm{gain})}$, $u = \mathrm{clamp}(-\nabla^2\rho/P_{\text{clip\_hi}}, -1, 1)$ | `gain=8.0`, `clip_hi=99.3` | Wide dynamic range (simultaneous strong bow shock + weak acoustic/wake waves) |

Optional `blur_sigma` smooths grid-scale numerical noise before tone mapping in all three modes; `invert = .true.` flips
polarity (`1 - out` on `[0, 1]` or `-out` in linear mode); `grain` and `vignette_strength` finish photographic plates.

---

## Infinite-Fringe & Finite-Fringe Interferograms

### Infinite-Fringe Mach–Zehnder (`interferogram_filter`)

```fortran
call interferogram_filter(rho, fringe, rho_ref, out, &
   phase_shift=0.0_R8P, contrast=1.0_R8P, invert=.false., &
   blur_sigma=0.0_R8P, grain=0.0_R8P, grain_seed=1729_I8P, vignette_strength=0.0_R8P, mask=mask)
```

$$I = \frac{1 - C}{2} + C\cos^2\!\left(\pi\,\frac{\rho - \rho_{\text{ref}}}{\Delta\rho_{\text{fringe}}} + \phi_0\right) \in \left[\frac{1 - C}{2},\;\frac{1 + C}{2}\right]$$

- `fringe` ($\Delta\rho_{\text{fringe}} > 0$): density jump corresponding to one complete bright-dark-bright fringe.
- `rho_ref`: reference (freestream) density; uniform flow at $\rho = \rho_{\text{ref}}$ is bright (`1.0` when `phase_shift = 0`).
- `phase_shift` ($\phi_0$ [rad], default `0.0`): continuous optical phase bias ($\pi/2$ matches `invert = .true.`).
- `contrast` ($C \in [0, 1]$, default `1.0`): fringe visibility; lower values model partial temporal/spatial coherence.

### Finite-Fringe Tilted-Mirror Mach–Zehnder (`interferogram_finite`)

```fortran
call interferogram_finite(rho, x, y, fringe, rho_ref, carrier_spacing, out, &
   carrier_angle=90.0_R8P, phase_shift=0.0_R8P, contrast=1.0_R8P, invert=.false., &
   blur_sigma=0.0_R8P, grain=0.0_R8P, grain_seed=1729_I8P, vignette_strength=0.0_R8P, mask=mask)
```

Adds a linear reference carrier phase $s(x, y) / \Lambda_{\text{carrier}}$ with $s(x, y) = x\cos\alpha + y\sin\alpha$:

$$\phi(x, y) = \pi\!\left(\frac{\rho(x, y) - \rho_{\text{ref}}}{\Delta\rho_{\text{fringe}}} + \frac{x\cos\alpha + y\sin\alpha}{\Lambda_{\text{carrier}}}\right) + \phi_0$$

- `carrier_spacing` ($\Lambda_{\text{carrier}} > 0$): exact physical distance between adjacent dark reference fringes in undisturbed flow.
- `carrier_angle` ($\alpha$ [deg], default `90.0`): orientation of the carrier wave vector (`90°` = horizontal reference fringes perpendicular to $y$, `0°` = vertical reference fringes perpendicular to $x$).
- Across a shock jump $\Delta\rho$, every carrier fringe deflects laterally by $\Delta s = -(\Delta\rho / \Delta\rho_{\text{fringe}})\,\Lambda_{\text{carrier}}$, making the sign of density jumps immediately readable even across unresolved discontinuities.

### Quantitative Fringe Counter (`fringe_count`)

```fortran
n_fringes = fringe_count(rho, extent, points, fringe, rho_ref, samples=4000_I4P)
```

Counts exact integer dark half-integer crossings of $(\rho - \rho_{\text{ref}})/\Delta\rho_{\text{fringe}}$ along any
2D polyline `points(2, npts)` in `[xmin, xmax, ymin, ymax]` coordinates (bilinear sampling, exact match to IRIS
`shadowgraph.py`).

---

## Composable 2D Image Filters

Every building block behind the optical presets is exported directly for custom pipelines:

| Procedure | Signature & behavior |
|---|---|
| `optical_percentile` | `optical_percentile(img, pct [, mask])` — exact linear-interpolated percentile (matching NumPy `nanpercentile`) over finite unmasked pixels |
| `percentile_clip` | `percentile_clip(img, lo_pct, hi_pct, out [, vmin, vmax, normalize, mask])` — clips to `[P_lo, P_hi]`, optionally normalizing to `[0, 1]` |
| `symmetric_range` | `symmetric_range(img, lo_pct, hi_pct, vmax [, mask])` — computes `vmax = max(|P_lo|, |P_hi|)` |
| `tone_map` | `tone_map(img, mode, out [, gain, scale, offset])` — nonlinear `'tanh'`, `'exp'`, or `'log1p'` compression |
| `gaussian_blur` | `gaussian_blur(img, sigma, out)` — separable 2D Gaussian blur with reflect padding (`truncate = 4.0`, SciPy parity) |
| `body_mask` | `body_mask(img, mask [, fill_value])` — zeroes or fills immersed-body cells before percentile normalization |
| `crop_image` / `crop_plane` | `crop_image(img, extent, win, out, out_extent)` & `crop_plane(plane, win, out)` — exact physical-window cropping |
| `film_grain` | `film_grain(img, amplitude [, seed])` — deterministic SplitMix64 triangular zero-mean grain (byte-identical across compilers) |
| `vignette` | `vignette(img, strength)` — smooth radial corner darkening `1 - strength * r^2 / 2` |

---

## Complete Script Reference (`plot ... mesh optical ...`)

All optical presets chain directly onto any `plot 'FILE' mesh` (structured AMR, rectilinear, curvilinear, or
unstructured `.vtu`/`.pvtu`/`.vtkhdf`) slice or `los` integral, and combine freely with `mirror`:

### Shadowgraph tokens

```gnuplot
plot 'run.h5' mesh ghosts 2 field 'laplacian(r)' los z mirror y even \
     optical shadowgraph [tanh [GAIN]] [tone linear|tanh|log1p] [gain G] \
     [clip LO HI] [blur SIGMA] [invert] [grain AMP] [vignette STR]
```

| Token | Meaning | Default |
|---|---|---|
| `tanh [GAIN]` | Shorthand for `tone tanh` (with optional gain) | `1.6` |
| `tone linear\|tanh\|log1p` | Tone-mapping transfer curve | `linear` |
| `gain G` | Contrast gain (`tanh` or `log1p`) | `1.6` (`tanh`), `8.0` (`log1p`) |
| `clip LO HI` | Percentile range (`linear` symmetric range / `hi` scale) | `1 99` (`linear`), `99.3` (`tanh`/`log1p`) |
| `blur SIGMA` | Pre-tone separable Gaussian blur $\sigma$ [pixels] | `0` |
| `invert` | Flip bright/dark polarity | off |
| `grain AMP` | Deterministic SplitMix64 film grain amplitude | `0` |
| `vignette STR` | Radial corner falloff in `[0, 1]` | `0` |

### Schlieren tokens

```gnuplot
# Magnitude mode (supply grad(r) or directional derivative directly):
plot 'run.h5' mesh field 'grad(r)' slice z 0 optical schlieren gain 6.0 invert

# Directional knife-edge, dark-field, or rainbow (supply scalar density 'r'; 2D gradient computed on the slice):
plot 'run.h5' mesh field 'r' slice z 0 optical schlieren knife 45 cutoff 0.5 gain 1.8
plot 'run.h5' mesh field 'r' slice z 0 optical schlieren darkfield cutoff 0.05 gain 6.0
plot 'run.h5' mesh field 'r' slice z 0 optical schlieren rainbow gain 4.5
```

| Token | Meaning | Default |
|---|---|---|
| `mode knife\|magnitude\|darkfield\|rainbow` | Schlieren optical mode | `magnitude` |
| `knife ANG` | Sets `mode knife` with knife normal angle `ANG` [deg] | `0` (vertical knife) |
| `darkfield` | Shorthand for `mode darkfield` (Toepler central stop) | off |
| `rainbow` | Shorthand for `mode rainbow` (auto-selects `using 1:2:3:4:5 with rgbimage`) | off |
| `cutoff C` | Knife transmission `[0,1]` (`knife`) or stop deadband (`darkfield`/`magnitude`/`rainbow`) | `0.5` / `0.05` / `0.0` |
| `gain G` | Contrast gain | `1.6` (`knife`), `6.0` (`magnitude`/`darkfield`), `4.0` (`rainbow`) |
| `gamma P` | Power-law gamma exponent `out**P` | `1.0` |
| `linear` | Disable exponential/`tanh` roll-off (linear clipping) | off |
| `clip LO HI` | Normalization percentile bounds | `1 99` / `99.7` / `99.5` |
| `invert` | Flip bright/dark polarity (dark-field black bg for `rainbow`) | off |
| `blur SIGMA` | Pre-tone Gaussian blur $\sigma$ [pixels] | `0` |
| `grain AMP` | Deterministic film grain amplitude | `0` |
| `vignette STR` | Radial vignette strength | `0` |

### Interferogram tokens

```gnuplot
# Infinite-fringe interferogram:
plot 'run.h5' mesh field 'r' los z optical interferogram fringe 0.08 ref 1.4 contrast 0.95

# Finite-fringe tilted-mirror Mach-Zehnder:
plot 'run.h5' mesh field 'r' slice z 0 optical interferogram fringe 0.12 ref 1.0 \
     finite carrier_spacing 0.25 carrier_angle 90 phase 0.0 contrast 0.9
```

| Token | Meaning | Default |
|---|---|---|
| `fringe F` | Density step per fringe ($\Delta\rho_{\text{fringe}} > 0$) | `0.1` |
| `ref R0` | Reference (freestream) density $\rho_{\text{ref}}$ | `1.4` |
| `finite` | Enable finite-fringe carrier mode (`interferogram_finite`) | off (`infinite`) |
| `carrier_spacing L` (or `spacing L`) | Reference carrier fringe spacing (> 0; implies `finite`) | `8%` of plane span |
| `carrier_angle ANG` (or `angle ANG`) | Carrier wave-vector angle [deg] (implies `finite`) | `90` (horizontal fringes) |
| `phase P` | Initial phase shift $\phi_0$ [rad] | `0.0` |
| `contrast C` | Fringe visibility in `[0, 1]` | `1.0` |
| `invert` | Flip bright/dark fringes (`1 - I`) | off |
| `blur SIGMA` | Pre-interference Gaussian blur on $\rho$ [pixels] | `0` |
| `grain AMP` | Deterministic film grain amplitude | `0` |
| `vignette STR` | Radial vignette strength | `0` |

### Synthetic BOS tokens

```gnuplot
# Flow-distorted BOS speckle plate, direct |flow - ref| difference, or displacement magnitude:
plot 'run.h5' mesh field 'r' los z optical bos standoff 0.8 gd 0.02 dot_radius 1.4 density 0.07 mode diff
plot 'run.h5' mesh field 'r' los z optical bos standoff 0.8 gd 0.02 mode flow
```

| Token | Meaning | Default |
|---|---|---|
| `standoff L` | Background standoff distance $Z_D > 0$ | `1.0` |
| `gd K` (or `k K`) | Gladstone–Dale factor scaling 2D gradient | `1.0` |
| `dot_radius R` (or `radius R`) | 1-sigma Gaussian speckle dot radius [px] | `1.5` |
| `density P` | Mean speckle dots per pixel in `(0, 0.4]` | `0.08` |
| `seed S` | Deterministic SplitMix64 background seed | `2718281828` |
| `mode flow\|ref\|diff\|disp` | Output plate (`flow`, reference `ref`, `|flow-ref|` `diff`, shift `|du,dv|` `disp`) | `flow` |

### 2D Fast-LIC & Color-LIC tokens (`lic`)

```gnuplot
# Grayscale Fast-LIC with inline velocity expressions:
plot 'run.h5' mesh ghosts 2 slice z 0 lic 'u' 'v' length 16 step 0.5 contrast 1.15

# Color-LIC modulated by velocity magnitude on the inferno palette (auto-selects rgbimage):
plot 'run.h5' mesh ghosts 2 field 'u,v' slice z 0 lic length 16 color 'sqrt(u**2+v**2)' palette 'inferno'
```

| Token | Meaning | Default |
|---|---|---|
| `lic U_EXPR V_EXPR` | Inline 2D velocity expressions (or supply `field 'u,v' lic ...`) | required |
| `length L` | Half-kernel convolution length in pixels (`>= 1`) | `12` |
| `step S` | Pixel arc-length RK2 step (`> 0`) | `0.5` |
| `seed K` | Deterministic SplitMix64 white-noise PRNG seed | `20261231` |
| `contrast C` | Variance contrast stretch weight (`>= 0`; `0` disables stretch) | `1.0` |
| `color EXPR` | Scalar expression modulating Color-LIC (auto-selects `using 1:2:3:4:5 with rgbimage`) | off (grayscale) |
| `palette P` | Named foresight palette for Color-LIC (`inferno`, `viridis`, `magma`, `plasma`, ...) | `'inferno'` |

---

## Symmetry-Mirroring Parity Rules

Quarter- or half-domain CFD simulations commonly reflect a slice across a symmetry plane ($y = 0$ or $z = 0$) using
`plane%mirror(axis, odd)` or `mirror AXIS [even|odd]`. Choosing the wrong parity introduces an artificial jump at the
symmetry axis:

| Field / Diagnostic | Reflection across $y = 0$ | Why |
|---|---|---|
| Density `r`, pressure `p`, Mach `M` | **`even`** | Scalar symmetric across mirror plane |
| Gradient magnitude `grad(r)`, Laplacian `laplacian(r)` | **`even`** | Magnitude and $\partial_{xx} + \partial_{yy}$ are invariant under $y \to -y$ |
| Horizontal derivative `ddx(r)` (vertical knife `0°`) | **`even`** | $\partial\rho/\partial x$ preserves sign across $y = 0$ |
| Vertical derivative `ddy(r)` (horizontal knife `90°`) | **`odd`** | $\partial\rho/\partial y$ flips sign across $y = 0$ |
| Oblique knife (`45°`) or `rainbow` schlieren | Mirror **`r` (`even`) first**, then apply `optical schlieren` | Computes $(g_x, g_y)$ across the joined plane with exact symmetry |
| Infinite/finite interferogram | Mirror **`r` (`even`) first**, then apply `optical interferogram` | Preserves continuous carrier phase across $y = 0$ |

## Engine Internals, Execution Model & Physical Boundaries

```mermaid
flowchart LR
    M["Structured / AMR / Curvilinear / Unstructured Mesh"] --> EX["Extraction<br/>slice_field · slice_oblique_field<br/>los_field · mpi_insitu_optical"]
    EX --> MIR["Optional symmetry mirror<br/>plane%mirror (even / odd)"]
    MIR --> PRE["Pre-conditioning<br/>body_mask · gaussian_blur (reflect)"]
    PRE --> OPT["Optical preset (pure FP64)<br/>shadowgraph · schlieren · interferogram"]
    OPT --> POST["Post-stages<br/>gamma · invert · SplitMix64 film_grain · vignette"]
    POST --> OUT["plate_split / figure_object / backend_png"]
```

### Numerical & Implementation Details

- **3D-to-2D line-of-sight integration (`los_field` / `foresight_mesh_slice`)**: `plan_los` builds a uniform finest-level 2D grid; each AMR block is integrated along the viewing axis into a thread-local 2D slab (`compute_los_slab`, OpenMP block-parallel) and deterministically upsampled onto the target grid (`add_los_slab`), guaranteeing **0 bit diffs** across OpenMP thread counts. Under MPI (`mpi_insitu_optical`), local LOS slabs reduce across ranks via exact additive `MPI_SUM` before filtering on rank 0.
- **Exact percentile & Gaussian parity**: `optical_percentile` packs finite unmasked pixels and sorts via `foresight_sort::sort_r8` with linear index interpolation (matching NumPy's `nanpercentile` to $\le 10^{-12}$). `gaussian_blur` applies two separable 1D passes with `rad = nint(4*sigma)` and mirrored index reflection (`d c b a | a b c d | d c b a`), matching `scipy.ndimage.gaussian_filter(..., mode='reflect', truncate=4.0)`.
- **Compiler-independent grain**: `film_grain` draws two 53-bit uniforms per pixel from a pure 64-bit SplitMix64 generator (`splitmix64_next`) to form zero-mean triangular noise in `[-amplitude, +amplitude]`, producing byte-identical plates across `gfortran`, `ifx`, and `nvfortran`.
- **Precision, concurrency & safety**: all 2D optical filters (`gaussian_blur`, `shadowgraph_filter`, `schlieren_filter`, `schlieren_directional`, `schlieren_rainbow`, `interferogram_filter`, `interferogram_finite`, `bos_background_pattern`, `bos_render`, `tone_map`, `vignette`) run in FP64 (`R8P`) with `default(none)` OpenMP parallel loops (`0` bit diffs across 1..N threads), propagate non-finite pixels safely without IEEE traps, and zero masked solid cells before percentile normalization.

### Current Physical & Implementation Boundaries

1. **Paraxial straight-ray (`los_field`) AND nonlinear curved-ray (`optical_raytrace_volume`) optics**:
   - Fast axis-aligned paraxial LOS integration (`los_field` / `mpi_insitu_optical`) remains the zero-overhead default for standard shadowgraph/schlieren/interferogram plates.
   - For arbitrary oblique viewing angles or strong refractive-index gradients (shock focusing, caustics), `optical_raytrace_volume(vol, spec, res)` (`foresight_optical_ray`, re-exported by `foresight`) integrates the nonlinear Gladstone–Dale eikonal ray equation $d\mathbf{x}/ds = \mathbf{d}$, $d(n\mathbf{d})/ds = K\nabla\rho$ ($n = 1 + K\rho$) via 4th-order Runge–Kutta (RK4) in perturbation momentum form (or exact oblique straight-ray LOS with `spec%paraxial = .true.`) on both CPU OpenMP and FUNDAL GPU (`DEV_OAC` / `DEV_OMP`), followed by deterministic atomic-free host bilinear irradiance splatting.
2. **OpenMP-parallel 2D filters & synthetic BOS**: all 2D pixel filters in `foresight_optical` — including synthetic Background-Oriented Schlieren (`bos_background_pattern`, `bos_render`, `bos_from_deflections`) — execute with OpenMP `default(none)` parallelism in FP64 with exact 1T vs NT bit-identity; only `optical_percentile` sorting and sequential SplitMix64 `film_grain` remain serial for golden reproducibility.

### Nonlinear Curved-Ray Gladstone-Dale Raytracing

<Plot name="cb_optical_curved_caustic" png dark :width="1020" :height="760" />

```fortran
type(optical_ray_spec)   :: sp
type(optical_ray_result) :: res

sp%origin = [-0.45_R8P, 0.25_R8P, -2.2_R8P]
sp%view_dir = [0.20_R8P, -0.10_R8P, 1.0_R8P]
sp%width = 2.0_R8P ; sp%height = 2.0_R8P ; sp%nu = 256_I4P ; sp%nv = 256_I4P
sp%gladstone_dale = 0.055_R8P ; sp%rho_ref = 1.0_R8P
sp%screen_distance = 1.45_R8P ; sp%paraxial = .false.
call optical_raytrace_volume(vol, sp, res, iostat=ios, iomsg=msg)
```

Outputs on `res`:
- `res%eps_u(nu, nv)`, `res%eps_v(nu, nv)`: exit deflection angles [rad] in the detector `(u, v)` basis (feed directly into `schlieren_directional`, `schlieren_rainbow`, or synthetic BOS).
- `res%opl(nu, nv)`: curved optical path length difference $\int K(\rho - \rho_{\text{ref}})\,ds$ (feed into `interferogram_filter` / `interferogram_finite`).
- `res%irradiance(nu, nv)`: deterministically bilinear-splatted detector irradiance (`1.0` = undisturbed collimated beam; sharp peaks $> 2.5$ mark optical caustics).

### Synthetic Background-Oriented Schlieren (BOS)

Synthetic BOS compares a deterministic random Gaussian-dot background plate (`bos_background_pattern`) against the
same plate distorted by refractive ray deflections (`bos_render` / `bos_from_deflections`), producing both direct
difference visualizations $|I_{\text{flow}} - I_{\text{ref}}|$ and reference/flow image pairs ready for PIV/BOS
cross-correlation:

<Plot name="cb_optical_bos" png dark :width="1020" :height="760" />

```fortran
call bos_background_pattern(nu, nv, bg_ref, dot_radius=1.45_R8P, density=0.075_R8P)
call bos_from_deflections(res%eps_u, res%eps_v, standoff=1.1_R8P, &
                          spacing_u=du_w, spacing_v=dv_w, &
                          bg_ref=bg_ref, img_flow=bg_flow, du=du_px, dv=dv_px)
```

- `bos_background_pattern(nu, nv, bg_ref [, dot_radius, density, seed])`: per-tile SplitMix64 high-contrast Gaussian speckle board in `[0, 1]` (bit-identical across compilers and OpenMP thread counts).
- `bos_render(bg_ref, du, dv, img_flow)`: OpenMP sub-pixel bilinear warp $I_{\text{flow}}(i, j) = I_{\text{ref}}(i - \Delta u, j - \Delta v)$ with reflect boundaries (`0.0` error at zero deflection).
- `bos_from_deflections(eps_u, eps_v, standoff, spacing_u, spacing_v, bg_ref, img_flow [, du, dv])`: converts exit deflection angles $\boldsymbol{\varepsilon}$ [rad] to apparent pixel shifts $\Delta u = Z_D \varepsilon_u / \Delta x_u$ and warps `bg_ref`.

### 2D Fast-LIC and Color-LIC

`foresight_lic` (re-exported by `foresight`) implements dense, seed-free 2D Line Integral Convolution (`lic_2d`, `lic_plane`, `color_lic`, `lic_white_noise`) using per-pixel SplitMix64 white noise, normalized pixel-space RK2 midpoint advection with a symmetric Hann kernel, and sequential contrast normalization (`0` bit diffs across 1..N OpenMP threads and compilers):

<Plot name="cb_optical_lic" png dark :width="1040" :height="440" />

```fortran
call lic_2d(u, v, lic, length=16_I4P, step=0.5_R8P, contrast=1.15_R8P, dx=dx, dy=dy)
call color_lic(lic, hypot(u, v), rgb, palette='inferno', clim=[0.0_R8P, 2.2_R8P], blend=0.72_R8P)
```

- `lic_white_noise(nx, ny, noise [, seed])`: deterministic `[0, 1]` SplitMix64 white-noise texture.
- `lic_2d(u, v, lic [, length, step, seed, contrast, dx, dy])`: OpenMP-parallel 2D Fast-LIC in `[0, 1]`, automatically respecting non-square physical cell aspect ratios `(dx, dy)` and stopping cleanly at stagnation/NaN cells.
- `lic_plane(pu, pv, out_plane [, length, step, seed, contrast])`: runs `lic_2d` directly on two co-located `mesh_plane` velocity slices.
- `color_lic(lic, scalar, rgb [, palette, clim, blend])`: combines normalized LIC filaments with any named foresight colormap into `rgb(3, nx, ny)` (`[0, 1]`).

## Parameter Tuning Guide

1. **Always mask the immersed body first (`mask=mask`)**: sharp density jumps at solid boundaries dominate the 99th
   percentile if left unmasked, washing out shocks and wakes.
2. **Shock too thin / noisy on coarse AMR?** Add `blur_sigma = 0.6..1.2` before `tanh` or `exp` mapping; raise
   `clip_hi` (`99.5 -> 99.8`) to keep weak expansion fans visible alongside strong bow shocks.
3. **Both strong shock and subtle wake acoustics needed?** Use `shadowgraph_filter(..., tone='log1p', gain=8..12)` or
   `schlieren_directional(..., mode='knife', cutoff=0.5, gain=1.6..2.2)`.
4. **Reproducing archival wind-tunnel plates (Van Dyke / IRIS)**: pair `schlieren_filter(..., gain=6.0, invert=.true.)`
   or `interferogram_filter(...)` with `grain=0.02..0.03` and `vignette_strength=0.15..0.22`.

See [CFD Fields](/guide/mesh) for mesh loading, velocity-gradient vortex criteria, and 3D line-of-sight integration, and
[3D CFD & Rendering](/guide/cfd-3d) for translucent 3D shock volume raycasting.
