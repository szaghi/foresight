---
title: Curved-Ray Gladstone–Dale Optics and Synthetic BOS
---

# 5. Curved-Ray Gladstone–Dale Optics and Synthetic BOS

**Goal:** Go beyond straight-line (paraxial) line-of-sight integration by tracing nonlinear curved light rays through a
3D refractive-index field $n(\mathbf{x}) = 1 + K\,\rho(\mathbf{x})$ (Gladstone–Dale eikonal equation) at arbitrary
oblique viewing angles, capturing optical caustics and generating synthetic Background-Oriented Schlieren (BOS) speckle
plates.

```mermaid
flowchart LR
   V["3D density volume<br/>n(x) = 1 + K·ρ(x)"] --> RK["RK4 Eikonal Raytracer<br/>d/ds(n dr/ds) = ∇n"]
   RK --> D["Deflections (ε_u, ε_v)<br/>& Optical Path OPL"]
   RK --> IRR["Caustic Irradiance<br/>(bilinear splat)"]
   D --> SC["Curved Schlieren /<br/>Interferogram"]
   D --> BOS["bos_from_deflections<br/>+ bos_background_pattern"]
```

## Complete Fortran Program (Paraxial vs. Curved-Ray + BOS)

Save as `tut6_05_curved_bos.f90`. It builds a 3D spherical shock + refractive core volume, traces identical oblique
beams with `paraxial = .true.` (straight rays) and `paraxial = .false.` (RK4 curved rays), and synthesizes a BOS
speckle displacement difference map:

<<< @/examples/snippets/tut6_05_curved_bos.f90{fortran}

<Plot name="tut6_05_curved_bos" png dark :width="1020" :height="360" />

### Building and running it

```bash
gfortran -O2 -I lib/mod tut6_05_curved_bos.f90 lib/libforesight.a -o tut6_05_curved_bos
./tut6_05_curved_bos              # writes tut6_05_curved_bos.png
```

## Complete Script Equivalent (`.gp`)

The declarative `scene { optical_raytrace ... }` directive runs the exact same 3D Gladstone–Dale raytracer directly on
any `.vti`, `.vtkhdf`, or XH5F mesh (`mode schlieren | interferogram | bos | irradiance`):

<<< @/examples/snippets/tut6_05_curved.gp{gp}

```bash
foresight tut6_05_curved.gp       # writes tut6_05_script.png
```

<Plot name="tut6_05_script" png :width="400" :height="280" />

## High-Resolution Caustics and BOS Validation Plates

When strong shocks or plasma plumes bend rays enough for neighboring trajectories to cross, linear paraxial
shadowgraphs miss the bright caustic focusing filaments that appear in real high-speed shadowgrams. Curved-ray RK4
splatting captures them directly on both CPU OpenMP and FUNDAL GPU (`DEV_OAC` / `DEV_OMP`):

<Plot name="cb_optical_curved_caustic" png dark :width="1020" :height="760" caption="Oblique paraxial shadowgraph vs. nonlinear curved-ray caustic irradiance, deflection schlieren, and curved OPL interferogram" />

For quantitative wind-tunnel validation, `bos_background_pattern` and `bos_from_deflections` synthesize exact
reference/flow speckle pairs (`bg_ref`, `img_flow`) plus ground-truth pixel displacements `(du, dv)` ready for PIV/BOS
cross-correlation codes:

<Plot name="cb_optical_bos" png dark :width="1020" :height="760" caption="Synthetic BOS pipeline: reference speckle zoom, flow-distorted zoom, direct difference, and apparent shift magnitude [px]" />

## Optical Raytracer Parameter Reference (`optical_ray_spec`)

| Field | Default | Meaning & Tuning Guidance |
|---|---|---|
| `origin(3)`, `view_dir(3)`, `up(3)` | — | Oblique collimated beam origin, propagation direction, and detector up vector |
| `width`, `height`, `nu`, `nv` | — | Physical detector aperture size and pixel resolution `(nu, nv)` |
| `gladstone_dale` ($K$) | `2.26e-4` | Gladstone–Dale constant ($n = 1 + K\rho$, $\mathrm{m^3/kg}$ for air; scale up for non-dimensional $\rho/\rho_\infty$ flows) |
| `rho_ref` | `1.0` | Freestream reference density subtracted from OPL ($\int K(\rho - \rho_{\text{ref}})\,\mathrm{d}s$) |
| `step_scale` | `0.5` | RK4 integration step as a fraction of the voxel size (`0.25–0.5` for sharp shocks) |
| `screen_distance` ($L_s$) | `1.0` | Propagation distance from volume exit to shadowgraph screen (controls caustic focusing strength) |
| `paraxial` | `.false.` | `.true.` = straight-ray oblique LOS; `.false.` = full nonlinear eikonal ray bending |
| `standoff` (BOS) | user | Distance $Z_D$ from flow plane to speckle background (`du = Z_D \cdot \varepsilon_u / \Delta u`) |

## Why it works

- Along each ray, `optical_raytrace_volume` integrates the exact eikonal ODE $\frac{\mathrm{d}}{\mathrm{d}s}\bigl(n\,\frac{\mathrm{d}\mathbf{r}}{\mathrm{d}s}\bigr) = \nabla n$ with 4th-order Runge–Kutta using trilinear density and central-difference gradient sampling.
- Upon exiting the volume, each ray propagates linearly to the screen plane at `screen_distance` and deposits unit
  energy via bilinear splatting into `res%irradiance(nu, nv)`, naturally forming caustics where rays converge and dark
  troughs where they diverge.
- `bos_from_deflections` backward-warps `bg_ref` by the apparent speckle shift $(\Delta u, \Delta v) = \text{standoff}\cdot(\varepsilon_u, \varepsilon_v)$ using bicubic/bilinear interpolation, avoiding holes even under large shock deflections.

## Try this

- Double `sp%gladstone_dale` from `0.05` to `0.10` in `tut6_05_curved_bos.f90` and plot `r_curv%irradiance` on panel 2
  to observe sharp caustic focusing rings.
- Change `mode schlieren` to `mode bos standoff 0.8` or `mode interferogram` in `tut6_05_curved.gp`.
- Tilt `sp%view_dir` to `[0.4_R8P, 0.25_R8P, 1.0_R8P]` to inspect a 3D oblique viewing angle impossible with axis-aligned
  `los_field`.

## Pitfalls

- **Non-dimensional vs. SI Gladstone–Dale constant:** For air in SI units, $K \approx 2.26 \times 10^{-4}\,\mathrm{m^3/kg}$.
  If your solver outputs non-dimensional $\rho/\rho_\infty \sim O(1)$, set `gladstone_dale` to $K_{\text{SI}}\rho_\infty$
  (typically $10^{-4}$–$10^{-2}$ depending on test-section pressure and optical path length).
- **Detector aperture sizing:** Make sure `origin`, `width`, and `height` place the beam cleanly across the volume
  bounding box along `view_dir`, otherwise rays miss the volume (`irradiance = 1.0`, `eps = 0`).

Reference: [Optical Flow Visualization](/guide/optical), [Scene DSL Reference](/guide/scene-dsl).
**Next:** [Tutorial 7: Unstructured Meshes →](/tutorial/07-unstructured-meshes/01-reading-vtu-vtkhdf)
