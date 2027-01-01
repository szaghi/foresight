---
title: Derived Fields, Vortex Criteria, and Line-of-Sight Integration
---

# 2. Derived Fields, Vortex Criteria, and Line-of-Sight Integration

**Goal:** Register physical constants and reusable macros on a `mesh_object`, evaluate single-pass 3D velocity-gradient
vortex criteria ($Q$, $\lambda_2$, $\Omega$, vorticity, helicity), and compute deterministic 3D-to-2D line-of-sight
(LOS) integrals for experimental wind-tunnel comparison.

## Complete Fortran Program

Save as `tut6_02_vortices.f90` (reads `tut6_flow.vti` written in [Chapter 6.1](./01-loading-meshes)):

<<< @/examples/snippets/tut6_02_vortices.f90{fortran}

<Plot name="tut6_02_vortices" png dark :width="980" :height="420" />

### Building and running it

```bash
gfortran -O2 -I lib/mod tut6_02_vortices.f90 lib/libforesight.a -o tut6_02_vortices
./tut6_02_vortices                # writes tut6_02_vortices.png
```

## Complete Script Equivalent (`.gp`)

The same $Q$-criterion slice and 3D line-of-sight integrated schlieren in one self-contained `.gp` script:

<<< @/examples/snippets/tut6_02_vortices.gp{gp}

```bash
foresight tut6_02_vortices.gp     # writes tut6_02_script.png
```

<Plot name="tut6_02_script" png dark :width="920" :height="420" />

## Built-In Differential & Vortex Operator Reference

Every `slice_field`, `slice_oblique_field`, `line_field`, `los_field`, `isosurface_object%extract_mesh`, and
`plot ... mesh field '...'` accepts arbitrary expressions combining stored fields, constants, macros, coordinates
(`x`, `y`, `z`, `r_cyl`), and 17 built-in differential / vortex operators:

| Category | Operators | Mathematical Definition |
|---|---|---|
| Scalar derivatives | `ddx(f)`, `ddy(f)`, `ddz(f)` | 2nd-order central derivatives (metric $J^{-T}$ on curvilinear grids) |
| Gradient & Laplacian | `grad(f)`, `laplacian(f)` | $\|\nabla f\|$, $\nabla^2 f$ |
| Vector calculus | `div(u,v[,w])`, `div_axi(u,v)` | $\nabla\cdot\mathbf{u}$, axisymmetric $\partial_x u + \frac{1}{r}\partial_r(r v)$ |
| Vorticity components | `curl_x(u,v,w)`, `curl_y(u,v,w)`, `curl_z(u,v[,w])` | $\omega_x, \omega_y, \omega_z = (\nabla\times\mathbf{u})_{x,y,z}$ |
| Vortex magnitude | `vorticity(u,v[,w])`, `enstrophy(u,v[,w])` | $\|\boldsymbol{\omega}\|$, $\frac{1}{2}\|\boldsymbol{\omega}\|^2$ |
| Helicity & strain | `helicity(u,v,w)`, `strain_rate(u,v[,w])` | $\mathbf{u}\cdot\boldsymbol{\omega}$, $\|S\|_F = \sqrt{S_{ij}S_{ij}}$ |
| Vortex criteria | `q_criterion(u,v[,w])`, `lambda2(u,v[,w])`, `omega_criterion(u,v[,w[,eps]])` | $Q = \frac{1}{2}(\|\Omega\|_F^2 - \|S\|_F^2)$, Jeong–Hussain $\lambda_2$, Liu $\Omega \in [0, 1]$ |

All vortex criteria evaluate the $3\times 3$ velocity-gradient tensor $\nabla\mathbf{u}$ in a **single pass** per block.

### Cookbook Examples: Multi-Block AMR $Q$-Criterion & Mirrored 3D LOS

<Plot name="cb_q_criterion_slice" svg :width="600" :height="520" caption="Q-criterion evaluated directly on a multi-level AMR mesh" />

<Plot name="cb_los_schlieren" svg :width="620" :height="520" caption="3D line-of-sight integral along z mirrored across the symmetry plane" />

## Why it works

- `mesh%set_constant('gamma', 1.4_R8P)` and `mesh%set_macro('Mach', ...)` expand cleanly inside any downstream
  expression, letting conservative solvers storing `(r, ru, rv, rw, rE)` write `q_criterion(u,v,w)` directly without
  allocating extra 3D arrays in memory.
- `los_field(mesh, 'grad(r)', los_pl, axis=3_I4P)` integrates $\int |\nabla\rho|\,\mathrm{d}z$ across all AMR blocks
  in deterministic ascending geometric order, guaranteeing **0-bit difference** between 1 and $N$ OpenMP threads.
- Calling `call los_pl%mirror(axis=2_I4P, odd=.false.)` (or `mirror y even` in scripts) reflects half- or quarter-domain
  runs cleanly across the symmetry plane without duplicating the 3D simulation grid.

## Try this

- Replace `'q_criterion(u,v,w)'` with `'omega_criterion(u,v,w)'` in `tut6_02_vortices.f90` — notice that Liu's $\Omega$
  stays normalized in $[0, 1]$ with a universal vortex threshold $\Omega \approx 0.52$, regardless of Reynolds number.
- Plot the registered macro `'Mach'` on panel 1 of `tut6_02_vortices.f90` with `set_palette('viridis')`.
- In `tut6_02_vortices.gp`, add `mirror y even` before `optical schlieren` to test symmetric reflection.

## Pitfalls

- **Ghost layers for derivatives:** First derivatives need 1 ghost layer per block and `laplacian(f)` needs 2 for
  seamless AMR block boundaries; when a block lacks ghosts, `foresight` falls back to one-sided stencils at block faces
  and prints a warning.
- **Expression math functions:** Use `sqrt(u**2 + v**2)` in field expressions (all standard transcendental functions
  `sin`, `cos`, `exp`, `log`, `sqrt`, `abs`, `atan2`, `min`, `max` are supported).

Reference: [CFD Fields](/guide/mesh), [Optical Flow Visualization](/guide/optical).
**Next:** [Optical flow diagnostics (schlieren, shadowgraph, interferogram) →](./03-optical-flow)
