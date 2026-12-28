---
title: Derived Fields, Vortex Criteria, and Line-of-Sight Integration
---

# 2. Derived Fields, Vortex Criteria, and Line-of-Sight Integration

**Goal:** Evaluate conservative-to-primitive expressions, single-pass 3D velocity-gradient vortex criteria, and 3D-to-2D
line-of-sight (LOS) integrals directly on AMR meshes.

## Velocity-Gradient & Vortex Operators

Every `slice_field`, `slice_oblique_field`, `line_field`, `los_field`, and `plot ... mesh field '...'` accepts arbitrary
arithmetic expressions combining stored fields, run constants (`gamma`, `Mach_inf`), reusable macros, coordinates
(`x`, `y`, `z`, `r_cyl`), and 17 built-in differential / vortex operators:

- Scalar derivatives: `ddx(f)`, `ddy(f)`, `ddz(f)`, `grad(f)`, `laplacian(f)`
- Vector calculus: `div(u,v[,w])`, `div_axi(u,v)`, `curl_x(u,v,w)`, `curl_y(u,v,w)`, `curl_z(u,v[,w])`
- Vortex identification (computed in a single velocity-gradient tensor pass): `vorticity(u,v[,w])`,
  `enstrophy(u,v[,w])`, `helicity(u,v,w)`, `strain_rate(u,v[,w])`, `q_criterion(u,v[,w])`, `lambda2(u,v[,w])`,
  `omega_criterion(u,v[,w[,eps]])`

<<< @/examples/snippets/cb_q_criterion_slice-qcriterion.f90{fortran}

<Plot name="cb_q_criterion_slice" svg :width="600" :height="520" />

## 3D-to-2D Line-of-Sight Integration (`los_field`)

Experimental schlieren, shadowgraph, and interferogram optics integrate density variations through the entire 3D test
section along the light beam. `los_field` integrates any expression along `x`, `y`, or `z` across all AMR blocks in
deterministic ascending geometric order (0 bit difference across OpenMP threads), and `plane%mirror` reflects symmetric
quarter- or half-domain runs:

<<< @/examples/snippets/cb_los_schlieren-los.f90{fortran}

<Plot name="cb_los_schlieren" svg :width="620" :height="520" />

The same 3D LOS pipeline in a script:

```gnuplot
plot 'run.vtkhdf' mesh field 'grad(r)' los z mirror y even optical schlieren gain 6.0
```

## Pitfalls

- **Primitive macros:** If your solver stores conservative variables `(r, ru, rv, rw, rE)`, register macros once via
  `mesh%set_constant('gamma', 1.4_R8P)` and `mesh%set_macro('u', 'ru/r')` (or script variables `u = 'ru/r'`) so
  `q_criterion(u, v, w)` expands cleanly.
- **Ghost cells for `laplacian`:** Second derivatives require at least 1 ghost layer per block (2+ for clean AMR seams);
  `foresight` warns when one-sided fallback occurs.

**Next:** [Optical flow diagnostics (schlieren, shadowgraph, interferogram) →](./03-optical-flow)
