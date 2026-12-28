---
title: Slicing, Line Probes, and Nodal Gradients
---

# 2. Slicing, Line Probes, and Nodal Gradients

**Goal:** Cut axis-aligned or oblique 2D slices, extract 1D line probes, and compute 2nd-order nodal gradients and
vortex criteria (`q_criterion`, `lambda2`, `omega_criterion`) across arbitrary mixed-element unstructured meshes.

## Why Unstructured Slices Reuse `mesh_plane` and `mesh_line`

`slice_unstructured`, `slice_oblique_unstructured`, and `line_unstructured` (`foresight_unstructured_ops`, re-exported
by `foresight`) populate the **exact same** `mesh_plane`, `mesh_oblique_plane`, and `mesh_line` types used by
structured/AMR grids. That means every downstream tool — `figure_object%image`, `shadowgraph_filter`,
`schlieren_directional`, `interferogram_finite`, `plate_split`, `scene3d_object%add_plane` — works identically on
unstructured meshes.

## Mixed-Cell Q-Criterion Slice and Line Probe

In this example, a 3D domain mixes hexahedra (`x < 2π/3`), triangular wedges (`2π/3 ≤ x < 4π/3`), and conforming
tetrahedra (`x ≥ 4π/3`). `eval_unstructured_field` computes 2nd-order Hessian defect-corrected weighted least-squares
(`nodal_gradient`) over deduplicated mesh edges, evaluates `q_criterion(u, v, w)` in a single pass, and slices it in
parallel with OpenMP (0 bit difference across thread counts):

<<< @/examples/snippets/cb_unstructured_slice-unst_slice.f90{fortran}

<Plot name="cb_unstructured_slice" svg :width="820" :height="400" />

## Direct Script Usage (`plot 'case.vtu' mesh ...`)

Because `foresight_mesh_source` auto-detects unstructured VTK files via `is_unstructured_vtk`, the exact same gnuplot
script commands work unchanged on `.vtu`, `.pvtu`, and `.vtkhdf` UnstructuredGrid files — including contours, line
probes, optical presets, and 2D streamlines:

```gnuplot
set terminal png size 960,520
set output 'wing_q.png'
set palette viridis
plot 'wing.vtu' mesh field 'q_criterion(u,v,w)' slice z 0.0 points 512 with image, \
     ''         mesh field 'p'                  slice z 0.0 contour 12 lc 'white'

# 1D centerline probe
set output 'wing_line.svg'
plot 'wing.vtu' mesh field 'p' line (-0.5, 0.0, 0.0) to (1.5, 0.0, 0.0) points 300 with lines

# Optical schlieren directly from an unstructured slice
set output 'wing_schlieren.png'
plot 'wing.vtu' mesh field 'r' slice z 0.0 points 512 optical schlieren knife 0 cutoff 0.5
```

## Cell-Centered Data and Derived Operators

- If a field is stored in `CellData` (one value per cell), slicing or probing the raw field samples the exact piecewise
  constant cell value (`eval_cell_field`).
- When a `CellData` field enters an arithmetic expression or differential operator (`grad(p)`, `q_criterion(u,v,w)`),
  `eval_unstructured_field` automatically projects it to vertices via volume/area-weighted `cell_to_point` averaging
  before applying `nodal_gradient`.

## Pitfalls

- **Non-conforming cell interfaces:** Make sure adjacent mixed cells share matching diagonal triangulations on shared
  quad faces; otherwise hanging faces create small interpolation jumps across the interface.
- **Line-of-sight (`los`) on unstructured grids:** `los` is currently structured/AMR only; on unstructured meshes use
  `slice` / `oblique` cuts or 3D Marching Tetrahedra.

**Next:** [Marching Tetrahedra isosurfaces, boundaries, and 3D streamtubes →](./03-isosurfaces-and-3d)
