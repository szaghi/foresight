---
title: D8. The fields of a simulation
---

# D8. The fields of a simulation

**Goal:** the pressure past a wedge and its shock, checked against theory, straight from the files a flow solver writes,
one per rank — read purely in Fortran through HDFor (MOTIOn XH5F) or VTKFortran (VTK XML / VTKHDF) with no external
C HDF5 library required.

## The figure

<<< @/examples/mesh/wedge.gp{gnuplot}

<Plot name="../mesh/wedge" svg :width="720" :height="640" />

The data are not in the repository: take a checkpoint of your own, written by a solver through
[MOTIOn](https://github.com/szaghi/MOTIOn).

## Step by step

- `'wedge-000006553-proc000000.h5' mesh`: the file of one rank names the checkpoint, the other ranks' are found.
- `ghosts 3 null z`: what the file does not say. Three layers of ghost cells surround each block, and the run is 2D.
- `field p`: the solver stores density, momentum and energy; the pressure is an expression of them, written once in a
  string. `gamma` is the script's.
- `'' mesh field 'r' contour (...)`: the same checkpoint again, the contour lines of the density over the image.
- `line (0,0.25) to (1,0.25)`: the values along a line, an ordinary curve.

## Why it works

- Each block has its own spacing. The plane is composed on one grid, at the finest spacing, coarse cells interpolated
  linearly with their ghosts: no seams at the changes of level.
- Derivatives (`grad(r)`, a schlieren) are taken on each block before, at its own spacing.
- Only the fields and the blocks the plane needs are read.

## Try this

- `field 'grad(r)' optical schlieren` or `field 'laplacian(r)' los z mirror y optical shadowgraph`: numerical schlieren
  and line-of-sight shadowgraphs (see [Optical Flow Visualization](/guide/optical)).
- `field 'u,v' streamlines n 20 cluster 1.5`: 2D RK4 streamlines directly from a checkpoint slice.
- `stats 'FILE' mesh ghosts 3 null z field p`, then `print STATS_max`.
- `set terminal png size 900,500` or `set terminal dumb` on the cluster: standalone PNG plates or terminal characters
  with zero external dependencies.

## Pitfalls

- The ghost layers are yours to give. A wrong number is refused when the blocks then overlap or come apart, but with a
  single block nothing can tell.
- The cells inside an immersed body hold numbers that are no flow. Draw the body over them, and give `set cbrange`.
- A 3D run needs a plane: `slice z 0.1`.

Reference: [CFD Fields](/guide/mesh), [the options of `mesh`](/guide/gnuplot/data#fields-of-a-simulation). This is the
end of path D: [path E](../04-from-gnuplot/01-running-a-script) is for gnuplot users, the
[cookbook](/tutorial/cookbook#cfd-fields) has the same from a Fortran program.
