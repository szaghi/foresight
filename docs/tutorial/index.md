---
title: Tutorials
---

# Tutorials

Step-by-step tutorials organized from simplest 2D plotting to advanced 3D CFD-HPC batch post-processing. Every chapter
states its goal, shows the runnable Fortran program or script, embeds the exact output produced by `foresight`, explains
why it works, and lists common pitfalls. Every source lives in
[`docs/examples/src`](https://github.com/szaghi/foresight/tree/master/docs/examples/src) and is regenerated and checked
in CI.

| # | Tutorial | What you will build |
|---|---|---|
| **1** | [First plots](./01-first-plots/01-a-first-plot) | First 2D plots from Fortran (`figure_object`) and CLI scripts, styles, axes, CSV expressions, and two-axis models |
| **2** | [Live monitoring](./02-live-monitoring/01-a-dashboard) | Live `--watch` dashboards, seven-segment readouts, terminal plots over SSH, and on-plot statistics |
| **3** | [Papers and reports](./03-papers-and-reports/01-a-first-pdf) | Journal-ready PDFs with embedded fonts, LaTeX (`cairolatex`) and TeX math labels, and automated Markdown/LaTeX reports |
| **4** | [From gnuplot](./04-from-gnuplot/01-running-a-script) | Running existing gnuplot 6.0 scripts, terminal differences, foresight extensions, and checking parity |
| **5** | [Surfaces and splot](./05-surfaces-and-splot/01-a-field-as-an-image) | Heatmaps, contours, 3D surfaces, `pm3d` lighting, vector fields, voxels, and simulation mesh fields |
| **6** | [2D CFD & optical flow](./06-cfd-2d-optical/01-loading-meshes) | Loading AMR/VTK/curvilinear meshes, vortex criteria, 3D LOS integration, knife-edge/dark-field/rainbow schlieren, shadowgraphs, interferograms, streamlines, and publication plates |
| **7** | [Unstructured meshes](./07-unstructured-meshes/01-reading-vtu-vtkhdf) | Reading `.vtu`/`.pvtu`/`.vtkhdf`, BVH slicing & line probes, WLS nodal gradients, watertight Marching Tetrahedra, exterior boundaries, and 3D streamtubes |
| **8** | [3D CFD & headless rendering](./08-cfd-3d-rendering/01-isosurfaces-and-streamtubes) | Marching Cubes isosurfaces, Bishop-frame 3D streamtubes, STL + slice composite scenes, direct 3D volume raycasting with wedge cutaways, and declarative `scene { ... }` DSL |
| **9** | [Batch, OpenMP & MPI HPC](./09-batch-hpc/01-camera-orbits) | 360° spherical camera orbits, multi-checkpoint transient animations & SWMR watching, H.264/GIF encoding, bit-exact OpenMP, hybrid MPI+OpenMP SLURM jobs, and zero-copy / FUNDAL GPU / MPI in-situ solver bridging |

Tutorial 1 is the recommended starting point if you are new to `foresight`: its first three chapters use the Fortran
library and the next three use the command-line interpreter (both drive the exact same plotting engine). Every other
tutorial can be read in order or jumped to directly.

## Next

- [Cookbook](./cookbook) — single-task copy-paste recipes for every plot style and CFD workflow.
- [Feature map](/guide/features) — complete index of every command, API, and output format.
- [Gallery](/guide/gallery) — visual showcase of all plots, optical plates, 3D renders, and animations.

## Running the examples locally

```bash
bash scripts/docs_examples.sh
```

builds `libforesight.a` and `bin/foresight`, compiles and runs every example, and regenerates the snippets, outputs,
and plots included on these pages.
