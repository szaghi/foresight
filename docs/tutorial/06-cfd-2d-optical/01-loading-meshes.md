---
title: Loading AMR, VTK, and Curvilinear Meshes
---

# 1. Loading AMR, VTK, and Curvilinear Meshes

**Goal:** Load block-structured AMR, rectilinear, curvilinear, or HDF5 CFD datasets directly in pure Fortran (zero
external `libhdf5`, zero Python), slice them into 2D planes, extract 1D probes, and reproduce the same slice from a
standalone `.gp` script.

```mermaid
flowchart LR
   A[".vti / .vtr / .vts / .vtm<br/>.vtkhdf / XH5F .h5"] --> B["read_vtk / xh5f_object<br/>→ mesh_object"]
   B --> C["slice_field / slice_oblique_field<br/>→ mesh_plane (2D)"]
   B --> D["line_field<br/>→ mesh_line (1D)"]
   B --> E["los_field<br/>→ mesh_plane (3D LOS)"]
   C & D & E --> F["figure_object%save<br/>PNG / SVG / PDF / HTML"]
```

## Complete Fortran Program

Save the program below as `tut6_01_mesh.f90`. It creates a small 3D compressible bow-shock + wake dataset, writes it
to `tut6_flow.vti` (`write_vtk`), reads it back (`read_vtk`), slices $z = 0$ (`slice_field`), extracts the centerline
density probe (`line_field`), and renders both panels into `tut6_01_slice.png`:

<<< @/examples/snippets/tut6_01_mesh.f90{fortran}

<Plot name="tut6_01_slice" png dark :width="980" :height="400" />

### Building and running it

```bash
fobis build --mode foresight-static-gnu
gfortran -O2 -I lib/mod tut6_01_mesh.f90 lib/libforesight.a -o tut6_01_mesh
./tut6_01_mesh                    # writes tut6_flow.vti and tut6_01_slice.png
```

## Complete Script Equivalent (`.gp`)

Once `tut6_flow.vti` exists on disk, you do not need to write or recompile Fortran to slice it — run the script below
with `foresight tut6_01_slice.gp`:

<<< @/examples/snippets/tut6_01_slice.gp{gp}

```bash
foresight tut6_01_slice.gp        # writes tut6_01_script.png
```

<Plot name="tut6_01_script" png dark :width="720" :height="440" />

## Multi-Level AMR, Curvilinear `.vts`, and MOTIOn / ADAM XH5F Checkpoints

`read_vtk` auto-detects `.vti` (ImageData), `.vtr` (RectilinearGrid), `.vts` (StructuredGrid / curvilinear), `.vtm`
(MultiBlock), `.vthb` (OverlappingAMR), `.pvd` / `.series` (time series), and `.vtkhdf` (VTKHDF 2.0 ImageData,
OverlappingAMR, and PartitionedDataSetCollection) via [VTKFortran](https://github.com/szaghi/VTKFortran) and
[HDFor](https://github.com/szaghi/HDFor):

<<< @/examples/snippets/cb_vtk_amr-vtkhdf.f90{fortran}

<Plot name="cb_vtk_amr" svg :width="600" :height="500" />

On body-fitted curvilinear grids (`.vts` or `mesh_block` initialized with 3D node arrays `x, y, z`), `foresight`
computes derivatives through metric Jacobians $J^{-T}$ so `grad`, `div`, `curl_*`, and `q_criterion` remain 2nd-order
accurate on warped meshes:

<<< @/examples/snippets/cb_curvilinear_slice-curvilinear.f90{fortran}

<Plot name="cb_curvilinear_slice" svg :width="600" :height="500" />

For multi-rank ADAM / MOTIOn HDF5 checkpoints (`prefix-000006553-proc000000.h5`), pass **any** rank's file to
`xh5f_object%open` — `foresight` discovers the remaining ranks automatically and streams only the blocks intersecting
your slice:

```fortran
use foresight, only : mesh_object, mesh_plane, slice_field, xh5f_object, I4P, R8P

type(xh5f_object)             :: checkpoint
type(mesh_object)             :: mesh
type(mesh_plane)              :: plane
integer(I4P)                  :: ios
character(len=:), allocatable :: msg

call checkpoint%open('out/wedge-000006553-proc000000.h5', mesh, iostat=ios, iomsg=msg)
call slice_field(mesh, 'r', plane, normal=3_I4P, position=0.0_R8P, iostat=ios, iomsg=msg)
```

## Why it works

- `mesh_object` holds one or more uniform, rectilinear, or curvilinear `mesh_block`s plus metadata (constants, macros,
  and field names). AMR blocks at finer refinement levels automatically override coarser blocks inside `slice_field`.
- `slice_field(mesh, expr, pl, normal=3, position=0.0)` plans the finest uniform 2D grid covering all blocks cut by
  $z = 0$, interpolates linearly between cell centers, and exposes coordinates through `pl%x(1)` and `pl%x(2)`.
- `line_field(mesh, expr, probe, from=..., to=...)` samples along an arbitrary 3D segment, populating `probe%p(1:3, :)`,
  arc-length `probe%s(:)`, and `probe%values(:)`.
- In scripts, `plot 'FILE' mesh field 'EXPR' slice z 0.0 with image` invokes the exact same `read_vtk` / `xh5f_object`
  and `slice_field` pipeline with zero glue code.

## Try this

- Change `normal=3_I4P` to `normal=2_I4P, position=0.0_R8P` in `tut6_01_mesh.f90` to inspect the $(x, z)$ meridian
  plane instead of $(x, y)$.
- Replace `field 'r'` in `tut6_01_slice.gp` with `field 'p / r'` to plot temperature directly from stored fields.
- Change `set output 'tut6_01_script.png'` to `'tut6_01_script.html'` to inspect the slice interactively in a browser.

## Pitfalls

- **Ghost layers on legacy XH5F v0 files:** XH5F v1 and VTK files carry full geometry metadata; legacy XH5F v0 files
  need explicit `ghosts N` (and `null z` for 2D runs) so derivatives stay centered at block faces.
- **Plane coordinate accessors:** Use `pl%x(1_I4P)` and `pl%x(2_I4P)` for the two in-plane axes (`mesh_plane` stores
  both axes through the indexed accessor `x(axis)`).
- **Unstructured meshes (`.vtu`, `.pvtu`, VTKHDF `UnstructuredGrid`):** Use `read_vtk_unstructured` in Fortran (see
  [Tutorial 7: Unstructured Meshes](/tutorial/07-unstructured-meshes/01-reading-vtu-vtkhdf)); scripts auto-dispatch
  them through the same `plot 'FILE' mesh ...` syntax.

Reference: [CFD Fields](/guide/mesh), [Data Files](/guide/data-files).
**Next:** [Derived fields, vortex criteria, and LOS integration →](./02-derived-fields-and-vortices)
