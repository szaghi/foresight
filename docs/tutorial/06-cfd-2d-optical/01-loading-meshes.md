---
title: Loading AMR, VTK, and Curvilinear Meshes
---

# 1. Loading AMR, VTK, and Curvilinear Meshes

**Goal:** Load block-structured AMR, rectilinear, or curvilinear CFD datasets directly in pure Fortran (zero external
`libhdf5`, zero Python) and slice them into 2D planes or 1D probes.

## Reading VTK XML and VTKHDF Datasets

`read_vtk` auto-detects `.vti` (ImageData), `.vtr` (RectilinearGrid), `.vts` (StructuredGrid / curvilinear), `.vtm`
(MultiBlock), `.vthb` (OverlappingAMR), `.pvd` / `.series` (time series), and `.vtkhdf` (VTKHDF 2.0 ImageData,
OverlappingAMR, and PartitionedDataSetCollection) via [VTKFortran](https://github.com/szaghi/VTKFortran) and
[HDFor](https://github.com/szaghi/HDFor):

<<< @/examples/snippets/cb_vtk_amr-vtkhdf.f90{fortran}

<Plot name="cb_vtk_amr" svg :width="600" :height="500" />

## Curvilinear Body-Fitted Grids

Structured curvilinear grids (`.vts` or `mesh_block` initialized with 3D node arrays `x(i,j,k), y(i,j,k), z(i,j,k)`)
compute physical-space derivatives through metric Jacobians $J^{-T}$ so `grad`, `div`, `curl_*`, and `q_criterion` stay
2nd-order accurate on warped meshes:

<<< @/examples/snippets/cb_curvilinear_slice-curvilinear.f90{fortran}

<Plot name="cb_curvilinear_slice" svg :width="600" :height="500" />

## Reading MOTIOn / ADAM HDF5 Checkpoints (`xh5f_object`)

Multi-rank ADAM / MOTIOn HDF5 checkpoints (`prefix-000006553-proc000000.h5`) open with `xh5f_object` — pass any rank's
file and `foresight` discovers the remaining ranks automatically, reading only the blocks that intersect your slice:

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

Or from a one-line script without writing Fortran:

```gnuplot
set terminal png size 900,600
set output 'density.png'
set palette magma
plot 'out/wedge-000006553-proc000000.h5' mesh field 'r' slice z 0.0 with image
```

## Pitfalls

- **Ghost layers on XH5F v0 files:** XH5F v1 and VTK files carry their own geometry metadata; legacy XH5F v0 files need
  explicit `ghosts N` (and `null z` for 2D runs) so derivatives stay centered at block faces.
- **Unstructured files (`.vtu`, `.pvtu`, VTKHDF `UnstructuredGrid`):** use `read_vtk_unstructured` in Fortran (covered
  in [Tutorial 7: Unstructured Meshes](/tutorial/07-unstructured-meshes/01-reading-vtu-vtkhdf)); scripts auto-dispatch
  them through the exact same `plot 'FILE' mesh ...` syntax.

**Next:** [Derived fields and vortex criteria →](./02-derived-fields-and-vortices)
