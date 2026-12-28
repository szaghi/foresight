---
title: Reading and Writing Unstructured Meshes
---

# 1. Reading and Writing Unstructured Meshes

**Goal:** Load and export 2D and 3D unstructured CFD/FEM grids (`.vtu`, `.pvtu`, `.vtkhdf` UnstructuredGrid, `.vtm`,
`.pvd`) purely in Fortran using `unstructured_mesh_object`, and understand how its flat AABB BVH accelerates queries.

## Supported Cell Types and File Formats

`unstructured_mesh_object` (`foresight_unstructured`, re-exported by `foresight`) supports all six linear VTK cell
types in mixed-element meshes:

| Dimension | VTK cell types | Point location method |
|---|---|---|
| **2D** | `VTK_TRIANGLE` (5), `VTK_QUAD` (9) | Exact barycentric (tri) / isoparametric bilinear Newton–Raphson (quad) |
| **3D** | `VTK_TETRA` (10), `VTK_HEXAHEDRON` (12), `VTK_WEDGE` (13), `VTK_PYRAMID` (14) | Exact barycentric (tet, pyramid) / isoparametric trilinear Newton–Raphson (hex, wedge) |

`read_vtk_unstructured` reads `.vtu` (XML binary, ASCII, raw appended), `.pvtu` (parallel multi-piece, auto-merging
pieces), `.vtkhdf` (`VTKHDF 2.0 UnstructuredGrid` — static, multi-partition, and `Steps` time series via `HDFor`, zero
`libhdf5`), `.vtm` multiblock wrappers, and `.pvd`/`.series` time series. Both `PointData` and `CellData` scalars (and
vector components expanded to `<name>_x`, `<name>_y`, `<name>_z`) are loaded automatically.

## Loading and Inspecting an Unstructured File

```fortran
use foresight, only : is_unstructured_vtk, read_vtk_unstructured, unstructured_mesh_object, &
                      write_vtk_unstructured, write_vtk_unstructured_series, I4P, R8P

type(unstructured_mesh_object) :: um
integer(I4P)                   :: ios, cell, nw
real(R8P)                      :: w(8), val, lo(3), hi(3)
logical                        :: found
character(len=:), allocatable  :: msg

if (is_unstructured_vtk('wing.vtu')) then
   call read_vtk_unstructured('wing.vtu', um, ios, msg)
   if (ios /= 0_I4P) error stop msg
endif

call um%bounds(lo, hi)
print '(A,I0,A,I0)', 'points = ', um%n_points, ', cells = ', um%n_cells
print '(A)', 'fields: '//um%field_names_list()

! O(log N) BVH point location and field evaluation
call um%locate_point([0.25_R8P, 0.1_R8P, 0.0_R8P], cell, w, nw)
call um%eval_field('pressure', [0.25_R8P, 0.1_R8P, 0.0_R8P], val, found)

! Export to ParaView-compatible VTKHDF 2.0 (pure Fortran, optional deflate compression)
call write_vtk_unstructured('wing.vtkhdf', um, ios, msg)
```

## Building Directly from Solver Arrays

You can also hand your solver's connectivity straight to `unstructured_mesh_object` with zero disk I/O:

- **`um%init(xyz, conn, cell_start, cell_types, ...)`** — 1-based Fortran connectivity (`cell_start(1:n_cells+1)`).
- **`um%init_vtk(xyz, conn0, offsets, cell_types, ...)`** — 0-based VTK connectivity and cumulative end-offsets.
- **`um%set_point_field` / `um%set_cell_field` / `um%set_constant` / `um%set_macro`** — attach fields, gas constants,
  and derived-field macros.

Both `init` and `init_vtk` automatically build the flat median-split AABB BVH (`um%build_bvh`), turning million-cell
point location and plane-cell culling into $O(\log N)$ lookups.

## Pitfalls

- **Mixed 2D and 3D cells:** `um%is_2d` is set automatically when every cell is `VTK_TRIANGLE` or `VTK_QUAD`. Do not mix
  2D surface facets and 3D volume cells inside the same `unstructured_mesh_object` when running 3D slicing or Marching
  Tetrahedra; extract surfaces separately via `extract_boundary`.
- **Serial build has zero `libhdf5`/`libz`:** VTKHDF 2.0 reading and writing run entirely through pure-Fortran `HDFor`
  and `zip-fortran`, so your solver binary stays dependency-free on any cluster.

**Next:** [Slicing, line probes, and WLS nodal gradients →](./02-slicing-and-gradients)
