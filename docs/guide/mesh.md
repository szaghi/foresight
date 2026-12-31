---
title: CFD Fields
---

# CFD Fields

Besides plotting what gnuplot plots, foresight looks at the fields of a simulation: the blocks of cells of a
block-structured solver, refined or not (AMR), and the values at their centres. This page describes how such data are
given; it has no equivalent in gnuplot.

## A mesh in memory

A `mesh_object` is the contract between a solver and foresight. The solver fills it from its own arrays: nothing is
written to disk, and no library is needed.

```fortran
use foresight, only : mesh_object, I4P, I8P, R8P
type(mesh_object)             :: mesh
integer(I4P)                  :: b, iostat, ghosts(2,3)
character(len=:), allocatable :: iomsg

ghosts = 3_I4P                                        ! three layers at both sides of x, y and z
call mesh%init(blocks=nb, fields=['r ', 'ru', 'rv', 'rE'], null_axis=[.false., .false., .true.], &
               time=t, iteration=it)
do b = 1, nb
   call mesh%set_block(b, name(b), lo=emin(:,b), spacing=dxyz(:,b), cells=[ni, nj, nk], ghosts=ghosts, &
                       level=level(b), iostat=iostat, iomsg=iomsg)
   call mesh%set_field(b, 'r', q(1,:,:,:,b), iostat, iomsg)
   ! ... the other fields
enddo
call mesh%set_constant('gamma', 1.4_R8P)
call mesh%check(iostat, iomsg)
if (iostat /= 0) print '(A)', iomsg
```

| Rule | |
|---|---|
| Cells | `cells` are the interior ones; `ghosts(1, a)` and `ghosts(2, a)` the layers at the low and high side of the axis `a`, 0 if absent |
| Corner | `lo` is the low corner of the first **interior** cell, not of the first ghost |
| Fields | at the cell centres, ghosts included: the shape of `values` is `cells` plus the ghosts. Ghosts make slices smooth across blocks and derivatives second order at their faces; without them foresight does with the interior |
| Null axes | the axes a 2D or 1D run does not vary along: no derivative is taken along them, and the middle layer of cells stands for the block |
| Levels | blocks of different spacings side by side, their interiors not overlapping; `level` is kept, nothing is deduced from it |
| Units and constants | `units` of the fields, and the constants of the run (`set_constant`), which expressions of derived fields read |

`set_rectilinear(b, name, x, y, z, [ghosts])` gives a block by the coordinates of its cell faces along each axis, ghosts
included. `set_curvilinear(b, name, cells, [xyz], [ghosts])` stores a structured curvilinear block with full 3D node
coordinates `xyz(3, ni+1, nj+1, nk+1)` (ghosts included). Slices, line queries, and differential operators (`ddx`,
`ddy`, `ddz`, `grad`, `laplacian`) all support curvilinear blocks directly via AABB + Newton trilinear cell inversion
and metric-Jacobian chain-rule derivatives (second-order accurate in physical space).

<Plot name="cb_curvilinear_slice" svg :width="600" :height="500" />

The curvilinear example is in the [cookbook](/tutorial/cookbook#curvilinear-block-slice-and-gradient).

Every call returns `iostat`, 0 or 1 with the reason in `iomsg`: a field of the wrong shape, negative ghosts, a spacing
that is not positive. `check` looks at the mesh as a whole: a block not given, two blocks of one name, two interiors that
overlap.

## Slices

A slice is the field on a plane normal to an axis, or the plane of a 2D run, on one grid of evenly spaced points
whatever the refinement levels it crosses:

```fortran
use foresight, only : mesh_plane, slice_field
type(mesh_plane) :: plane

call slice_field(mesh, 'r', plane, normal=3_I4P, position=0.25_R8P, iostat=iostat, iomsg=iomsg)
! plane%values(i, j) at the points plane%x(1), plane%x(2); plane%axes, plane%spacing, plane%n
```

- The grid has the finest spacing of the blocks the plane cuts. `points` bounds the points along an axis (2048 by
  default): a larger slice gets a coarser grid.
- In a coarse cell, and along the normal, the value is interpolated linearly between the centres of the cell and of its
  neighbours, ghosts included: second order, and continuous across blocks of one level. Where the neighbour is missing
  (no ghosts at a block's face) the cell keeps its own value up to the face.
- A 2D run has one slice, its middle layer of cells, taken as they are: no `normal` nor `position` needed.
- A point in no block is NaN, a hole in the plot.

## A figure

`fig%mesh_slice` takes the same arguments and draws the slice: the image of the values, colored by `set_palette` over
`set_cbrange`, the contour lines of `levels`, and the outline of a solid, filled over its cells.

```fortran
call fig%set_palette('viridis')
call fig%set_cbrange(-3._R8P, 1._R8P)
call fig%mesh_slice(mesh, '1 - (u**2 + v**2)', levels=[-2._R8P, -1._R8P, 0._R8P], body=body, iostat=iostat, iomsg=iomsg)
call fig%save('cp.html')
```

<Plot name="cb_mesh" svg :width="620" :height="520" />

The whole program is in the [cookbook](/tutorial/cookbook#a-field-of-an-amr-mesh-from-a-solver). The cells inside an
immersed body hold numbers that are no flow: they are under `body`, but they count in the automatic color range, so give
`set_cbrange`. The units of x and y are equal unless `equal=.false.`.

## From a script

The same on the files of a run, with no program: `mesh` after a file name in `plot` or `stats`.

<<< @/examples/mesh/wedge.gp{gnuplot}

<Plot name="../mesh/wedge" svg :width="720" :height="640" caption="the pressure past a wedge at Mach 1.96, computed by ADAM" />

Its options are in [Fields of a simulation](gnuplot/data#fields-of-a-simulation), the steps in
[D8. The fields of a simulation](/tutorial/05-surfaces-and-splot/08-simulation-fields).

A shadowgraph is the laplacian of the density. Three moments of a shock passing a wedge, figure 241 of Van Dyke's *An
Album of Fluid Motion* computed by ADAM, from its files on up to 1708 blocks:

<<< @/examples/mesh/shadowgraph.gp{gnuplot}

<Plot name="../mesh/shadowgraph" svg :width="960" :height="330" caption="a shock of Mach number 1.5 passing a wedge" />

With `step last` in place of a file, the newest complete checkpoint of a run: under `--watch` the figure follows a
simulation, see [Watching the fields](monitoring#watching-the-fields). From Fortran, `find_step(run, STEP_LAST, file,
found, iostat, iomsg)` gives the file.

## Along a line

```fortran
use foresight, only : mesh_line, line_field
type(mesh_line) :: line

call line_field(mesh, 'r', line, from=[0._R8P, .25_R8P, 0._R8P], to=[1._R8P, .25_R8P, 0._R8P], iostat=iostat, iomsg=iomsg)
call fig%plot(line%p(1,:), line%values, title='density at y = 0.25')      ! or against line%s, the distance
```

The values are interpolated as in a slice, along the three axes. `points` is their number, by default one per finest cell
crossed. A point outside the mesh is NaN, a gap in the curve. The coordinate along a null axis does not count.

## Line-of-sight integration and symmetry mirroring

Optical flow visualizations (shadowgraph, schlieren, interferogram) of 3D flows integrate a density derivative along a
line of sight across all AMR blocks. `los_field` integrates any derived expression along `axis` (`1=x, 2=y, 3=z`),
upsamples coarse blocks onto the finest grid with second-order linear interpolation, accumulates blocks in deterministic
geometric order (bitwise invariant to MPI rank count), and optionally mirrors the plane about the low face of a symmetry
axis (`mirror_odd=.false.` for even reflection, `.true.` for odd reflection):

```fortran
use foresight, only : los_field, mesh_plane
type(mesh_plane) :: plane

call los_field(mesh, 'grad(rho)', plane, axis=3_I4P, mirror_axis=2_I4P, iostat=iostat, iomsg=iomsg)
! or call plane%mirror(2_I4P, odd=.true.) on any slice or LOS plane
```

In scripts, use `los AXIS` in place of `slice AXIS POS`, and optionally `mirror AXIS [even|odd]`:

```gnuplot
plot 'run-000008000-proc000000.h5' mesh ghosts 2 field 'laplacian(r)' los z mirror y even
```

<Plot name="cb_los_schlieren" svg :width="620" :height="520" />

The 3D AMR line-of-sight example is in the [cookbook](/tutorial/cookbook#line-of-sight-amr-schlieren-and-mirroring). For
customizable shadowgraph, schlieren, interferogram, and 2D image filters, see [Optical Flow Visualization](/guide/optical).

## Derived fields

What is drawn is rarely what the solver stores. Wherever a field is asked for, an expression of
[gnuplot's language](gnuplot/data) may be given, its variables the fields of the mesh and its constants:

```fortran
call slice_field(mesh, '(gamma-1)*(rE-0.5*(ru**2+rv**2+rw**2)/r)', plane, iostat=iostat, iomsg=iomsg)   ! pressure
call slice_field(mesh, 'grad(r)', plane, iostat=iostat, iomsg=iomsg)                                    ! schlieren
call slice_field(mesh, 'ddx(rv/r) - ddy(ru/r)', plane, iostat=iostat, iomsg=iomsg)                      ! vorticity
```

| Operator | |
|---|---|
| `ddx(f)`, `ddy(f)`, `ddz(f)` | the derivative along an axis, 0 along a null one |
| `grad(f)` | the magnitude of the gradient |
| `laplacian(f)` | the sum of the second derivatives |
| `div(u, v [, w])` | velocity divergence $\nabla\cdot\mathbf{u}$ |
| `div_axi(u, v)` | axisymmetric divergence $\partial u/\partial x + \partial v/\partial r + v/r$ |
| `curl_x(u, v, w)`, `curl_y(u, v, w)`, `curl_z(u, v [, w])` | vorticity components $\boldsymbol{\omega} = \nabla\times\mathbf{u}$ |
| `vorticity(u, v [, w])`, `enstrophy(u, v [, w])` | $|\boldsymbol{\omega}|$ and $\frac{1}{2}|\boldsymbol{\omega}|^2$ |
| `helicity(u, v, w)` | $\mathbf{u}\cdot\boldsymbol{\omega}$ |
| `strain_rate(u, v [, w])` | strain-rate magnitude $\sqrt{2 S_{ij} S_{ij}}$ |
| `q_criterion(u, v [, w])` | Hunt–Wray–Moin $Q = \frac{1}{2}(\|\Omega\|_F^2 - \|S\|_F^2)$ |
| `lambda2(u, v [, w])` | Jeong–Hussain middle eigenvalue of $S^2 + \Omega^2$ |
| `omega_criterion(u, v [, w [, eps]])` | Liu's $\Omega = \|\Omega\|_F^2 / (\|S\|_F^2 + \|\Omega\|_F^2 + \varepsilon)$ |

All velocity-gradient operators evaluate all nine components of $\nabla\mathbf{u}$ in a single pass per block window
(uniform, rectilinear, and curvilinear). Cell-centre coordinates `coord_x`, `coord_y`, `coord_z`, `coord_r` (and bare
`x`, `y`, `z`, `r` when not shadowed by a mesh field or constant) are available in every expression. Reusable field
macros can be defined with `mesh%set_macro('u', 'ru/r')` in Fortran or as string variables (`u = "ru/r"`) in scripts.

<Plot name="cb_q_criterion_slice" svg :width="600" :height="520" />

The Taylor–Green $Q$-criterion example is in the [cookbook](/tutorial/cookbook#q-criterion-slice-of-a-3d-vortex).

`f` is any expression, operators included. Derivatives are centred differences, second order, taken on each block at its
own spacing. They read the ghost layers: each operator around another uses one more. On a block without ghosts left the
differences at its faces are one-sided, second order for the first derivatives and first order for the laplacian.

foresight knows no solver's names: `p` is not a field unless the mesh has one. An unknown name is an error that lists the
fields there are. A field whose name is not one in an expression, `rho-u`, can be asked for alone.

## Files of MOTIOn

[MOTIOn](https://github.com/szaghi/MOTIOn) writes the output of MPI solvers in HDF5, either in **XH5F v1** (carrying
self-describing metadata in `/xh5f`, one file per rank or a single shared file) or legacy **XH5F v0** (flat root
datasets with an XDMF file beside them: `wedge-000006553-proc000000.h5`, ..., `wedge-000006553.xdmf`). foresight reads
both formats natively in pure Fortran via [HDFor](install#with-hdf5) (no C `libhdf5` or `libz`):

```fortran
use foresight, only : mesh_object, xh5f_object, I4P
type(xh5f_object) :: checkpoint
type(mesh_object) :: mesh

call checkpoint%open('wedge-000006553-proc000000.h5', mesh, ghosts, [.false., .false., .true.], iostat, iomsg)
call checkpoint%load(mesh, [mesh%field_index('r')], wanted, iostat, iomsg)   ! wanted(b): the blocks to read
```

- Any rank's file names the checkpoint: the files of the other ranks are found by their names. All of them must be there:
  a missing one, by `/xh5f/ranks`, the XDMF file's list, or a gap in the numbers, is an error, never a hole in the
  picture.
- `open` reads the blocks in a single pass per rank file; `load` reads the 3D fields directly into each block's array,
  for the requested fields and blocks only.
- **XH5F v1 files (`/xh5f/version` == 1)** supply `ghosts`, `null_axis`, `time`, `iteration`, `level`, field `units`,
  run `constants`, and dataset aliases automatically (`ghosts` and `null_axis` may be omitted in `open` when present in
  the header).
- **XH5F v0 files** do not store ghost layers or null axes: both are yours to give, and a missing one is an error. A
  wrong number of layers is refused when it shows: too few make the blocks overlap, too many leave no two of them
  touching. The time is read from the XDMF file (NaN if absent) and the iteration from the HDF5 files.
- One value per cell: a vector saved as one dataset of four dimensions is refused.

## VTK XML and VTKHDF files

Through [VTKFortran](https://github.com/szaghi/VTKFortran) (XML via FoXy and VTKHDF via pure-Fortran HDFor, zero C
libraries), foresight reads and writes standard VTK formats for both structured/AMR grids (`mesh_object`) and
unstructured 2D/3D meshes (`unstructured_mesh_object`):

- **Structured/AMR Read (`read_vtk`)**: `.vti` (ImageData), `.vtr` (RectilinearGrid), `.vts` (StructuredGrid),
  `.pvti`/`.pvtr`/`.pvts` (parallel VTK XML), `.vtm`/`.vthb` (MultiBlockDataSet / XML OverlappingAMR), `.pvd`/`.series`
  (time series, `step` selects a 1-based step), and `.vtkhdf` (ImageData, RectilinearGrid, StructuredGrid,
  `OverlappingAMR`, `HyperTreeGrid`, composites, and VTKHDF time series).
- **Structured/AMR Write (`write_vtk`, `write_pvd`)**: `.vti`, `.vtr`, `.vts`, `.vtm`, `.vtkhdf` (single grid,
  multi-level `OverlappingAMR`, or `MultiBlockDataSet`), and `.pvd`/`.series` collections.
- **Unstructured Read (`read_vtk_unstructured`, `is_unstructured_vtk`)**: `.vtu` (XML ASCII/binary/appended),
  `.pvtu` (parallel multi-piece XML), `.vtkhdf` (`UnstructuredGrid`, single/multi-partition, pure-Fortran `zlib`
  deflate, and VTKHDF `Steps` time series via `HDFor`), and `.vtm`/`.pvd`/`.series` collections containing unstructured
  grids, preserving both point and cell scalar/vector arrays across linear 2D (`VTK_TRIANGLE`, `VTK_QUAD`) and 3D
  (`VTK_TETRA`, `VTK_HEXAHEDRON`, `VTK_WEDGE`, `VTK_PYRAMID`) cells.
- **Unstructured Write (`write_vtk_unstructured`, `write_pvtu_unstructured`, `write_vtk_unstructured_series`)**:
  `.vtu` (binary/ASCII/raw), `.pvtu` (parallel pieces), and `.vtkhdf` (static or multi-step time series, with optional
  pure-Fortran `zlib` compression).
- **Scripts**: `plot 'FILE' mesh ...` auto-dispatches on the file extension, so `.vtkhdf`, `.vti`, `.vtr`, `.vts`,
  `.vtu`, `.pvtu`, `.vtm`, and `.pvd` work with the same `mesh` syntax as MOTIOn XH5F checkpoints.

```fortran
use foresight, only : mesh_object, read_vtk, read_vtk_unstructured, &
                      unstructured_mesh_object, write_vtk, write_vtk_unstructured
call write_vtk('amr.vtkhdf', mesh, iostat, iomsg)
call read_vtk('amr.vtkhdf', loaded, iostat, iomsg)

call write_vtk_unstructured('mesh.vtu', umesh, iostat, iomsg)
call read_vtk_unstructured('mesh.vtkhdf', uloaded, step=3_I4P, iostat=iostat, iomsg=iomsg)
```

<Plot name="cb_vtk_amr" svg :width="600" :height="500" />

The full example is in the [cookbook](/tutorial/cookbook#vtk-xml-and-vtkhdf-amr-round-trip).

## Unstructured meshes: slicing, line probes, and nodal vortex criteria

`unstructured_mesh_object` (`foresight_unstructured` + `foresight_unstructured_ops`) brings the same slicing, probing,
derived-expression, and vortex-identification pipeline to 2D (`VTK_TRIANGLE`, `VTK_QUAD`) and 3D (`VTK_TETRA`,
`VTK_HEXAHEDRON`, `VTK_WEDGE`, `VTK_PYRAMID`) unstructured grids loaded from `.vtu`, `.pvtu`, or `.vtkhdf`:

- **BVH-accelerated slicing & probes**: `slice_unstructured`, `slice_oblique_unstructured`, and `line_unstructured`
  return the exact same `mesh_plane`, `mesh_oblique_plane`, and `mesh_line` containers as structured meshes, evaluated
  in parallel with OpenMP (`0` bit diffs across thread counts).
- **Weighted least-squares nodal gradients & operators**: `cell_to_point`, `nodal_gradient` ($1/r^2$ WLS, exact on
  linear fields across mixed cells), and `eval_unstructured_field` support all 17 differential and single-pass
  velocity-gradient operators (`ddx`/`ddy`/`ddz`, `grad`, `laplacian`, `div`, `curl_*`, `vorticity`, `enstrophy`,
  `helicity`, `strain_rate`, `q_criterion`, `lambda2`, `omega_criterion`).

```fortran
use foresight, only : line_unstructured, mesh_line, mesh_plane, read_vtk_unstructured, &
                      slice_unstructured, unstructured_mesh_object
call read_vtk_unstructured('case.vtu', um, iostat, iomsg)
call slice_unstructured(um, 'q_criterion(u, v, w)', plane, normal=3_I4P, position=0.1_R8P, iostat=iostat, iomsg=iomsg)
call line_unstructured(um, 'q_criterion(u, v, w)', ln, [0.0_R8P, 1.5_R8P, 0.1_R8P], [6.0_R8P, 1.5_R8P, 0.1_R8P], &
                       iostat=iostat, iomsg=iomsg)
```

<Plot name="cb_unstructured_slice" svg :width="820" :height="400" />

The mixed-cell unstructured Taylor–Green example is in the [cookbook](/tutorial/cookbook#unstructured-mixed-cell-q-criterion-slice-and-line-probe).

## Immersed bodies: STL and `.loop` surfaces

`surface_object` loads ASCII or binary `.stl` triangulated surfaces and 2D `.loop` polygon files (pure Fortran, no
external geometry library) and builds a flat AABB BVH for fast exact queries:

- `load(file)` / `load_stl(file)` / `load_loop(file)`: auto-detects ASCII vs binary STL or 2D `.loop` curves.
- `projected_triangles(axes, tris_2d)`: projects 3D triangles onto a 2D view plane for silhouette rendering.
- `plane_cut(normal, position, segs)`: exact triangle-plane meridian intersection segments.
- `unsigned_distance(p)`, `inside(p)`, `signed_distance(p)`, `mask_grid(x, y, normal, position, skin, mask)`:
  BVH-accelerated exact point-to-surface distance and body-skin masks for optical filters and streamlines.

```fortran
use foresight, only : surface_object
type(surface_object) :: body

call body%load('body.stl', iostat, iomsg)
call body%plane_cut(3_I4P, 0.0_R8P, segs)
d = body%signed_distance([x, y, 0.0_R8P])
```

<Plot name="cb_stl_silhouette" svg :width="640" :height="340" />

The full example is in the [cookbook](/tutorial/cookbook#stl-surface-signed-distance-and-meridian-cut).

## Streamlines on uniform and AMR slices

`foresight_streamlines` integrates 2D streamlines with normalized arc-length RK4 and $C^1$ bicubic Catmull-Rom velocity
interpolation (falling back to bilinear near boundaries and solid masks):

- **Power-clustered inflow rake (`seed_inflow_rake`)**: $r_i = y_0 + (y_1 - y_0)((i - 0.5)/N)^c$, matching IRIS
  `album3d_render.py` (`c > 1` clusters toward the symmetry axis).
- **Even Jobard-Lefer wake seeding (`trace_streamlines_even`)**: spatial occupancy grid enforcing minimum seed separation
  `spacing` and stop distance `d_test`, with optional `active_mask` (e.g. `x > x_base .and. M < wake_mach`) and
  `existing` streamline avoidance.
- **Solid-body masking**: strict cell and midpoint checking against `surface_object%mask_grid` guarantees zero
  streamline points enter a solid body.
- **Library and script**: `fig%mesh_streamlines(mesh, 'u', 'v', ...)` (or `mesh_streamlines` returning a NaN-separated
  `streamline_set`) and `plot 'FILE' mesh field 'u,v' streamlines [n N] [cluster C] [spacing S] [dir forward|backward|both]`.
- **Dense 2D Fast-LIC & Color-LIC**: for seed-free dense vector-field visualization on any structured or unstructured
  slice, call `lic_2d` / `lic_plane` / `color_lic` or use `plot 'FILE' mesh slice z 0 lic 'u' 'v' [length L] [color 'sqrt(u**2+v**2)'] [palette 'inferno']`
  (see [Optical Flow Visualization](/guide/optical#_2d-fast-lic-and-color-lic)).
- **3D Wall $C_p$/$C_f$, Loads & Surface Oil-Flow**: on triangulated body surfaces (`surface_object` / `isosurface_object`),
  use `surface_to_indexed`, `surface_cp_cf`, `integrate_surface_loads`, and `trace_surface_streamlines` for Dunavant
  force/moment integration and manifold-constrained 3D oil-flow ribbons
  (see [3D CFD & Rendering](/guide/cfd-3d#aerodynamic-wall-cp-cf-loads-and-surface-oil-flow)).

<Plot name="cb_streamlines" svg :width="640" :height="380" />

The full example is in the [cookbook](/tutorial/cookbook#rk4-streamlines-inflow-rake-and-jobard-lefer-wake).

## Publication CFD plates

`foresight_plates` composes full-bleed 2D CFD plates directly on `figure_object`, exporting identically to SVG and
standalone pure-Fortran PNG:

- **Full-bleed plates (`plate_begin`)**: zero-margin, borderless canvas with configurable background (black for
  schlieren/split plates, white for paper figures) and manual multiplot layering.
- **Split views (`plate_split`)**: upper half colored by one palette (e.g. Mach in `magma`) and lower mirrored half by
  an independent palette (e.g. schlieren in `gray`), with a symmetry-axis divider.
- **AMR block overlays (`mesh_block_outlines`, `plate_amr_levels`)**: NaN-separated block outlines and per-level
  color-coded AMR block maps with optional mirroring across the symmetry axis.
- **Translucent colorbar pills (`plate_colorbar_pill`)**: dark translucent pill embedded inside the field with
  horizontal palette ramp, min/max ticks, and crisp label.
- **Zoomed insets with callouts (`plate_inset`)**: highlight rectangle on the parent field, non-crossing callout
  connectors, and a framed zoomed inset panel at exact normalized canvas coordinates.
- **Body overlays (`plate_body_overlay`)**: filled 2D `.loop` polygons or 3D STL meridian `plane_cut` silhouettes.

![Split Mach and mirrored schlieren CFD plate with AMR blocks and colorbar pill](/examples/cb_cfd_split.png)

![Magma schlieren plate with sonic line, annotations, and zoomed apex inset](/examples/cb_cfd_inset.png)

## How it is checked

`src/tests/foresight_mesh_test.F90` checks the mesh, the files, the slices, the lines and the derivatives on small meshes
of two levels, with gfortran, nvfortran and ifx. `scripts/check_mesh.py` compares foresight with other codes on a
checkpoint of [ADAM](https://github.com/szaghi/adam)'s FLUME solver, the steady shock of a 10° wedge at Mach 1.96 (256
blocks on 6 ranks), and on a run of the figure above:

| foresight | against | Difference |
|---|---|---|
| the blocks and their values | h5py | none, bitwise |
| `r`, `grad(r)`, `laplacian(r)` on the plane, 512 x 256 points | ADAM's own Python script for schlieren and shadowgraphs | 0, 0 and 5e-16 of the largest value |
| `laplacian(r)` by a script, every checkpoint of the shock above (19 of 190 to 1708 blocks, 1024 x 768 points) | the same script | 1.2e-15 of the largest value |
| the pressure behind the shock | the oblique shock relations, 1.6963 | 1.69654 |
| a slice of a Gaussian across two levels | its formula | 3.3e-5 (relative, L2) |
