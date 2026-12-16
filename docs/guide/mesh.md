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
included. `set_curvilinear` declares a curvilinear block: it can be counted, not drawn yet.

Every call returns `iostat`, 0 or 1 with the reason in `iomsg`: a field of the wrong shape, negative ghosts, a spacing
that is not positive. `check` looks at the mesh as a whole: a block not given, two blocks of one name, two interiors that
overlap.
