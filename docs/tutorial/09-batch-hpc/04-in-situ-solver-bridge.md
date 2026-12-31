---
title: In-Situ CFD Solver Bridge (Zero-Copy CPU, FUNDAL GPU & MPI)
---

# 4. In-Situ CFD Solver Bridge (Zero-Copy CPU, FUNDAL GPU & MPI)

**Goal:** Render 2D slices, oblique cuts, 3D line-of-sight optical plates, and sort-last composited 3D scenes directly
from a live MPI/GPU CFD solver's memory every `cadence` time steps — writing **zero** checkpoint files to disk and
never performing a full 3D device-to-host copy.

## Architecture: Zero `use mpi` in Serial Builds

All MPI routines live exclusively in `src/mpi/foresight_mpi_insitu.F90` (excluded from serial `libforesight.a`,
`bin/foresight`, and `fpm`). Serial binaries retain zero `libmpi`, GPU, HDF5, or zlib runtime dependencies.

| Layer | Module | Purpose |
|---|---|---|
| Zero-copy CPU view | `foresight_mesh` (`set_field_view`) | Bind a `mesh_object` block directly to solver `real(R8P), target` arrays with zero allocation or copy |
| FUNDAL GPU-resident ADAM slicer | `foresight_insitu_device_kernels` | Slice `q_gpu(nb, 1-ngc:ni+ngc, 1-ngc:nj+ngc, 1-ngc:nk+ngc, nv)` on GPU (`DEV_OAC` / `DEV_OMP`) or CPU; only the compact 2D `(nu, nv)` image crosses PCIe |
| MPI in-situ bridge | `src/mpi/foresight_mpi_insitu.F90` | Isolated `MPI_Comm_dup`, step cadence (`should_trigger`, `mpi_insitu_step_3d`), `O(W·H)` distributed 2D/optical reductions, and `O(log P)` sort-last 3D opaque + visibility-ordered volume compositing |

## Zero-Copy Views, ADAM Device Slicing, and Sort-Last Compositing

The standalone serial recipe below demonstrates all three building blocks: binding zero-copy views (`set_field_view`)
directly into a solver's 5D block array `q(nb, ni+2*ngc, nj+2*ngc, nk+2*ngc, nv)`, slicing `|grad(rho)|` with
`slice_adam_device_blocks`, and Z-buffer compositing four rank-colored vortex partitions with global 3D annotations:

<<< @/examples/snippets/cb_insitu_composite-insitu.f90{fortran}

<Plot name="cb_insitu_composite" png :width="960" :height="640" caption="4-partition sort-last 3D Q-criterion composite (color-coded by rank) over an ADAM-layout |grad(rho)| floor slice with global axes, triad, and scale bar" />

## Integrating Into an MPI + FUNDAL GPU Solver (ADAM/FLUME/FNL)

Attach `insitu_bridge_object` once during solver initialization (it duplicates your communicator via `MPI_Comm_dup` so
visualization collectives can never collide with solver messages), and invoke the bridge inside your time-stepping loop:

```fortran
use foresight_mpi_insitu, only : INSITU_OP_GRAD, insitu_bridge_object, &
                                 mpi_insitu_slice_adam_device, mpi_insitu_step_3d
use foresight_render3d,   only : scene3d_object
use foresight_mesh_slice, only : mesh_plane
use mpi_f08

type(insitu_bridge_object) :: viz
type(mesh_plane)           :: schlieren_2d
type(scene3d_object)       :: local_scene
logical                    :: rendered

! 1. Once at solver startup: isolated communicator + render every 50 steps
call viz%init(solver_comm, cadence=50_I8P)

! 2. Inside the time-stepping loop (non-trigger steps early-return in nanoseconds)
do step = 0_I8P, n_steps
   call advance_rk_step(q_gpu, dt)

   if (viz%should_trigger(step)) then
      ! Option A: GPU-resident ADAM slice — zero 3D D2H transfer (only 2D slice crosses PCIe)
      call mpi_insitu_slice_adam_device(viz, nb, ni, nj, nk, ngc, nv, q_gpu, &
                                        bmin, dxyz, normal=3_I4P, position=0.0_R8P, &
                                        nu=1024_I4P, nv_pix=512_I4P, var_id=1_I4P, &
                                        global_plane=schlieren_2d, op_id=INSITU_OP_GRAD, &
                                        q_on_device=.true.)

      ! Option B: Sort-last 3D opaque + visibility-ordered volume compositing -> PNG on rank 0
      call build_local_scene(local_scene, ...)
      call mpi_insitu_step_3d(viz, step, local_scene, prefix='wake', &
                              rendered=rendered, iostat=ios, iomsg=msg, out_dir='frames')
   endif
enddo

call viz%free()
```

### Distributed Operations & Communication Cost

| Routine | Operation | Communication | Parity vs. Serial |
|---|---|---|---|
| `mpi_insitu_slice` | Axis-aligned 2D slice (any `field_expression`) | `O(W·H)` `MPI_Reduce` | `<= 1e-12` (bit-exact on disjoint blocks) |
| `mpi_insitu_oblique` | Arbitrary oblique 2D plane | `O(W·H)` `MPI_Reduce` | `<= 1e-12` |
| `mpi_insitu_optical` | 3D line-of-sight integral + shadowgraph/schlieren/interferogram | `O(W·H)` `MPI_SUM` | `<= 1e-12` |
| `mpi_insitu_slice_adam_device` | Direct GPU/CPU slice on ADAM `q_gpu(nb, ...)` (`VAR`, `GRAD`, `LAPL`, `VMAG`) | `O(W·H)` `MPI_Reduce` (zero 3D D2H) | Exact FP32 |
| `mpi_insitu_render3d` | Sort-last 3D opaque Z-buffer + disjoint tree or overlapping/nested-AMR slab Beer–Lambert volume compositing | `O(log P)` tree (disjoint) or `O(W·H)` slab `MPI_SUM` (overlapping/AMR) | `0` byte diff (opaque), `100% <= 1/255` (disjoint, overlapping & AMR) |

### Overlapping Sub-Volumes and Nested AMR (`amr_level`)

When MPI ranks own overlapping 3D domains (interleaved oblique partitions, multi-field plumes) or nested fine-in-coarse
AMR hierarchies, tag refined blocks with `amr_level` in `add_volume(..., amr_level=L)` (`0` = coarsest):

- `mpi_insitu_render3d` exchanges every rank's volume AABB, view-depth span $[z_{\min}, z_{\max}]$, and `amr_level` via `MPI_Allgather`.
- **Disjoint fast path:** when rank depth intervals do not overlap and `max(amr_level) == 0`, it runs the single-pass $O(\log P)$ binary-tree Porter–Duff merge with zero overhead.
- **Overlapping & nested-AMR path:** when depth intervals overlap or `amr_level > 0`, it partitions the view-depth span into slabs, excludes higher-`amr_level` bounding boxes from coarser ranks (eliminating double-counted optical depth), and sums Beer–Lambert optical depth and emission weight ($\tau_{\text{tot}} = \sum_r \tau_r$) across ranks per slab.

<<< @/examples/snippets/cb_insitu_amr_composite-amr.f90{fortran}

<Plot name="cb_insitu_amr_composite" png :width="800" :height="560" caption="2-level nested AMR volume (coarse level-0 outer shock with automatic fine-box masking + fine level-1 core) combined with an overlapping Beer-Lambert plume" />

### GPU-Aware MPI Environment Toggle

By default, `insitu_bridge_object` stages compact 2D slices and pixel buffers on host memory before MPI collectives
(guaranteed safe on every MPI stack, including WSL2 and non-CUDA-aware builds). On HPC clusters with CUDA-aware
OpenMPI / HPC-X, opt in via:

```bash
export FORESIGHT_GPU_AWARE_MPI=1
```

## Pitfalls

- **Non-blocking solver life-cycle:** Always pass `target` arrays to `set_field_view` and keep the backing array
  allocated until slicing/extraction finishes — `set_field_view` stores a non-owning pointer (`v_view => values`).
- **Global annotations in sort-last 3D:** Enable `set_axes_box`, `set_triad`, or `set_scalebar` on `local_scene` on
  all ranks; `mpi_insitu_render3d` reduces the true global bounding box across `bridge%comm` and draws annotations once
  on rank 0 so axes and ticks match the complete distributed domain.

**Where to go next:** Browse the [Gallery](/guide/gallery), copy single-task recipes from the
[Cookbook](/tutorial/cookbook), or inspect exact signatures in the [API Reference](/guide/api-reference).
