---
title: OpenMP and MPI Cluster Batch Post-Processing
---

# 3. OpenMP and MPI Cluster Batch Post-Processing

**Goal:** Scale headless CFD post-processing across all CPU cores on a node with bit-exact OpenMP (`foresight-gnu-omp`
/ `foresight-intel-omp`) and across multiple cluster nodes with rank-per-frame MPI (`foresight-mpi-gnu` /
`foresight-mpi-intel`), with zero MPI dependency in serial builds.

## Shared-Memory OpenMP (`default(none)`, 0 Bit Diffs)

Every compute-intensive CFD extraction and 3D rendering kernel in `foresight` is parallelized with OpenMP using
`default(none)` and deterministic serial reduction/binning order, guaranteeing **bit-identical** PNGs and numeric
outputs across 1, 4, 8, and 16 threads:

- Axis-aligned slices (`paint_plane`, `slice_unstructured`), oblique cuts (`slice_oblique_field`,
  `slice_oblique_unstructured`), and 3D line-of-sight integration (`accumulate_plane_los`)
- 3D Marching Cubes (`extract_mesh`) and AMR volume pooling (`pool_mesh`)
- 3D volume Gaussian blur, 8-bit log quantization, 32×32 Z-buffer tile rasterization + SSAO + SSAA, and 8×8×8
  brick-skipping volume raycasting

Build the OpenMP CLI binary and run with `OMP_NUM_THREADS`:

```bash
fobis build --mode foresight-gnu-omp      # or --mode foresight-intel-omp
OMP_NUM_THREADS=16 bin/foresight --orbit 120,20 --out-dir frames scene.gp
```

Measured single-node scaling on an 8-core / 16-thread CPU (`gfortran 16.2.0 -O2 -fopenmp`, 1280×720 composite volume +
isosurface): **6.7×–9.3× speedup** with **0 byte diffs** vs. 1 thread (see [3D CFD & Rendering](/guide/cfd-3d#openmp-block-tile-parallelism)).

## Distributed-Memory MPI (`foresight-mpi`)

For large 360° orbits or hundreds of transient checkpoints on an HPC cluster, `src/mpi/foresight_mpi_batch.F90` adds
zero-overhead rank-per-frame distribution and collective `HDFor` `mpi_store` XH5F v1 loading (`mpi_batch_orbit`,
`mpi_batch_transient`, `mpi_load_xh5f_shared`):

- **Strict isolation:** `src/mpi/` is excluded from all serial modes (`ldd bin/foresight` has **0** `libmpi`, `libhdf5`,
  or `libz` dependencies).
- **Rank-per-frame parity:** Rank `r` renders frames `r + 1, r + 1 + P, ...`, and rank `0` writes the canonical
  `frames.txt` manifest and optionally invokes `ffmpeg` — producing **0 byte difference** between 1 MPI rank and $N$
  MPI ranks.

Build and run the MPI binary:

```bash
fobis build --mode foresight-mpi-gnu      # or --mode foresight-mpi-intel
mpirun -np 4 -x OMP_NUM_THREADS=8 bin/foresight-mpi \
   --orbit 240,20 --out-dir orbit_frames --encode orbit.mp4 --fps 30 scene.gp
```

## Example SLURM Batch Script (Hybrid MPI + OpenMP)

```bash
#!/bin/bash
#SBATCH --job-name=foresight-post
#SBATCH --nodes=2
#SBATCH --ntasks-per-node=4
#SBATCH --cpus-per-task=8
#SBATCH --time=00:20:00
#SBATCH --output=foresight-%j.out

export OMP_NUM_THREADS=$SLURM_CPUS_PER_TASK
export OMP_PROC_BIND=close
export OMP_PLACES=cores

# 1. Render 240-frame 3D camera orbit across 8 MPI ranks x 8 OpenMP threads (64 cores total)
srun bin/foresight-mpi \
   --orbit 240,20 --out-dir orbit_frames --prefix shock \
   --encode shock_orbit.mp4 --fps 30 scene.gp

# 2. Render 200-step transient optical schlieren sequence across all checkpoints
srun bin/foresight-mpi \
   --frames 0:1000:5 --run out/case --out-dir transient_frames --prefix schlieren \
   --encode transient_schlieren.mp4 --fps 24 schlieren_template.gp
```

## Pitfalls

- **Oversubscribing threads:** When running hybrid MPI + OpenMP, set `OMP_NUM_THREADS = cores_per_node / ntasks_per_node`
  (e.g. 2 ranks × 8 threads on a 16-core node) so ranks do not contend for L3 cache or hyperthreads.
- **No GPU / X11 required:** Because `foresight` renders 100% headlessly on CPU with zero OpenGL/EGL/Xvfb, batch jobs
  run on standard CPU partitions without GPU allocations or virtual display hacks.

**Next:** [4. In-Situ CFD Solver Bridge (Zero-Copy CPU, FUNDAL GPU & MPI)](./04-in-situ-solver-bridge) — render 2D
slices, optical diagnostics, and sort-last 3D scenes directly from a live MPI/GPU solver without writing checkpoints.
