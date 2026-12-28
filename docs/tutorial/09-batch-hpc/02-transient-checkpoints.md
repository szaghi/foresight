---
title: Multi-Checkpoint Transient Animations and SWMR Watching
---

# 2. Multi-Checkpoint Transient Animations and SWMR Watching

**Goal:** Automatically discover a time series of CFD checkpoints (`.h5`, `.vti`, `.vtu`, `.vtkhdf`, `.pvd`), render
every step through a single script template, and monitor live-writing HDF5 runs safely via `HDFor` SWMR probing.

## Batch Transient Rendering (`discover_checkpoints` + `render_transient_script`)

`discover_checkpoints` scans a run prefix for numbered checkpoints (supporting ADAM/MOTIOn XH5F
`prefix-000000100-proc000000.h5`, VTK `prefix_0001.vtu`/`.vti`, and `.vtkhdf`/`.pvd` series), sorts them by step
index, and filters by a Python-style frame range (`'0:200:5'` or `'all'`). `render_transient_script` substitutes
`{FILE}`, `{STEP}`, `{INDEX}`, and `{OUT}` into your script template for every checkpoint:

<<< @/examples/snippets/cb_transient.f90{fortran}

<Plot name="cb_transient" gif :width="480" :height="270" />

The same workflow renders 3D transient shock establishment sequences headlessly on CPU:

<Plot name="fig-259-3d-transient" gif :width="480" :height="270" />

## Command-Line Transient Batch Mode

Drive the exact same checkpoint sweep directly from the CLI with `--frames` and `--run`:

```bash
# Render steps 0..500 every 10th checkpoint using template.gp (which references {FILE} and {OUT}):
foresight --frames 0:500:10 --run out/wake --out-dir frames --prefix wake \
          --encode wake.mp4 --fps 24 template.gp
```

Inside `template.gp`, use `{FILE}` for the current checkpoint and `{OUT}` for the numbered output frame:

```gnuplot
set terminal png size 1280,720
set output '{OUT}'
set palette magma
set cbrange [0:1]
plot '{FILE}' mesh field 'r' slice z 0 optical schlieren knife 0 cutoff 0.5
```

## Live SWMR Watching While the Solver Runs

When a CFD solver writes HDF5/XH5F checkpoints during an active run, reading a half-written file would fail or corrupt
a plot. `xh5f_swmr_probe` and `xh5f_swmr_watcher` (`foresight_mesh_xh5f`, built on pure-Fortran `HDFor`) validate the
HDF5 superblock and completed rank set before triggering a render, and `foresight --watch` automatically waits for the
newest complete checkpoint (`mesh step last`):

```bash
foresight --watch live_schlieren.gp
```

## Pitfalls

- **Lock color ranges (`set cbrange [lo:hi]`):** Never leave autoscaled colorbars in transient animations or the
  palette will flicker from frame to frame.
- **Zero-padding frame indices:** `frame_filename` uses 4-digit zero padding (`%04d`, expanding automatically above
  9999) so `ffmpeg` and lexicographic tools always sort frames in exact chronological order.

**Next:** [OpenMP and MPI cluster batch scaling →](./03-openmp-and-mpi)
