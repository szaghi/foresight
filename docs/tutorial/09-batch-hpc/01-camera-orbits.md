---
title: 360-Degree Camera Orbits and Animation Encoding
---

# 1. 360-Degree Camera Orbits and Animation Encoding

**Goal:** Preload a 3D CFD scene once, sweep the camera smoothly through 360° around the focal point, and encode
animations **directly in pure Fortran** (`.gif` GIF89a and lossless 24-bit `.apng` with **zero `ffmpeg` dependency**)
or optionally into H.264 `.mp4` via `ffmpeg`.

## Zero-Dependency Pure-Fortran Animated GIF89a & Lossless APNG

On air-gapped HPC compute nodes where `ffmpeg` is not installed, `gif_write_animation` (median-cut 256-color palette +
2×2 Bayer dithering + variable-width GIF89a LZW + NETSCAPE2.0 looping) and `apng_write_animation` (lossless 24-bit RGBA
`acTL`/`fcTL`/`IDAT`/`fdAT` reusing `foresight_deflate`) encode animations directly from an in-memory `rgba(4, w, h, nf)`
stack or numbered PNG frames with zero external executables:

<<< @/examples/snippets/cb_anim_gif_apng.f90{fortran}

<Plot name="cb_anim_gif_apng" gif :width="480" :height="320" caption="Zero-dependency pure-Fortran animated GIF89a orbit (also written as lossless cb_anim_gif_apng.apng)" />

### Building and running it

```bash
gfortran -O2 -fopenmp -I lib/mod cb_anim_gif_apng.f90 lib/libforesight.a -o cb_anim_gif_apng
./cb_anim_gif_apng                # writes cb_anim_gif_apng.gif and cb_anim_gif_apng.apng (no ffmpeg needed!)
```

## Orbiting a `scene3d_object` with `render_orbit` + `frames.txt`

`orbit_spec_object` defines the spherical camera trajectory (`n_frames`, `elevation_deg`, `radius`, `azimuth_start_deg`,
`azimuth_span_deg`, `up`). `render_orbit` builds the geometry **once**, updates only the camera per frame, writes
zero-padded PNGs (`frame_0001.png`, ...), and populates a deterministic `frames.txt` manifest. `encode_animation`
automatically dispatches `.gif` and `.apng` to pure Fortran (`foresight_anim`) and `.mp4`/`.mkv`/`.mov` to `ffmpeg`:

<<< @/examples/snippets/cb_orbit.f90{fortran}

<Plot name="cb_orbit" gif :width="480" :height="320" />

## 240-Frame Supersonic Shock Orbit (Headless CPU Benchmark)

When combined with a camera-azimuth wedge cutaway (`add_volume(..., cutaway=.true.)`), every frame rotates the
cutaway smoothly with the camera so the shock interior stays visible around the full 360° sweep:

<Plot name="fig-259-3d-orbit" gif :width="480" :height="270" />

## One-Line Command-Line Orbit

Any `scene { ... }` script can be orbited directly from the shell with `--orbit N[,EL[,R]]`:

```bash
# Pure-Fortran animated GIF or lossless APNG (zero ffmpeg required on compute nodes!):
foresight --orbit 72,20 --out-dir orbit_frames --prefix shock --encode shock_orbit.gif  --fps 18 scene.gp
foresight --orbit 72,20 --out-dir orbit_frames --prefix shock --encode shock_orbit.apng --fps 18 scene.gp

# Optional H.264 MP4 via ffmpeg:
foresight --orbit 120,20 --out-dir orbit_frames --prefix shock --encode shock_orbit.mp4 --fps 30 scene.gp
```

| Format | Encoder | Best for |
|---|---|---|
| `.gif` | **Pure Fortran** (`foresight_anim`, zero deps) | Slides, GitHub PRs, documentation, air-gapped HPC nodes (small size, universal support) |
| `.apng` | **Pure Fortran** (`foresight_anim`, zero deps) | Lossless 24-bit RGBA scientific colormaps where 256-color quantization is unacceptable |
| `.mp4` | Optional `ffmpeg` (`libx264`, `yuv420p`) | Long 1080p/4K 240+ frame conference movies with compact H.264 compression |

## Pitfalls

- **Auto radius (`radius <= 0`):** Leaving `radius = 0` uses the initial distance `||camera%position - camera%focal||`,
  keeping your framing identical to the static still.
- **Avoid duplicate seam frame:** `azimuth_span_deg = 360.0` steps `k = 0 .. n_frames - 1` by `360 / n_frames`, so
  frame `n_frames` loops cleanly back to frame `1` without a stutter.

Reference: [Batch Time-Series & Animations](/guide/animations), [Output Formats](/guide/output-formats).
**Next:** [Multi-checkpoint transient animations and live SWMR watching →](./02-transient-checkpoints)
