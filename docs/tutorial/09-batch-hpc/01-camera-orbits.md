---
title: 360-Degree Camera Orbits and Animation Encoding
---

# 1. 360-Degree Camera Orbits and Animation Encoding

**Goal:** Preload a 3D CFD scene once, sweep the camera smoothly through 360° around the focal point, record a
deterministic `frames.txt` manifest, and encode publication-ready H.264 MP4 or GIF animations.

## Orbiting a `scene3d_object` from Fortran

`orbit_spec_object` defines the spherical camera trajectory (`n_frames`, `elevation_deg`, `radius`, `azimuth_start_deg`,
`azimuth_span_deg`, `up`). `render_orbit` builds the geometry **once**, updates only the camera per frame, writes
zero-padded PNGs (`frame_0001.png`, ...), populates a `batch_manifest_object` (`frames.txt`), and optionally invokes
`encode_animation` (`ffmpeg`) to produce `.mp4` or `.gif`:

<<< @/examples/snippets/cb_orbit.f90{fortran}

<Plot name="cb_orbit" gif :width="480" :height="320" />

## 240-Frame Supersonic Shock Orbit (Headless CPU Benchmark)

When combined with a camera-azimuth wedge cutaway (`add_volume(..., cutaway=.true.)`), every frame rotates the
cutaway smoothly with the camera so the shock interior stays visible around the full 360° sweep:

<Plot name="fig-259-3d-orbit" gif :width="480" :height="270" />

## One-Line Command-Line Orbit

Any `scene { ... }` script can be orbited directly from the shell with `--orbit N[,EL[,R]]`:

```bash
# 120 frames, 20 deg elevation, automatic radius from camera distance, encoded to 30 fps H.264 MP4:
foresight --orbit 120,20 --out-dir orbit_frames --prefix shock --encode shock_orbit.mp4 --fps 30 scene.gp
```

If `ffmpeg` is not installed on the compute node, omit `--encode` — `foresight` writes all numbered PNGs and a
deterministic `frames.txt` manifest you can encode later on a login node or workstation:

```bash
ffmpeg -y -framerate 30 -i orbit_frames/shock_%04d.png -c:v libx264 -pix_fmt yuv420p -crf 18 shock_orbit.mp4
```

## Pitfalls

- **Auto radius (`radius <= 0`):** Leaving `radius = 0` uses the initial distance `||camera%position - camera%focal||`,
  keeping your framing identical to the static still.
- **Avoid duplicate seam frame:** `azimuth_span_deg = 360.0` steps `k = 0 .. n_frames - 1` by `360 / n_frames`, so
  frame `n_frames` loops cleanly back to frame `1` without a stutter!

**Next:** [Multi-checkpoint transient animations and live SWMR watching →](./02-transient-checkpoints)
