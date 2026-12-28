---
title: Optical Flow Visualization
---

# Optical Flow Visualization

`foresight_optical` provides pure-Fortran optical flow diagnostics matching classic wind-tunnel imaging (shadowgraph,
schlieren, infinite-fringe interferogram) and composable 2D image filters, with numerical parity ($\le 10^{-12}$) against
[ADAM](https://github.com/szaghi/adam)'s IRIS optical scripts.

<Plot name="cb_optical_trio" svg :width="960" :height="340" />

The three-panel bow-shock recipe is in the [cookbook](/manual/cookbook#optical-flow-trio-shadowgraph-schlieren-interferogram).

## Optical presets

| Routine | Formula | Default parameters |
|---|---|---|
| `shadowgraph_filter(lap, out, ...)` | Linear: `-lap` clipped symmetrically to `[-m, m]` from `[clip_lo, clip_hi]`. Photographic (`tanh_map=.true.`): `0.5 + 0.5 * tanh(gain * gaussian_blur(-lap / scale, blur_sigma))` | `clip_lo=1`, `clip_hi=99` (99.3 tanh), `gain=1.6` |
| `schlieren_filter(grad, out, ...)` | Exponential (`exp_map=.true.`): `(1 - exp(-gain * g_eff)) ** gamma` with optional `cutoff` deadband, `blur_sigma`, `invert`, `grain`, `vignette_strength`, and optional directional delegation via `gy`, `knife_angle`, `mode`. Linear (`exp_map=.false.`): percentile-clipped `[clip_lo, clip_hi]` | `gain=6.0`, `clip_hi=99.7`, `gamma=1.0` |
| `schlieren_directional(gx, gy, out, ...)` | Knife-edge (`mode='knife'`): `g_theta = cos(theta)*gx + sin(theta)*gy`, `clamp(cutoff + 0.5*tanh(gain*g_theta/scale), 0, 1)`. Also `mode='magnitude'` and Toepler `mode='darkfield'` (symmetric central stop) | `knife_angle=0`, `cutoff=0.5` (knife) / `0.05` (darkfield), `gain=1.6` / `6.0` |
| `schlieren_rainbow(gx, gy, r, g, b, ...)` | Howes color rainbow schlieren: HSV hue `atan2(gy, gx)/(2*pi)` (180° opposite hues for opposite gradients), magnitude-driven saturation on white (`invert=.false.`) or black (`invert=.true.`) | `gain=4.0`, `clip_hi=99.5`, `cutoff=0.0` |
| `interferogram_filter(rho, fringe, rho_ref, out)` | `cos^2(pi * (rho - rho_ref) / fringe)` (1 on freestream, 0 on dark half-integer fringes) | exact `fringe`, `rho_ref` |
| `fringe_count(rho, extent, points, fringe, rho_ref)` | Integer count of dark half-integer crossings along an arbitrary 2D polyline (bilinear sampling) | `samples=4000` |

## Composable 2D filters

- `optical_percentile(img, pct [, mask])`: exact linear-interpolated percentile over finite unmasked pixels.
- `percentile_clip(img, lo_pct, hi_pct, out [, vmin, vmax, normalize, mask])` and `symmetric_range(img, lo_pct, hi_pct, vmax [, mask])`.
- `tone_map(img, mode, out [, gain, scale, offset])`: `'tanh'`, `'exp'`, or `'log1p'`.
- `gaussian_blur(img, sigma, out)`: separable 2D Gaussian convolution with reflect-edge padding (`truncate = 4.0`).
- `body_mask(img, mask [, fill_value])`: mask immersed-body skin cells before contrast normalization.
- `crop_image(img, extent, win, out, out_extent)` and `crop_plane(plane, win, out)`: crop to a physical window `[x0, x1, y0, y1]`.
- `film_grain(img, amplitude [, seed])` and `vignette(img, strength)`: deterministic SplitMix64 photographic plate grain (byte-identical across compilers) and radial darkening.

## Script syntax

Optical presets chain directly onto any `plot 'FILE' mesh` slice or line-of-sight integral:

```gnuplot
plot 'run.h5' mesh ghosts 2 field 'laplacian(r)' los z mirror y optical shadowgraph tanh 1.6
plot 'run.h5' mesh ghosts 2 field 'grad(r)'      slice z 0      optical schlieren gain 6.0 invert
plot 'run.h5' mesh ghosts 2 field 'r'            slice z 0      optical schlieren knife 45 cutoff 0.5 gain 1.8
plot 'run.h5' mesh ghosts 2 field 'r'            slice z 0      optical schlieren darkfield cutoff 0.05
plot 'run.h5' mesh ghosts 2 field 'r'            slice z 0      optical schlieren rainbow gain 4.5
plot 'run.h5' mesh ghosts 2 field 'r'            los z          optical interferogram fringe 0.08 ref 1.4
```

<Plot name="cb_optical_schlieren_knives" png :width="1140" :height="620" />

See [CFD Fields](/guide/mesh) for mesh loading, velocity-gradient vortex criteria, and 3D line-of-sight integration.
