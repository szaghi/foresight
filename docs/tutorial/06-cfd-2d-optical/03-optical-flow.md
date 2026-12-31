---
title: Optical Flow Diagnostics (Schlieren, Shadowgraph, Interferogram)
---

# 3. Optical Flow Diagnostics

**Goal:** Turn raw CFD density slices or 3D LOS integrals into publication-grade wind-tunnel schlieren (vertical,
horizontal, oblique knife-edge, Toepler dark-field, and rainbow HSV), shadowgraphs (`linear`, `tanh`, signed `log1p`),
and infinite- or finite-fringe Mach–Zehnder interferograms.

## Schlieren Knife-Edge Orientation, Dark-Field, and Rainbow Modes

Real wind-tunnel schlieren setups place a knife edge at angle $\theta$ (or a central dark-field stop, or a color
filter) in the focal plane. `schlieren_directional` and `schlieren_rainbow` model every mode directly from `(gx, gy)`
($=\partial\rho/\partial x, \partial\rho/\partial y$):

<<< @/examples/snippets/cb_optical_schlieren_knives-knives.f90{fortran}

<Plot name="cb_optical_schlieren_knives" png dark :width="1140" :height="620" />

- **`knife_angle = 0`** (vertical knife): senses $\partial\rho/\partial x$ (bow shock bright symmetrically).
- **`knife_angle = 90`** (horizontal knife): senses $\partial\rho/\partial y$ (upper and lower bow shock opposite polarity).
- **`cutoff`** $\in [0, 1]$: undisturbed light-source transmission (`0.5` = mid-gray background, `0.25` = high sensitivity).
- **`mode = 'darkfield'`**: blocks undisturbed light completely (`0.0` background) and lights up deflections symmetrically.
- **`schlieren_rainbow`**: maps gradient direction to HSV hue (180° opposite colors for opposite directions) and magnitude to saturation.

## Shadowgraph Tone Curves & Finite-Fringe Interferograms

Shadowgraphs respond to the density Laplacian $-\nabla^2\rho$ (`shadowgraph_filter`), while interferograms map
optical path difference directly to bright/dark fringes (`interferogram_filter` for infinite-fringe isopycnics,
`interferogram_finite` for tilted-mirror reference carrier fringes):

<<< @/examples/snippets/cb_optical_shadow_interf-shadow_interf.f90{fortran}

<Plot name="cb_optical_shadow_interf" png dark :width="1020" :height="680" />

## Nonlinear Curved-Ray Gladstone–Dale Raytracing & Oblique LOS

When density gradients are strong enough to bend light rays into caustics — or when you need an arbitrary oblique
viewing angle through a 3D density volume — call `optical_raytrace_volume(vol, spec, res)` (CPU OpenMP and FUNDAL GPU
`DEV_OAC` / `DEV_OMP`):

<<< @/examples/snippets/cb_optical_curved_caustic-curved_ray.f90{fortran}

<Plot name="cb_optical_curved_caustic" png dark :width="1020" :height="760" />

## Synthetic Background-Oriented Schlieren (BOS)

Pair `optical_raytrace_volume` (or 2D projected gradients) with `bos_background_pattern` and `bos_from_deflections`
to synthesize reference/flow BOS speckle plates for direct comparison or PIV cross-correlation validation:

<<< @/examples/snippets/cb_optical_bos-bos.f90{fortran}

<Plot name="cb_optical_bos" png dark :width="1020" :height="760" />

## Archival Photographic Plates (Grain, Vignette, and Body Masking)

Combining `interferogram_filter` (or `schlieren_filter`) with deterministic SplitMix64 `film_grain`, `vignette`, and a
`.loop`/STL body mask reproduces archival wind-tunnel plates (Van Dyke / IRIS) byte-identically across compilers:

<<< @/examples/snippets/cb_iris_interferogram-plate.f90{fortran}

<Plot name="cb_iris_interferogram" png :width="820" :height="660" />

## One-Line Script Equivalents

Every optical preset and parameter is available directly in `plot ... mesh optical ...` (on both structured and
unstructured meshes):

```gnuplot
plot 'run.vtkhdf' mesh field 'r'            slice z 0 optical schlieren knife 45 cutoff 0.5 gain 1.8
plot 'run.vtkhdf' mesh field 'r'            slice z 0 optical schlieren darkfield cutoff 0.05
plot 'run.vtkhdf' mesh field 'r'            slice z 0 optical schlieren rainbow gain 4.5
plot 'run.vtkhdf' mesh field 'laplacian(r)' los z     optical shadowgraph tone log1p gain 10 blur 0.6
plot 'run.vtkhdf' mesh field 'r'            slice z 0 optical interferogram fringe 0.12 ref 1.0 finite carrier_spacing 0.25
```

## Pitfalls

- **Mask the solid body first (`mask=mask`):** Unmasked immersed-boundary jumps dominate the 99th percentile and flatten
  shock contrast.
- **Symmetry parity:** Mirror `r`, `grad(r)`, `laplacian(r)`, and `ddx(r)` with `even` across $y = 0$, but mirror
  `ddy(r)` with `odd` — or mirror `r` (`even`) *before* applying `optical schlieren knife/rainbow`. See the complete
  [Optical Flow Visualization reference](/guide/optical).

**Next:** [Streamlines and full-bleed publication plates →](./04-streamlines-and-plates)
