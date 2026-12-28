---
title: Streamlines and Publication CFD Plates
---

# 4. Streamlines and Publication CFD Plates

**Goal:** Trace 2D RK4 streamlines around immersed bodies (power-clustered inflow rakes + Jobard–Lefer evenly spaced
wake filling) and compose multi-layer ADAM/IRIS-grade full-bleed publication plates with AMR grid overlays, zoomed
insets, and translucent colorbar pills.

## 2D RK4 Streamlines with Solid-Body Masking

`seed_inflow_rake` generates inflow seeds clustered near the stagnation streamline; `trace_streamlines` integrates them
with C1 bicubic Catmull–Rom RK4; and `trace_streamlines_even` fills recirculation wakes via Jobard–Lefer minimum
separation while stopping strictly outside solid masks (`surface_object`):

<<< @/examples/snippets/cb_streamlines-streamlines.f90{fortran}

<Plot name="cb_streamlines" svg :width="640" :height="380" />

## Full-Bleed Split Plates with Color-Coded AMR Blocks

`foresight_plates` (`plate_begin`, `plate_split`, `plate_amr_levels`, `plate_body_overlay`, `plate_colorbar_pill`,
`plate_inset`) eliminates margins and composes publication plates directly into pure-Fortran PNGs (zero `libcairo`,
`libpng`, or Python):

<<< @/examples/snippets/cb_adam_amr_split-plate.f90{fortran}

<Plot name="cb_adam_amr_split" png :width="920" :height="760" />

## Photographic Schlieren + Streamline Split Plate & Zoomed Insets

Pair photographic schlieren (top) with inflow + wake streamlines (bottom), or add callout arrows, sonic lines, and
zoomed apex insets (`plate_inset`):

<<< @/examples/snippets/cb_iris_schlieren_plate-plate.f90{fortran}

<Plot name="cb_iris_schlieren_plate" png :width="960" :height="700" />

<Plot name="cb_cfd_inset" png :width="900" :height="500" />

## Pitfalls

- **Body mask clearance:** When seeding streamlines near an STL or `.loop` body, expand the solid mask by ~0.5–1 cell
  (`body_skin`) so RK4 stages never sample inside immersed ghost cells.
- **Colorbar pills on dark/light regions:** `plate_colorbar_pill` draws a translucent rounded pill behind the scale bar
  so ticks stay legible over both dark shock cores and bright freestream regions.

**Next:** [Tutorial 7: Unstructured Meshes →](/tutorial/07-unstructured-meshes/01-reading-vtu-vtkhdf)
