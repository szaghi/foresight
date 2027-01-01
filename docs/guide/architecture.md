---
title: Architecture
---

# Architecture

```mermaid
flowchart TD
    CLI["foresight / foresight-mpi<br/>CLI, --watch, --orbit, --frames"] --> SCRIPT
    CLI --> BATCH["foresight_batch / mpi_batch<br/>orbits, transients, ffmpeg"]
    SCRIPT["foresight_script<br/>gnuplot subset + scene DSL"] --> TOKENS["foresight_tokens<br/>lexer"]
    SCRIPT --> DATA["foresight_datafile<br/>data files"]
    DATA --> EXPR["foresight_expression<br/>using & field expressions"]
    SCRIPT --> MESH["foresight_mesh_source<br/>CFD fields of a script"]
    MESH --> XH5F["foresight_mesh_xh5f<br/>HDFor XH5F v0/v1 + SWMR"]
    MESH --> VTK["foresight_io_vtk<br/>VTKFortran XML / VTKHDF"]
    MESH --> FIELDS["foresight_mesh_fields / _slice<br/>derived fields, vortex criteria, LOS"]
    FIELDS --> EXPR
    FIELDS --> OPT["foresight_optical / _streamlines / _plates<br/>shadowgraph, schlieren, RK4, plates"]
    FIELDS --> CFD3D["foresight_isosurface / _volume / _surface<br/>Marching Cubes, pooling, STL BVH"]
    CFD3D --> R3D["foresight_render3d / _volume_render<br/>OpenMP 3D Z-buffer + volume raycaster"]
    BATCH --> R3D
    BATCH --> SCRIPT
    SCRIPT --> SMOOTH["foresight_smooth<br/>smooth filters"]
    SCRIPT --> CALC["foresight_fit / _stats<br/>fit, stats"]
    EXPR --> MATH["foresight_mathlib<br/>special functions"]
    SCRIPT --> FIG
    USER["your Fortran solver"] --> FIG
    USER --> FIELDS
    USER --> R3D
    FIG["foresight_figure<br/>panels, gnuplot-like API"] --> AXES
    AXES["foresight_axes<br/>layout, key, series drawing"] --> AXIS["foresight_axis<br/>ranges, autoscale"]
    AXES --> SERIES["foresight_series / _style"]
    AXES --> READOUT["foresight_readout<br/>seven-segment glass"]
    AXES --> VIEW3D["foresight_view3d / _pm3d / _contour<br/>gnuplot 3D splot engine"]
    AXES --> NOTES["foresight_annotations<br/>labels, arrows, objects"]
    AXIS --> TICKS["foresight_ticks<br/>gnuplot steps, exact labels"]
    AXES --> BACKEND
    BACKEND["foresight_backend<br/>abstract device"] --> SVG["backend_svg"]
    SVG --> HTML["backend_html<br/>+ embedded viewer.js"]
    BACKEND --> PNG["backend_png<br/>pure-Fortran raster PNG"]
    BACKEND --> PDF["backend_pdf / texpicture<br/>embedded fonts + cairolatex"]
    BACKEND --> DUMB["backend_dumb / _block<br/>text, Unicode blocks, Braille"]
```

## Layers

- **Interpreter** (`foresight_script` facade + sibling modules `foresight_script_state`, `foresight_script_util`,
  `foresight_script_loops`, `foresight_script_set_axes`, `foresight_script_set_style`, `foresight_script_unset`,
  `foresight_script_annotations`, `foresight_script_binary`, `foresight_script_commands`, `foresight_script_plot`,
  `foresight_script_splot`, `foresight_script_plot_helpers`; plus `foresight_tokens`, `foresight_datafile`,
  `foresight_expression` / `foresight_expression_ops` / `foresight_expression_builtins`, `foresight_smooth`,
  `foresight_hulls`, `foresight_time`, `foresight_fit`, `foresight_stats`): turns gnuplot statements into calls of the
  figure API. It lives in the library, so the command line tool is a thin shell and Fortran code can run scripts too.
  Errors are returned, not stopped on, which lets a watch loop survive a bad cycle.
- **Model** (`foresight_figure`, `foresight_figure_options`, `foresight_axes` facade + sibling modules
  `foresight_axes_state`, `foresight_axes_layout`, `foresight_axes_draw`, `foresight_axes_3d`,
  `foresight_axes_3d_project`; plus `foresight_axis`, `foresight_series`, `foresight_style`, `foresight_theme`,
  `foresight_annotations`): panels, axes with gnuplot range semantics, series with their style, labels, arrows and
  objects, the page colors of a theme. Every non-font-table source module stays strictly under **3,500 LOC** using
  plain sibling modules (no F2008 submodules) so parallel builds scale across cores on all compilers.
- **3D** (`foresight_view3d`, `foresight_pm3d`, `foresight_contour`, `foresight_dgrid3d`): gnuplot's
  3D transform and layout (graph3d), the pm3d quadrangles in gnuplot's order with its z clipping and lighting
  (pm3d.c), the contour lines (contour.c), the gridding of scattered data (dgrid3d). A 3D view is
  drawn as gnuplot's painter does: series projected to the page, the pm3d, zerrorfill, boxes and polygons of a view in
  one depth queue (`pm3d_queue`) sorted farthest first.
- **Math** (`foresight_mathlib`, `foresight_specfun`, `foresight_gammafun`, `foresight_bessel`): gnuplot's special
  functions to its digits.
- **Rules** (`foresight_ticks`, `foresight_format`, `foresight_readout`, `foresight_palette`, `foresight_colormaps`,
  `foresight_enhanced`, `foresight_font`):
  tick placement and labels, number formatting, the seven-segment cells a readout format makes and the segments a value
  lights, the palettes from a value to a color (gnuplot's formulae, gradients and cubehelix; the tables of the named
  palettes, generated); gnuplot's enhanced text and the font metrics of its layout.
- **CFD fields & I/O** (`foresight_mesh`, `foresight_unstructured`, `foresight_mesh_xh5f`, `foresight_io_vtk`,
  `foresight_surface`, `foresight_mesh_fields`, `foresight_mesh_slice`, `foresight_mesh_source`): block-structured AMR,
  rectilinear, curvilinear, and unstructured 2D/3D (`VTK_TRIANGLE`, `VTK_QUAD`, `VTK_TETRA`, `VTK_HEXAHEDRON`,
  `VTK_WEDGE`, `VTK_PYRAMID` with flat AABB BVH) grids in memory or read purely in Fortran via
  [HDFor](https://github.com/szaghi/HDFor) (MOTIOn XH5F v0/v1 and SWMR live watching, zero C `libhdf5`) and
  [VTKFortran](https://github.com/szaghi/VTKFortran) (XML `.vti`/`.vtr`/`.vts`/`.vtp`/`.vtm`/`.pvd` via FoXy and
  `.vtkhdf` via HDFor). `foresight_surface` loads ASCII/binary `.stl` and 2D `.loop` bodies with a flat AABB BVH for
  exact signed distance, meridian cuts, and skin masks. `foresight_mesh_fields` evaluates arbitrary expressions and
  single-pass velocity-gradient operators (`q_criterion`, `lambda2`, `omega_criterion`, `curl_*`, `vorticity`,
  `helicity`, `div`, `strain_rate`) block by block with OpenMP parallelism; `foresight_mesh_slice` composes
  axis-aligned slices, oblique planes, lines, and 3D-to-2D line-of-sight integrals with deterministic ordering.
- **2D & 3D optical flow, LIC, wall loads, streamlines & plates** (`foresight_optical`, `foresight_optical_ray`,
  `foresight_optical_ray_kernels`, `foresight_lic`, `foresight_streamlines`, `foresight_plates`):
  OpenMP-parallel customizable shadowgraph, directional/darkfield/rainbow schlieren, infinite/finite-fringe
  interferogram, synthetic Background-Oriented Schlieren (BOS), Gaussian blur, percentile clipping, tone mapping,
  film grain, and vignette filters; nonlinear curved-ray Gladstone–Dale RK4 eikonal raytracing & arbitrary oblique
  paraxial LOS on CPU OpenMP and FUNDAL GPU (`DEV_OAC` / `DEV_OMP`); deterministic overflow-free 2D Fast-LIC &
  Color-LIC plus 3D wall $C_p$/$C_f$, Dunavant order 1–3 force/moment integration (FOSSIL outward-normal convention,
  Neumaier compensation), and half-edge manifold-constrained 3D surface oil-flow ribbons (`foresight_lic`); 2D/3D
  normalized arc-length RK4 streamlines (power-clustered inflow rakes, Jobard–Lefer even wake seeding, and
  Bishop-frame 3D streamtubes); and full-bleed publication plate helpers (split views, multi-level color-coded AMR
  grids, translucent colorbar pills, body overlays, and zoomed callout insets).
- **Temporal statistics, spectral analysis & modal decomposition** (`foresight_temporal`, `foresight_modal`):
  zero-dependency pure-Fortran unsteady analysis — first-sample-shifted streaming Chan–Welford mean, RMS, symmetric
  Reynolds stresses, and TKE (`temporal_stats_object`, `temporal_stats_series`), $O(N\log N)$ radix-2 Cooley–Tukey
  and Bluestein chirp-$z$ 1D complex FFT (`fft_1d`) with Welch one-sided PSD (`welch_psd`), Cross-PSD & coherence
  (`cross_psd`, `coherence_1d`), weighted Sirovich snapshot POD (`pod_result_object`, `pod_snapshots`),
  Towne–Schmidt–Colonius Spectral POD (`spod_result_object`, `spod_snapshots`, complex Hermitian cyclic Jacobi), and
  Tu et al. Exact/Projected DMD (`dmd_result_object`, `dmd_snapshots`, thin SVD + Francis double-shift QR real-Schur
  eigensolver).
- **Multi-view 3D plates & interactive WebGL** (`foresight_render3d_grid`, `foresight_render3d_html`,
  `foresight_scene_dsl`): `scene3d_grid_object` and `scene_grid { ... }` compose `rows × cols` 3D viewports into
  composite PNGs with shared colorbars and single-context (`gl.scissor`/`gl.viewport`) synchronized zero-CDN WebGL 3D
  HTML pages.
- **3D CFD extraction, rendering, GPU offload & MPI in-situ/batch HPC** (`foresight_isosurface`,
  `foresight_isosurface_kernels`, `foresight_volume`, `foresight_render3d`, `foresight_render3d_annot`,
  `foresight_render3d_kernels`, `foresight_volume_render`, `foresight_volume_render_kernels`, `foresight_gpu`,
  `foresight_insitu_device_kernels`, `foresight_batch`, plus optional `src/mpi/foresight_mpi_batch`,
  `src/mpi/foresight_mpi_insitu` & `foresight_mpi_cli`):
  slab-streaming Marching Cubes and watertight Marching Tetrahedra isosurfaces with `.vtp`/`.vtkhdf` export; AMR
  max/avg volume pooling, 3D Gaussian blur, bow-shock detection, and axisymmetric slice revolution; deterministic OpenMP
  tiled Z-buffer mesh rasterizer (Blinn–Phong, SSAO, 3×3 PCF directional soft shadows, per-tile K=8 translucent
  compositing, 3D bounding-box/triad/scalebar annotations, 2×2 SSAA) interleaved with an 8×8×8 brick-skipping direct
  FP32 & `u8` simultaneous multi-volume (`<= 4`) raycaster supporting precomputed 3D `T_light` self-shadowing,
  opaque-to-volume shadow shafts, Henyey–Greenstein single scattering, camera-azimuth wedge cutaways, and declarative
  `scene { ... }` DSL blocks; FUNDAL GPU offload (`DEV_OAC` OpenACC & `DEV_OMP` OpenMP-target, zero GPU runtime deps
  in serial builds) for zero-atomic `16×16` tile-binned opaque & shadow-map rasterization (`rasterize_tiles_dev`,
  `rasterize_shadow_map_dev`), K=8 translucent shells with inline FP32/`u8` volume raycasting
  (`render_translucent_kbuf_dev`), `T_light` shadows, curved-ray optics, deferred shading, atomic-free Marching
  Cubes/Tets, and GPU-resident ADAM `q_gpu` slicing; and optional MPI batch & in-situ solver bridging (`HDFor`
  `mpi_store`, zero-copy `set_field_view`, `O(W·H)` distributed 2D/optical reductions, and disjoint + general
  overlapping Beer–Lambert slab + nested-AMR `amr_level` sort-last 3D compositing, strictly excluded from serial
  builds).
- **Devices & fonts** (`foresight_backend`, `foresight_backend_svg`, `foresight_backend_html`, `foresight_backend_png`,
  `foresight_backend_pdf`, `foresight_texpicture`, `foresight_backend_dumb`, `foresight_backend_block`, `foresight_png`,
  `foresight_deflate`, `foresight_font`, `foresight_fontdata*`, `foresight_math`, `foresight_mathfont*`,
  `foresight_markdown`): an abstract drawing interface with two coordinate spaces — page pixels for decorations and the
  unit square of the plot area for data — plus compiled-in Liberation Sans, Latin Modern Roman, and Latin Modern Math
  metrics/outlines, pure-Fortran zlib/PNG encoding (`foresight_deflate`, `foresight_png`), standalone anti-aliased raster
  PNG (`backend_png`), embedded-font PDF (`backend_pdf`), gnuplot-compatible `cairolatex` (`foresight_texpicture`), and
  BARUCH-backed Markdown tables (`foresight_markdown`). Readouts are a semantic primitive (`readout`, `readout_extent`),
  so each device draws digits its own way. `foresight_deflate` is pure and stateless so threads compress concurrently and
  every compiler writes identical bytes.
- **System** (`foresight_sys`, `foresight_buffer`, `foresight_sort`, `foresight_fingerprint`): the libc calls standard
  Fortran lacks (`rename` for atomic rewrites via stateless unique temporary paths `temp_file_path`, `fopen` and
  `remove` to drop a file that could not be written, `nanosleep`/`Sleep` between the cycles of the watch mode and for
  `pause`, `popen` for `system()` and backquotes), the shared geometrically doubling `byte_buffer` (`integer(I1P)`
  storage avoiding quadratic string growth, nvfortran deferred-length bugs, and multi-megabyte stack temporaries across
  SVG, PDF, script datablocks, and `command_output`), the shared pure stable $O(N \log N)$ merge sort (`foresight_sort`,
  used by `stats`, `smooth`, `zsort`, and boxplots), and the cheap file fingerprints that tell the watch mode a file
  changed.

## Design decisions

**Expressions compiled once.** A `using` expression is parsed by recursive descent into stack code, once per plot
item; each row then runs that code, without parsing again. A user function is compiled inline where it is called; a
recursive one is compiled once after the main code and run on a call stack; a function block calls back into the
interpreter, which runs its lines. Values carry gnuplot's integer, real, string or undefined type. Every
floating point operation is checked before it runs (zero divisor, domain, overflow), because Fortran's `.and.`
does not short-circuit. So evaluation never raises an IEEE exception, and the debug build, trapping them, proves it.

**An expression reaches its interpreter through an argument.** Code that runs an expression passes the interpreter
running it as `host`, an `expression_host` (`foresight_expression`): it runs the function blocks the expression
calls, stores the variables it assigns (`(a = 2, a + 1)`, `A[i] = $2`), reads them back and answers `voxel()`.
`script_object` extends it and passes itself to `evaluate`, `value_at` and the symbols' `constant`, `assign`, ...
A figure keeps compiled expressions of its own, the link maps of `set link ... via` and `set nonlinear`, evaluated
while it is drawn: a script points the figure's `host` at itself around its save and back to null after, and the
figure hands it to its panels' `render`, down to the maps. Without a host (the library, a `fit` of Fortran code,
code run while compiling) a function block is an error and an assignment stores nothing. No module variable
holds the interpreter running.

**Data in the unit square.** Data are mapped to [0, 1] per axis (after the log transform) and drawn inside a clipped
area. An interactive device zooms by changing one view transform; the text device rasterises the same coordinates.
Coordinates are written with 6 decimals, which allows zooming by about 10⁵ before the steps show.

**Exact labels.** A tick value is the integer pair (`n`, `e`) meaning `n * 10**e`; its label is assembled from the
digits of `n`. Every number written to a file goes through integer arithmetic, because the processor-dependent parts
of Fortran edit descriptors differ between compilers: golden files are byte-exact.

**One set of tick rules.** The viewer regenerates ticks after a zoom with a line-by-line JavaScript port of
`foresight_ticks`, including the single-rounding power-of-ten scaling, so both sides agree to the last bit; the same
test cases run on both (`src/tests/foresight_ticks_test.F90`, `src/js/viewer_test.js`).

**Device-measured text.** Margins depend on label widths; each device reports them (`text_width`): exact advance
widths and OpenType kerning pairs from the compiled-in Liberation Sans, Latin Modern Roman, and Latin Modern Math font
tables for SVG, HTML, PNG, PDF, and `cairolatex`, and exact character cells for `dumb`/`block`.

**Decorations regenerated, data never re-plotted.** Grid, ticks and error bar caps are named groups the viewer
rebuilds; data geometry is written once. Each series is a numbered group, which is all the viewer needs to hide it
from its key entry, or to find the points it shows when following a live run.

**One text layout, two resolutions.** The `block` device extends the `dumb` one: same cells, same text, but data drawn
through two overridable primitives (`px_segment`, `px_point`) onto a bitmap of 2 x 4 dots at most per cell, written
as Unicode block or Braille characters.

**Atomic output.** Write to a unique temporary file beside the target (`temp_file_path`: `<file>.tmp.<pid>.<salt>`,
size-checked in binary mode), then `rename`: live viewers never read partial files and concurrent writers do not
collide on a shared `.tmp` name.

**Bounded work.** Tick generation stops at 1000 ticks; the text device clips segments before rasterising. Degenerate
ranges and far outliers cannot turn into runaway loops or allocations.

## The viewer script

`src/js/viewer.js` is the source; `scripts/embed_js.sh` (`fobis rule --ex embed-js`) generates
`src/lib/foresight_viewer_js.F90`, one `write` statement per line, which is committed. Regenerate after every edit of
the script; the generator rejects lines longer than 100 characters, so that each generated line fits 132 columns.
