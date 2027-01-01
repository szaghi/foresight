---
title: Comparison
---

# Comparison

foresight sits across four tool families: gnuplot and its front ends; Fortran wrappers of gnuplot or matplotlib; pure
Fortran plotting libraries; and headless batch CFD post-processors such as ParaView (`pvbatch`) and PyVista. Its niche
is the combination none of them covers: pure Fortran with zero runtime stack, interactive pages that need only a
browser, gnuplot compatibility, live monitoring (including HDF5 SWMR), paper-ready vector figures, and headless 2D/3D
CFD-HPC post-processing (OpenMP + optional MPI) from the same engine.

| | foresight | gnuplot | feedgnuplot | ogpf, gnufor, fplot | pyplot-fortran | fplotlib | fortplot | ParaView (`pvbatch`) / PyVista |
|---|---|---|---|---|---|---|---|---|
| Runtime dependency | none (`ffmpeg` optional for `.mp4`) | — | gnuplot, Perl | gnuplot | Python + matplotlib | none | none (ffmpeg for video) | C++ VTK + Python + OpenGL/OSMesa/EGL + HDF5 |
| Language of the engine | Fortran | C | gnuplot | gnuplot | Python | Fortran | Fortran | C++ / Python |
| Callable directly from Fortran | yes | no | no | yes | yes | yes | yes | via Catalyst / C++ bridge |
| gnuplot command language | subset + CFD/3D extensions | full | through options | full (through gnuplot) | no | no | no | no |
| Interactive zoom/pan | self-contained 2D SVG HTML **and** zero-CDN WebGL 3D HTML (single-panel and synchronized single-context multi-view plates with Link Cameras, orbit/pan/zoom, clip slider, edges, Copy Camera) | own window; HTML page (`canvas` terminal) | gnuplot window | gnuplot window | matplotlib window | no (inline SVG in Jupyter, with LFortran) | no | full desktop 3D GUI |
| Live monitoring of files | `--watch`: reloading pages keeping/following view, text redrawn in place, HDF5/XH5F SWMR | `replot`/`reread` loops | `--stream`, scrolling window (`--xlen`) | no | no | no | no | Catalyst live |
| Terminal output | characters, Unicode blocks, Braille, ANSI colors | `dumb`, `block`, sixel graphics | through gnuplot | through gnuplot | no | no | ASCII | no |
| Static formats | SVG, standalone pure-Fortran PNG, **zero-dependency animated GIF89a & lossless APNG**, PDF (fonts embedded), LaTeX picture (`cairolatex`), VTK/VTKHDF, text; Markdown tables | many | through gnuplot | through gnuplot | through matplotlib | SVG, PNG, PDF, EPS; animated GIF and PNG | PNG, PDF, SVG; video through ffmpeg | PNG, TIFF, VTK, MP4 (via ffmpeg) |
| Text in figures | two embedded families with exact metrics; enhanced text; TeX-math subset set as LaTeX sets it; `cairolatex` | system fonts; enhanced text; LaTeX through `epslatex`/`cairolatex` | through gnuplot | through gnuplot | matplotlib's mathtext or LaTeX | Lato & Lete Sans Math compiled in; TeX math checked against XeTeX | its own text rendering | FreeType / matplotlib mathtext |
| Interface | gnuplot commands + `scene` / `scene_grid` DSL, and Fortran API | gnuplot commands | command-line options | Fortran calls emitting gnuplot | matplotlib's, from Fortran | matplotlib-style Fortran API | matplotlib-style Fortran API | GUI / Python API |
| Functions of x (`plot sin(x)`) | yes | yes | yes (`--equation`) | yes | no | no | no | programmable filter |
| 2D plot styles | every gnuplot 2D style (lines to spider plots, heatmaps, polar); pies, gauges, readouts | all | through gnuplot | through gnuplot | through matplotlib | many | many | chart views |
| Smoothing, histograms | `smooth`, 11 filters; `bins` | `smooth`, 13 filters; `bins` | through gnuplot | through gnuplot | histograms | histograms | histograms | filter pipeline |
| Fitting | `fit`, gnuplot's Marquardt-Levenberg, in scripts and from Fortran | `fit` | through gnuplot | through gnuplot | no | no | no | no |
| 3D plots & rendering | `splot` 3D views **plus** headless CPU & FUNDAL GPU (`DEV_OAC`/`DEV_OMP`) 3D Z-buffer mesh rasterizer (Blinn–Phong, SSAO, 3×3 PCF soft shadows, anti-aliased surface edges, 3D clip plane, 3D vector glyphs, GPU K=8 translucent + inline FP32/`u8` volume raycasting, native 3D HUD title/timestamp/colorbars/axes/triad/scalebar, SSAA, **multi-view `scene3d_grid_object` plates with shared colorbars**) + direct FP32/`u8` multi-volume (`<= 4`) raycaster with gradient-opacity modulation, volumetric `T_light` self-shadowing, Henyey–Greenstein single scattering, wedge cutaways, and single- or multi-viewport zero-CDN WebGL 3D HTML export | `splot` | through gnuplot | through gnuplot | contours, 3D | 3D lines, lit surfaces, wireframes, boxes, contours | contours, 3D lines and surfaces | full GPU/OSMesa 3D rendering |
| CFD-HPC meshes, modal & batch post-processing | block-structured AMR, rectilinear, curvilinear, and unstructured 2D/3D (`.vtu`/`.pvtu`/`.vtkhdf`) via pure-Fortran HDFor (XH5F + SWMR) & VTKFortran; slices, oblique/ortho cuts, LOS + mirroring, Q/$\lambda_2$/$\Omega$, shadowgraph/schlieren/interferogram/BOS + GPU RK4 curved-ray Gladstone–Dale optics, 2D Fast-LIC/Color-LIC, 3D wall $C_p$/$C_f$ & Dunavant loads & surface oil-flow ribbons, 2D/3D RK4 streamlines & streamtubes, Marching Cubes & Marching Tetrahedra (`.vtp`), STL/`.loop` BVH, streaming Chan–Welford stats/Reynolds/TKE, pure-Fortran radix-2/Bluestein FFT + Welch PSD + Cross-PSD/coherence + Sirovich snapshot POD + Towne–Schmidt–Colonius SPOD + Tu et al. Exact/Projected DMD, publication plates, OpenMP + FUNDAL GPU + optional MPI batch & overlapping/nested-AMR sort-last in-situ bridge | no | no | no | no | no | no | structured & unstructured (`.vtu`), MPI parallel + Catalyst in-situ |

The rows on other projects summarise their documentation as of October 2026, fplotlib's and fortplot's as of December 2026
([feedgnuplot](https://github.com/dkogan/feedgnuplot), [fplotlib](https://github.com/fortran-lang/fplotlib),
[fortplot](https://github.com/lazy-fortran/fortplot), [pyplot-fortran](https://github.com/jacobwilliams/pyplot-fortran),
[fplot](https://github.com/jchristopherson/fplot)); check them for their current state.

## Closest relatives

- **gnuplot's `canvas` terminal** writes an HTML page with mouse zoom, the nearest thing to a foresight page. It needs
  gnuplot to write it, and its helper scripts (`canvastext.js`, `gnuplot_common.js`) next to the page or at a URL
  (`jsdir`); a foresight page is one file, written by the Fortran program itself.
- **feedgnuplot** is the closest to `--watch`: it pipes a stream into gnuplot and redraws it, with a scrolling window
  of the recent past. foresight watches files rather than a pipe — the job writes its log as it would anyway — and the
  viewer's follow mode (`f`) gives the same scrolling window in the page.
- **fplotlib** and **fortplot** are pure Fortran like foresight, with raster output and 3D; they write images, not
  interactive pages, and read no gnuplot.

## foresight or fplotlib

[fplotlib](https://github.com/fortran-lang/fplotlib) (fortran-lang) is the closest project in purpose since foresight
v0.20.0: pure Fortran, figures for papers, TeX math in labels, and a document system: Markdown typeset into paged PDF
reports with tables, figures and cross-references. The two are siblings, not alternatives built on each other: foresight
depends on no part of it, and borrows its methods (checking a layout against a reference typesetter, glyph by glyph)
rather than its code.

Choose **fplotlib** when you want matplotlib's interface from Fortran (`plot`, `subplots`, axes objects), EPS output,
whole documents typeset from Markdown, a smaller static library with zero external dependencies, or its compilers (its
CI builds with gfortran, flang, ifx and LFortran). With nvfortran 26.9 its commit of 27 November 2026 did not link (two
module names collide with the mangled names of two procedures).

Choose **foresight** when the figures already are, or should be, gnuplot scripts (the same script on the cluster, in
the terminal, in the browser and in the paper); when you need standalone PNG, embedded-font PDF, or `cairolatex`
pictures; when the run must be watched live (logs or HDF5 SWMR checkpoints); when you need headless 2D/3D CFD-HPC
post-processing (AMR/curvilinear fields, optical shadowgraph/schlieren, Marching Cubes isosurfaces, CPU volume
raycasting, OpenMP/MPI batch orbits) in pure Fortran; or when the figure should be an interactive HTML page. foresight
builds with gfortran 16.2+, nvfortran 26.9+ and ifx 2026.2+.

Both return a file that cannot be written as a status when asked (`save(iostat=)`, fplotlib's `status_t`) and stop the
program otherwise.

On threads, fplotlib keeps its figures and the current one in module state, as pylab does: one thread draws at a time
(16 threads saving their own figures crashed it, December 2026).
foresight's figures are independent objects, drawn at once by distinct threads with nvfortran and ifx, not with gfortran
([Threads](library#threads)).

## Layout compared with gnuplot

foresight lays a gnuplot script's page out as gnuplot 6.0 does, and measures how close it gets on gnuplot's own demos
(`scripts/fidelity/`, see [Contributing](contributing#fidelity-to-gnuplot)).

On svg, html, pdf and cairolatex, a 2D panel takes gnuplot's boundary (`boundary.c`) in the character cell of the
terminal the device stands for (`v_char`, `h_char`, `v_tic`, `h_tic`: svg's 1.5 and 0.7 font sizes, the cairo
terminals' line height and digit width of the font): the auto margins, the ticks' lengths, and the places of the
title, the axis labels, the tick labels and the key's rows; the color box too (`color.c`): the plot narrowed by a
tenth of its width and 3 `h_char`, the box from 1.025 to 1.075 of the plot width, its ticks `h_tic` long inside both
sides, the tick labels `h_char` right of it, the label beyond the widest of them; a key's title in its own font
(`set key title "..." font`, its row that font's `v_char`), an outside key in the margin its stacking chooses (a
vertical one beside the plot, a horizontal one above or below it); room at the right for rotated x tick labels that
run past the plot's end (each label's run along the axis, a `h_char` inside the canvas; not for histograms on an
autoscaled x axis, as gnuplot); a parallel axis plot laid out as a 2D plot (the margins, the title over the plot,
its axes named by x tick labels). With the same plot area (`set lmargin at screen ...`),
every 2D text is within 0.5 px (svg) and 0.1 bp (cairolatex) of gnuplot's, but for the widths below;
`scripts/fidelity/placement.py` checks it on its probes. The differences left by design:

- **Text widths.** foresight measures every text with the metrics of its compiled-in fonts (advance widths and
  kerning, see [Fonts](output-formats#fonts)); gnuplot's layout estimates a text as its number of characters times
  `h_char`. Where gnuplot counts characters, foresight measures: the room of the y tick labels (so the y label's
  place and the left margin), the y2 ones, the color box's (so its label's place), rotated x tick labels below the
  plot, and a key's column. Where labels are
  narrow (`-1`, `1.5`, `σ`), foresight's margins and key boxes are narrower than gnuplot's and the plot area wider. A
  key's titles are padded by a character (gnuplot's estimate mostly exceeds a measured title).
- **Baselines.** foresight puts a text's baseline 0.35 font sizes below its centre, gnuplot's svg terminal 0.325:
  0.3 px at 12 px. On cairolatex the `\put` point is the centre itself, exactly gnuplot's.
- **gnuplot's own defect.** In cairolatex gnuplot reads the height of a key's title from an uninitialized variable
  (`estimate_strlen` sets no height for LaTeX terminals): in the build measured, its key rows start at the key's top,
  the title over the first. foresight leaves a line to the title.
- **Fonts.** gnuplot's cairo terminals measure the machine's `Sans` (Noto Sans, DejaVu Sans...), foresight Liberation
  Sans, the font it embeds; the cell, and with it the margins, differ by the fonts' line heights. The fidelity scripts
  run gnuplot with `Sans` aliased to Liberation Sans.
- **Multiplot titles.** In scripts as in gnuplot: a layout's cells lie under the title, panels placed by `set origin`
  and `set size` over the whole page. The library's manual multiplot (`set_multiplot(title=...)`) keeps its panels
  below the title.
- **Text devices** keep foresight's rows of character cells for titles, labels and keys; 3D views and map views keep
  gnuplot's graph3d layout, polar plots foresight's (on vector devices polar plots take gnuplot's margins).
- **Images.** gnuplot's svg terminal embeds an image as a small PNG the browser scales smoothly; foresight draws crisp
  cells unless asked (`with image interpolate`, see [Images and palettes](gnuplot/3d#images-and-palettes)).

## 3D Rendering Engine vs. ParaView / PyVista

An honest, capability-by-capability comparison of `foresight`'s pure-Fortran 3D engine (`scene3d_object`,
`foresight_volume_render`, `foresight_render3d_html`, `foresight_scene_dsl`) against ParaView (`pvbatch`) and PyVista
(VTK C++ + OpenGL / OSMesa / EGL):

| Capability | `foresight` (pure Fortran) | ParaView (`pvbatch`) / PyVista (VTK) |
|---|---|---|
| **Runtime stack & deployment** | Single static Fortran binary/library — **zero** OpenGL, EGL, OSMesa, Xvfb, Python, `libhdf5`, or `ffmpeg` (for `.png`/`.gif`/`.apng`/`.html`) | C++ VTK + Python + OpenGL/OSMesa/EGL + HDF5 (+ `ffmpeg` for video) |
| **Determinism & bit-exact HPC scaling** | Bit-identical PNG/HTML/GIF/APNG across 1..N OpenMP threads and MPI ranks (`0` byte diff) | Floating-point & GPU driver variations across drivers/ranks |
| **Surface extraction & geometry** | Marching Cubes (AMR/structured), watertight Marching Tetrahedra & exterior boundaries (unstructured), Bishop-frame 3D streamtubes, STL/`.vtp`/`.vtkhdf`, 3D vector glyphs (`arrow`/`cone`/`sphere`), wall $C_p$/$C_f$ & surface oil-flow ribbons | Full VTK filter ecosystem (500+ geometric, topological, and resampling filters) |
| **Shading, shadows & surface edges** | 3-point Blinn–Phong, hemisphere SSAO, 3×3 PCF directional shadow map, `K = 8` order-independent translucency, anti-aliased surface-with-edges, 2×2 SSAA | Blinn–Phong, PBR metallic/roughness, IBL environment maps, OSPRay/OptiX path tracing, dual depth peeling |
| **Geometric clipping & slicing** | Arbitrary half-space clip plane (meshes, shadows & volumes), axis-aligned & oblique slices, camera-azimuth 90° bow-shock wedge cutaways | Arbitrary multi-plane clip, box/sphere/crinkle clip, interactive widget gizmos |
| **Direct 3D volume raycasting** | Continuous FP32 & 8-bit `u8`, up to 4 simultaneous overlapping volumes, 8×8×8 brick skip, Gaussian/piecewise transfer functions, gradient-magnitude opacity modulation, 3D `T_light` self-shadowing, Henyey–Greenstein scattering, exact opaque Z-buffer & K-buffer interop, nested-AMR `amr_level` masking | Single/multi-volume GPU raycasting, jittered lighting, Cinema/OSPRay scattering, unstructured tetrahedral volume raycasting |
| **GPU offload** | Portable OpenACC (`DEV_OAC`) & OpenMP-target (`DEV_OMP`) via FUNDAL (same Fortran source) | OpenGL / Vulkan / CUDA / OptiX / OSPRay |
| **Native 3D HUD & multi-view plates** | Title banner, timestamp pill, up to 4 scalar colorbars, 3D bounding-box axes with auto ticks, XYZ triad gizmo, physical scale bar, **native `scene3d_grid_object` / `scene_grid` multi-view 3D plates with shared colorbars and borders** | Rich customizable scalar bars, 3D rulers, annotations, multi-view layouts |
| **Interactive 3D exploration** | Self-contained zero-CDN WebGL HTML (`sc%save('scene.html')` and `sg%save('plate.html')`): single-panel and single-context multi-viewport with **Link Cameras (`L`)**, orbit/pan/zoom, view presets, Persp/Ortho, hardware clip-plane slider, Edges toggle, Copy Camera for headless scripts (volumes shown as AABB preview) | Full interactive desktop GUI & Trame web server with live filter pipeline, point/cell picking, probing, and real-time volume TF editing |
| **CFD optical & modal diagnostics** | Built-in wind-tunnel schlieren (knife/darkfield/rainbow), shadowgraph, infinite/finite interferograms, nonlinear curved-ray Gladstone–Dale caustics, synthetic BOS, 2D Fast-LIC/Color-LIC, streaming Chan–Welford Reynolds/TKE, pure-Fortran Welch PSD, Cross-PSD & coherence, Sirovich POD, **Towne–Schmidt–Colonius SPOD, and Tu et al. Exact/Projected DMD** | Requires custom Python/Programmable Filter scripts + NumPy/SciPy |
| **In-situ solver coupling** | Direct zero-copy Fortran pointer bridge (`set_field_view`), GPU-resident ADAM device slicing, MPI sort-last opaque & nested-AMR volume compositing | ParaView Catalyst2 (C++/Python conduit bridge) |

**Rule of thumb:** Use **ParaView / PyVista** for interactive desktop exploration, point/cell picking, arbitrary
unstructured volume raycasting, or photorealistic PBR/OptiX path tracing. Use **`foresight`** for deterministic,
zero-dependency batch/in-situ HPC post-processing, wind-tunnel optical diagnostics, automated CI/regression plates,
air-gapped cluster rendering (including zero-`ffmpeg` GIF/APNG and offline WebGL HTML camera previews), and direct
Fortran solver integration.

## Batch CFD-HPC benchmark vs IRIS Python + PyVista (G7)

Measured on an 8-core / 16-thread CPU (`i9-13900KF`, `gfortran 16.2.0 -O2 -fopenmp`, `OpenMPI 5.0.11`) via `bash scripts/mesh_figures.sh --iris-batch` on the IRIS `fig-259` 3D supersonic case (`body.stl` + 5-band `magma` $|\nabla\rho|$ volume + 90° camera-azimuth bow-shock wedge cutaway at `1280×720`):

| Workload (`1280×720`) | `foresight` OpenMP (16T) | `foresight-mpi` (2 ranks × 8T) | Output size (H.264 MP4) | Parity (OMP vs MPI) | IRIS Python + PyVista (CPU OSMesa) |
| :--- | ---: | ---: | ---: | :---: | :--- |
| 240-frame 360° 3D orbit | **60.8 s** (3.95 fps, **181 MiB** RSS) | **44.7 s** (5.37 fps, **192 MiB** RSS) | 2.83 MiB | **0 byte diffs** (240 PNGs + `frames.txt`) | ~120–240 s, ~1–2 GiB RSS, requires Python + VTK + PyVista + OSMesa/EGL |
| 36-frame 3D revolved transient | **7.06 s** (5.10 fps, **115 MiB** RSS) | **3.96 s** (9.10 fps, **127 MiB** RSS) | 0.16 MiB | **0 byte diffs** (36 PNGs + `frames.txt`) | Requires separate Python volume-revolve + PyVista off-screen stack |

- **Zero external runtime graphics stack**: `foresight` runs headlessly on login and compute nodes with no Xvfb, EGL, OSMesa, VTK C++ library, `libhdf5`, or Python environment.
- **Deterministic HPC parallelism**: OpenMP tiles/blocks and MPI rank-per-frame produce byte-for-byte identical PNGs and `frames.txt` manifests across thread and rank counts.

## When to use something else

- **A figure laid out by TeX itself** (pgfplots' axes in the paper's own layout engine): pgfplots.
- **EPS output or matplotlib-style Fortran API** (`plot`, `subplots`): fplotlib.
- **The full gnuplot language** (the commands foresight [does not support](gnuplot-subset#not-supported), the
  interactive terminals): gnuplot itself.
- **Interactive 3D desktop GUI exploration (picking, probing, PBR/OptiX path tracing, unstructured volume raycasting)**:
  ParaView through [VTKFortran](https://github.com/szaghi/VTKFortran), or PyVista from Python. For headless batch and
  in-situ post-processing of block-structured AMR, rectilinear, curvilinear, and unstructured 2D/3D (`.vtu`/`.pvtu`/`.vtkhdf`)
  CFD meshes — 2D slices, optical shadowgraph/schlieren/interferogram/BOS/curved-ray optics, 2D Fast-LIC/Color-LIC,
  2D/3D RK4 streamlines and streamtubes, Marching Cubes and Marching Tetrahedra isosurfaces (`.vtp`), wall $C_p$/$C_f$
  and surface oil-flow, translucent + shadowed + clipped + edged + glyph-annotated direct 3D volume raycasting with
  native 3D HUD, multi-view 3D plates, and synchronized offline WebGL 3D HTML previews, pure-Fortran animated
  GIF89a/APNG, streaming temporal stats / Welch PSD / Cross-PSD & coherence / Sirovich POD / Spectral POD / Exact DMD,
  FUNDAL GPU offload, and OpenMP/MPI batch orbits & in-situ solver bridging — `foresight` runs
  purely in Fortran with zero Python, `libhdf5`, `ffmpeg`, or OpenGL/EGL ([CFD Fields](mesh),
  [3D CFD & Rendering](cfd-3d), [Scene DSL Reference](scene-dsl), [Animations & Batch](animations)).
