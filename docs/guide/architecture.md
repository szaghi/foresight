---
title: Architecture
---

# Architecture

```mermaid
flowchart TD
    CLI["foresight (CLI)<br/>arguments, --watch"] --> SCRIPT
    SCRIPT["foresight_script<br/>gnuplot subset interpreter"] --> TOKENS["foresight_tokens<br/>lexer"]
    SCRIPT --> DATA["foresight_datafile<br/>data files"]
    DATA --> EXPR["foresight_expression<br/>using expressions"]
    SCRIPT --> MESH["foresight_mesh_source<br/>CFD fields of a script"]
    MESH --> XH5F["foresight_mesh_xh5f<br/>MOTIOn's HDF5 files"]
    MESH --> FIELDS["foresight_mesh_fields / _slice<br/>derived fields, planes, lines"]
    FIELDS --> EXPR
    SCRIPT --> SMOOTH["foresight_smooth<br/>smooth filters"]
    SCRIPT --> CALC["foresight_fit / _stats<br/>fit, stats"]
    EXPR --> MATH["foresight_mathlib<br/>special functions"]
    SCRIPT --> FIG
    USER["your Fortran code"] --> FIG
    USER --> FIELDS
    FIG["foresight_figure<br/>panels, gnuplot-like API"] --> AXES
    AXES["foresight_axes<br/>layout, key, series drawing"] --> AXIS["foresight_axis<br/>ranges, autoscale"]
    AXES --> SERIES["foresight_series / _style"]
    AXES --> READOUT["foresight_readout<br/>seven-segment glass"]
    AXES --> VIEW3D["foresight_view3d<br/>3D transform, layout"]
    AXES --> PM3D["foresight_pm3d<br/>pm3d quadrangles, clipping"]
    AXES --> CONTOUR["foresight_contour / _dgrid3d<br/>contours, gridding"]
    AXES --> NOTES["foresight_annotations<br/>labels, arrows, objects"]
    AXIS --> TICKS["foresight_ticks<br/>gnuplot steps, exact labels"]
    AXES --> BACKEND
    BACKEND["foresight_backend<br/>abstract device"] --> SVG["backend_svg"]
    SVG --> HTML["backend_html<br/>+ embedded viewer.js"]
    BACKEND --> DUMB["backend_dumb<br/>character cells"]
    DUMB --> BLOCK["backend_block<br/>block and Braille dots"]
```

## Layers

- **Interpreter** (`foresight_script` facade + sibling modules `foresight_script_state`, `foresight_script_util`,
  `foresight_script_set_axes`, `foresight_script_set_style`, `foresight_script_annotations`, `foresight_script_binary`,
  `foresight_script_commands`, `foresight_script_plot`, `foresight_script_plot_helpers`; plus `foresight_tokens`,
  `foresight_datafile`, `foresight_expression` / `foresight_expression_ops`, `foresight_smooth`, `foresight_hulls`,
  `foresight_time`, `foresight_fit`, `foresight_stats`): turns gnuplot statements into calls of the figure API. It
  lives in the library, so the command line tool is a thin shell and Fortran code can run scripts too. Errors are
  returned, not stopped on, which lets a watch loop survive a bad cycle.
- **Model** (`foresight_figure`, `foresight_axes` facade + sibling modules `foresight_axes_state`,
  `foresight_axes_layout`, `foresight_axes_draw`, `foresight_axes_3d`; plus `foresight_axis`, `foresight_series`,
  `foresight_style`, `foresight_theme`, `foresight_annotations`): panels, axes with gnuplot range semantics, series
  with their style, labels, arrows and objects, the page colors of a theme. Every non-font-table source module stays
  under 4,000 LOC using plain sibling modules (no F2008 submodules) so parallel builds scale across cores on all
  compilers.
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
- **CFD fields** (`foresight_mesh` and its extensions): the blocks of a solver in memory, with their ghosts and fields,
  given by the solver or read by `foresight_mesh_xh5f`, the only module that uses HDF5, through VTKFortran's bindings
  (stubs in a build without it); `foresight_mesh_fields` evaluates an expression of the fields block by block, its
  derivatives included, `foresight_mesh_slice` composes the blocks a plane or a line crosses on one grid. None of them
  draws: a slice is an image like any other, and in a script `foresight_mesh_source` turns it into rows of numbers.
- **Devices** (`foresight_backend` and its extensions): an abstract drawing interface with two coordinate spaces —
  page pixels for decorations, the unit square of the plot area for data. Readouts are a semantic primitive
  (`readout`, `readout_extent`), not polygons: each device draws digits its own way, hexagons in SVG, `_` and `|` in
  text. `foresight_png` encodes the pixels of an image as a base64 PNG for the SVG. `foresight_deflate` is the zlib
  encoder of the images (RFC 1950 and 1951: LZ77 through hash chains, then dynamic Huffman codes or stored blocks,
  whichever is smaller), pure and without module state, so that threads compress at once and every compiler writes the
  same bytes; `foresight_png`'s inflate reads it back in its test.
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

**Device-measured text.** Margins depend on label widths; each device reports them (`text_width`): estimated for
vector formats, whose viewer renders the glyphs, exact for character cells.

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
