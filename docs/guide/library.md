---
title: Fortran Library
---

# Fortran Library

`use foresight` exports the full public API: `figure_object` (gnuplot-like plotting), `script_object` (script &
`scene` interpreter), plus the CFD-HPC post-processing types (`mesh_object`, `surface_object`, `isosurface_object`,
`volume_object`, `scene3d_object`, `orbit_spec_object`, `batch_manifest_object`, `xh5f_swmr_watcher`, optical filters,
streamlines, and publication plate helpers — see [API Reference](api-reference)). The PENF kinds `I4P`, `I8P`, `R4P`,
`R8P` are re-exported: real data are `real(R8P)`, integer arguments `integer(I4P)`.

## A figure

```fortran
type(figure_object) :: fig

call fig%set_title('Residuals')
call fig%set_logscale('y')
call fig%plot(it, res, title='continuity')
call fig%save('residuals.html')
```

A fresh `figure_object` needs no initialisation. `init` resets it to the gnuplot defaults, optionally resizing:
600 x 480 px, 12 px font.

### Methods

| Method | gnuplot equivalent |
|---|---|
| `init([width], [height], [font_size])` | `reset`, `set terminal ... size` |
| `plot(x, y, [title], [with], [lc], [lw], [dt], [ps], [xlow], [xhigh], [ylow], [yhigh], [axes], [pt], [format], [width], [base], [fs], [xlabels], [radius], [angles], [donut], [scale], [linear], [close], [whiskerbars], [factors], [dx], [dy], [length], [angle], [major], [minor], [labels], [label], [head], [origins], [curve], [at], [colors], [palette_z], [palette_cb], [palette_frac], [pi], [labels_axis])` | one item of `plot`; the arguments of each style are in the `plot` documentation of the [API](/api/); `colors(:)`: `lc variable` (a color per point), `palette_z(:)`: `lc palette z` (a value per point through the palette), `palette_cb`, `palette_frac`: `lc palette cb V`, `frac F`; `pi`: `pointinterval N`; `labels_axis`: the axis of the `xlabels`, `'x'` (`xtic`, the default), `'x2'`, `'y'` (`ytic`, at the ordinates), `'y2'` |
| `splot(x, y, z, [title], [with], [lc], [lw], [dt], [ps], [pt], [palette], [zlow], [zhigh], [fs])` | one item of `splot`, a [3D plot](/guide/gnuplot/3d#_3d-plots): `z(:)` scattered points (one scan, `points` by default; `with='zerrorfill'` the band from `zlow` to `zhigh` under the line, `with='boxes'` 3D boxes, `with='polygons'` one polygon, `fs` their fill), `z(:,:)` a grid `z(i, j)` at `(x(i), y(j))`, a scan per row (`lines` by default, `with='image'` its pixels, `with='pm3d'` colored quadrangles, `with='contourfill'` the [slices](/guide/gnuplot/3d#_3d-plots) of `set_contourfill`); `palette=.true.`: `lc palette` (colored by height) |
| `set_contour([on], [place], [kind], [levels], [discrete], [incremental], [points], [order], [firstlinetype], [sorted], [format], [onecolor])` | `set contour base`, `set cntrparam levels auto 6` (`levels=6`), `discrete=[0.5_R8P, 1._R8P]`, `incremental=[0._R8P, 0.25_R8P]`, `kind='bspline'`, `set cntrlabel format '%.2f' onecolor`: the [contour lines](/guide/gnuplot/3d#contours) of the 3D surfaces |
| `set_dgrid3d([on], [rows], [cols], [mode], [norm], [scale], [kdensity])` | `set dgrid3d 30,30 gauss 0.5` (`rows=30, cols=30, mode='gauss', scale=[0.5_R8P, 0.5_R8P]`), `kdensity=.true.`, `unset dgrid3d` (`on=.false.`): the scattered points of `splot(x, y, z)` [gridded](/guide/gnuplot/3d#gridded-and-masked-surfaces) |
| `set_pm3d([implicit], [interpolate], [corners2color], [clip4in], [at], [order], [border], [clip], [lighting], [primary], [specular], [spec2])` | `set pm3d` (`implicit=.true.`), `unset pm3d` (`.false.`), `set pm3d interpolate 4,4` (`interpolate=[4, 4]`), `corners2color='c1'`, `set pm3d at bs` (`at='bs'`), `set pm3d depthorder` (`order='depthorder'`), `set pm3d border` (`border=.true.`), `set pm3d clip1in` (`clip='1in'`; `'4in'`, `'z'` the default), `set pm3d lighting primary 0.5 specular 0.4 spec2 0.3` (`lighting=.true., primary=0.5_R8P, ...`; `.false.` `nolighting`): the [pm3d surfaces](/guide/gnuplot/3d#_3d-plots), `splot(x, y, z2d, with='pm3d')` |
| `set_spotlight([rot_x], [rot_z], [color], [phong], [default])` | `set pm3d spotlight rot_x 60 rot_z 90 rgbcolor '#ff0044' Phong 4` (`rot_x=60._R8P, color='#ff0044', phong=4._R8P`), `default=.true.` gnuplot's: the spotlight of pm3d's lighting, its share `set_pm3d(spec2=)` |
| `set_contourfill([levels], [ztics], [cbtics], [firstlinetype], [palette])` | `set contourfill auto 6` (`levels=6`), `set contourfill ztics` (`ztics=.true.`), `cbtics`, `set contourfill firstlinetype 3`, `palette`: the slices of `splot(..., with='contourfill')` |
| `set_wall([which], [on], [fc], [fs], [lw])`, `set_boxdepth([depth], [square])` | `set wall y0` (`which='y0'`; `x0`, `y1`, `x1`, `z0`), `set walls` (no `which`: y0, x0, z0), `unset walls` (`on=.false.`), `fc`, `fs='solid 0.3'`; `set boxdepth 0.3` (`depth=0.3_R8P`), `set boxdepth square` (`square=.true.`), `unset boxdepth` (no argument): the grid walls and the depth of 3D boxes |
| `set_view([map], [rot_x], [rot_z], [scale], [zscale], [map_scale], [equal], [azimuth], [projection])` | `set view map` (`map=.true.`), `set view map scale 1.2`, `set view 60, 30, 1, 1`, `set view equal xy` (`equal=1`, `2` for `xyz`), `set view azimuth 30`, `set view projection xz` (`projection='xz'`; `'yz'`, `'xy'` the map) |
| `set_xyplane([at], [relative])` | `set xyplane at 0`, `set xyplane relative 0.5` (`set ticslevel 0.5`) |
| `set_hidden3d([on], [offset])` | `set hidden3d`, `set hidden3d offset 2`, `unset hidden3d` (`on=.false.`) |
| `set_zrange([min], [max])`, `set_zlabel(label)`, `set_ztics([step], [start], [end], [positions], [labels], [minor], [add])` | `set zrange`, `set zlabel`, `set ztics` of the 3D plots |
| `clear()` | the replacement done by a new `plot` |
| `set_abort_on_error(on)` | stop on invalid input (`on=.true.`, default) or record a sticky error (`on=.false.`, solver-safe mode) |
| `ok()`, `last_error()`, `clear_error()` | inspect and clear the first error recorded when `set_abort_on_error(.false.)` is active |
| `save(file[, info][, iostat][, iomsg])` | `set output` + render; `info` returns what a document needs ([below](#what-a-document-needs)), `iostat` whether the file was written ([Errors](#errors)) |
| `draw(device[, iostat][, iomsg])` | render on a device of the program's, an extension of `backend_object` ([Your own device](output-formats#your-own-device)) |
| `set_caption(caption)` | `set caption "..."` (a foresight extension): the caption a document gives the figure, not drawn |
| `set_title(title)`, `set_xlabel(label)`, `set_ylabel(label)`, `set_y2label(label)`, `set_x2label(label)` | `set title`, `set xlabel`, `set ylabel`, `set y2label`, `set x2label` |
| `set_page_size(width, height[, units])` | the page size in `px` (the default), `in`, `cm` or `pt` (96 px to the inch, as the PDF's 0.75 pt per pixel), as `set terminal pdfcairo size 8.5cm,6cm` |
| `set_font(spec[, fontscale])` | the page font, gnuplot's `"family:Bold:Italic,size"`, the size in points times `fontscale`; `serif` for Latin Modern Roman |
| `custom_dashtype(spec, ok)` | the dash type, for `dt=`, of a custom pattern: gnuplot's dash string (`'-.'`, `'_ '`) or lengths `'(10, 4)'` at line width 1; kept by the figure, the same pattern gets the same type, `ok` false for a malformed one |
| `set_compression([streams], [effort])` | images are always compressed; `streams` the PDF's other streams too, `effort` `'fast'` (the default) or `'best'` ([Compression](output-formats#compression)) |
| `set_pdf([linewidth], [dashlength], [cap], [mono], [background])` | pdfcairo's line options on the PDF: widths and dashes scaled (foresight's lines are 0.75 pt), `cap` `butt`, `rounded` or `square`, `mono`, `background` the page color |
| `set_cairolatex([standalone], [colortext], [header], [font], [size])` | the LaTeX picture `save('NAME.tex')` writes (gnuplot's cairolatex): a whole document (graphics `NAME-inc.pdf`) or one for `\input` (`NAME.pdf`), colored texts, LaTeX code, a LaTeX font name, a standalone document's font size [pt] |
| `set_fontglyphs([svg], [pdf])` | `set terminal svg fontglyphs\|fontnames`: the SVG files' texts drawn from the compiled-in glyphs (`svg=.true.`; by name by default), the PDF ones embedded (`pdf=.true.`, the default) or set in the 14 standard fonts by name (`pdf=.false.`); HTML pages keep their texts by name |
| `set_enhanced([on])` | `set termoption enhanced` (`on=.false.`: `noenhanced`): the texts read as [enhanced text](/guide/gnuplot/text#enhanced-text), `x^2`, `T_{n-1}`, `{/Symbol a}`; off by default in the library, on in the scripts |
| `set_xrange([min], [max])`, `set_yrange(...)`, `set_y2range(...)`, `set_x2range(...)` | `set xrange [min:max]` |
| `set_logscale([axes])`, `unset_logscale([axes])` | `set logscale`, `unset logscale`; `axes` concatenates `x`, `y`, `y2`, `x2`, `cb` (all when absent) |
| `set_grid([on], [polar], [spider])` | `set grid`, `unset grid`; `polar=30._R8P`: `set grid polar 30` (spoke step in degrees, 0 for the rectangular grid); `spider=.true.`: `set grid spiderplot` |
| `set_key([on], [position], [box], [at], [system])` | `set key bottom left box`, `set key outside`, `set key below`, `set key lmargin`, `unset key`; `at=[60._R8P, 1._R8P], position='left top'`: `set key at 60,1 left top`, `system='graph'` (or `'first screen'`, x then y): `set key at graph ...` |
| `set_xtics([step], [start], [end], [mirror], [positions], [labels], [minor], [add], [rotate], [justify], [out])`, `set_ytics(...)`, `set_y2tics(...)`, `set_x2tics(...)` | `set xtics START,STEP,END [no]mirror`; automatic without `step`; `mirror` alone keeps the positions; an explicit list (`positions`, `labels`, `minor`, `add`); `rotate=30._R8P, justify='right'`: `set xtics rotate by 30 right` (x and x2); `out=.true.`: `set xtics out` |
| `set_cbtics([step], [start], [end], [mirror], [positions], [labels], [minor], [add])`, `unset_cbtics()` | `set cbtics START,STEP,END`, `unset cbtics`: the ticks of the color box; an explicit list as `set_xtics` |
| `set_mxtics([intervals], [unit])`, `set_mytics(...)`, `set_my2tics(...)`, `set_mx2tics(...)`, `set_mcbtics(...)` | `set mxtics N`: `intervals` between major ticks; gnuplot's count when absent; 0 or 1 for none (`unset mxtics`); `set_mxtics(10, 'minutes')`: `set mxtics time 10 minutes` on a time axis (`seconds` to `years`) |
| `set_errorbars([size], [lc], [lw])` | `set errorbars 2 lc "red" lw 2`: the cap length of the error bars and boxplot whiskers (1 the default, 0 none), the error bar line |
| `set_time_axes([axes], [on], [timefmt])`, `set_timefmt(timefmt)` | `set xdata time` ([Time data](/guide/gnuplot/data#time-data)): the values of the `axes` (`x`, `y`, `y2`, `x2`; all when absent) are seconds since 1970 UTC, ticked in whole time units and labelled by `set_format('%H:%M', 'x')` or a format invented from the range; `timefmt` (`set timefmt`) orders day and month in the invented labels; `on=.false.` back to numbers |
| `unset_xtics()`, `unset_ytics()`, `unset_y2tics()`, `unset_x2tics()` | `unset xtics` |
| `set_format(format, [axes])` | `set format y "%.1e"`, `set format cb "%.2f"`, on a time axis `set format x "%d %b"`; an empty format restores the default; all axes when absent |
| `set_multiplot([rows], [cols], [title])`, `next_panel()`, `unset_multiplot()` | `set multiplot [layout]` |
| `set_origin(x, y)`, `set_size([width, height], [ratio])` | `set origin`, `set size`: page fractions; in a layout, they place the next panel only (as gnuplot); `ratio=1._R8P`: `set size square` (0: `noratio`) |
| `set_polar([on])`, `set_angles(unit)`, `set_theta([origin], [clockwise])` | `set polar`, `set angles degrees`, `set theta top clockwise` ([Polar plots](/guide/gnuplot/axes#polar-plots)): `plot(theta, r)` |
| `set_rrange([min], [max])`, `set_trange([min], [max])` | `set rrange [1:*]`, `set trange` |
| `set_rtics([step], [start], [end], [on])`, `set_ttics([step], [start], [format], [on])`, `set_raxis([on])` | `set rtics`, `set ttics 0,30 format "%g"`, `set raxis`; `on=.false.`: `unset ...` |
| `set_border([mask], [polar])` | `set border 3`, `set border polar`, `unset border` (`mask=0`) |
| `set_style_fill(words)` | `set style fill solid 0.5 noborder`, `solid segments 10` |
| `rgbimage(red, green, blue, [x], [y], [title], [alpha])` | `plot ... with rgbimage` / `rgbalpha`: colors 0 to 255 per pixel (column, row) |
| `image(z, [x], [y], [title])` | `plot ... with image`: the values `z(column, row)` at the pixel centres `x`, `y` (evenly spaced; 0, 1, ... if absent) |
| `mesh_slice(mesh, field, [normal], [position], [points], [title], [levels], [contour_lc], [contour_lw], [body], [body_lc], [equal], [iostat], [iomsg])` | a foresight extension: a field of a `mesh_object`, or an expression of its fields, on a plane, as an image with the contours `levels` and the solid outline `body(2, :)`; see [CFD Fields](mesh) |
| `set_colorsequence(name, [colors])` | `set colorsequence podo`, `set colorsequence batlowS 6` (`colors=6`) |
| `set_palette_gradient(positions, colors)` | `set palette defined (...)` / `set palette file 'f'` from arrays: `colors(:, k)` (red, green, blue, 0 to 1) at increasing `positions(k)`; `set_palette` words can follow (`'negative'`) |
| `set_palette(words)` | `set palette viridis maxcolors 8`, `set palette defined (0 "blue", 1 "white", 2 "red")`, `set palette cubehelix cycles 1`, `set palette vik negative` (named palettes, see [Images and palettes](/guide/gnuplot/3d#images-and-palettes)) |
| `set_cbrange([min], [max])`, `set_cblabel(label)`, `set_colorbox([on], [horizontal], [user], [origin], [size], [border], [invert])` | `set cbrange [0:1]`, `set cblabel`, `set colorbox horizontal`, `set colorbox user origin 0.8,0.2 size 0.05,0.6` / `unset colorbox` (`on=.false.`) |
| `set_theme([name], [glow], [serif])` | `set terminal svg theme vfd noglow` (foresight extension): `classic`, `vfd`, `lcd`, `washi`, `night`, `paper` (a paper's figure: 8 pt texts, 0.75 pt lines, the Okabe-Ito colors; `serif=.true.` in Latin Modern Roman); the default of a new figure is `FORESIGHT_THEME`, else `classic` |
| `set_paxis(n, [min], [max], [step], [start], [end], [tics], [label])` | `set paxis 2 range [0:100]`, `set paxis 2 tics 25`, `set paxis 1 label "speed"` |
| `set_spiderplot([on])`, `set_style_spiderplot(words)` | `set spiderplot`, `set style spiderplot fs transparent solid 0.2 border lw 2` |
| `set_style_boxplot(words)` | `set style boxplot nooutliers sorted fraction 0.95` |
| `set_style_histogram(style, [gap], [lw])` | `set style histogram clustered gap 1`, `rowstacked`, `columnstacked` (one stack per series, `labels` its row names), `errorbars gap 1 lw 2` (`plot(..., ylow, yhigh)` the error bar ends) |
| `new_histogram([title], [at], [lt])` | `plot newhistogram "title" at X lt N, ...`: the histograms plotted next form a new group of the plot |
| `set_label(text, x, y, [tag], [system], [justify], [rotate], [color], [front], [point], [pt], [ps], [offset], [offset_system])`, `unset_label([tag])` | `set label 1 "peak" at 3,1 right rotate by 30 tc "red" front point pt 7 offset 1,0`; `offset_system='graph'` (`offset graph 0.1, 0.1`; two words for x and y) the offset's systems, `character` by default; `system='graph'` or `'graph first'` (x then y): the coordinate systems (`first`, `second`, `graph`, `screen`, `character`), `first` by default ([Labels, arrows and objects](/guide/gnuplot/text#labels-arrows-and-objects)) |
| `set_arrow(x1, y1, x2, y2, [tag], [system], [to_system], [relative], [head], [length], [angle], [filled], [front], [lc], [lw], [dt])`, `unset_arrow([tag])` | `set arrow from 1,2 to 3,4 heads size 0.2,20 filled lw 2`; `relative`: `rto`; `head` `head`, `nohead`, `backhead`, `heads`; `filled` `nofilled` (default), `filled`, `empty`, `noborder` |
| `set_object(kind, x, y, [tag], [system], [width], [height], [radius], [angle], [arc], [fc], [fs], [lw], [dt], [layer], [clip], [z])`, `unset_object([tag])` | `set object rect from 1,2 to 3,4`, `rect center 2,3 size 1,1` (`width`, `height`), `circle at 2,0 size 0.5 arc [0:90]`, `ellipse ... angle 30`, `polygon from ... to ...`; `fc`, `fs` the fill, `dt` a dashed border, `layer` `behind`, `back`, `front`; in 3D views a polygon's heights `z` and `layer='depthorder'` (sorted with the pm3d quadrangles) |
| `add_label(label)`, `add_arrow(arrow)`, `add_object(object)` | the same from the `label_object`, `arrow_object`, `shape_object` of `foresight_annotations` (each coordinate in its own system), as the interpreter builds them |
| `set_boxwidth([width], [relative])` | `set boxwidth 0.5`, `set boxwidth 0.8 relative`; no `width`: boxes touching |
| `set_readout([on], [position], [opaque], [size])` | `set readout top right horizontal noopaque size 30`, `unset readout` (foresight extension, see [Readouts](/guide/gnuplot/styles#readouts)) |
| `set_refresh(seconds)` | reload period of the HTML page |
| `set_text([charset], [colors])` | text output (`.txt`, `-`): `charset` `dumb` (default) or `half`, `quadrants`, `sextants`, `braille`, the `set terminal block` sets; `colors` `mono` (default), `ansi`, `ansi256`, `ansirgb` |

### `plot` options

| Argument | Meaning | Default |
|---|---|---|
| `title` | key entry; empty for none | none |
| `with` | `lines`, `points`, `linespoints`, `impulses`, `steps`, `fsteps`, `histeps`, `dots`, `yerrorbars`, `xerrorbars`, `xyerrorbars`, `yerrorlines`, `xerrorlines`, `xyerrorlines`, `boxerrorbars`, `boxxyerror`, `candlesticks`, `financebars`, `boxplot` ([Box styles](/guide/gnuplot/styles#box-finance-and-boxplot-styles)), `vectors`, `arrows`, `ellipses`, `polygons`, `labels`, `sectors` ([Shapes](/guide/gnuplot/styles#vectors-ellipses-polygons-labels-and-sectors)), `parallelaxes`, `spiderplot` ([Parallel axes](/guide/gnuplot/styles#parallel-axes-and-spider-plots); abbreviated as gnuplot: `l`, `p`, `lp`, `i`, `st`, `fs`, `his`, `d`, `yerr`, ...; [Lines, steps](/guide/gnuplot/styles#lines-steps-and-impulses)); `circles`, `pie` ([Circles and pies](/guide/gnuplot/styles#circles-pies-and-donuts)); `gauge`, `radar`, `rose` ([Gauges](/guide/gnuplot/styles#gauges-radars-and-roses)); `boxes`, `filledcurves` ([Boxes](/guide/gnuplot/styles#boxes-and-filled-curves)); `histograms` ([Histograms](/guide/gnuplot/styles#histograms)), the rows at `x`; `readout`, the last finite `y` in seven-segment digits ([Readouts](/guide/gnuplot/styles#readouts)) | `lines` |
| `radius`, `angles` | circles only: radii [x units] (NaN: the default), and `angles(2, n)` start and end of wedges [deg] | 2% of the plot width; whole circles |
| `donut` | pie only (`with='pie'`): the hole, a fraction of the radius | 0, a pie |
| `scale` | gauge only (`with='gauge'`): the values at the ends of the sweep, `[0._R8P, 8000._R8P]`; cells with `fs='segments N'` | required |
| `linear` | rose only (`with='rose'`): the radius, not the area, by value | `.false.` |
| `close` | candlesticks and financebars: the closing values, `y` the opening ones, `ylow`/`yhigh` the low and high | required |
| `whiskerbars` | candlesticks: whisker crossbars, a fraction of the box width | none |
| `factors` | boxplot: the level of each value of `y` (one box per level, named on the x axis) | one box |
| `dx`, `dy` | vectors: the arrow extents | required |
| `length`, `angle` | arrows: lengths and angles [deg]; `angle` also rotates ellipses [deg] and spans sectors [angle unit] | required (arrows) |
| `head` | vectors and arrows: gnuplot words, `'heads filled'`, `'nohead'` | `'head'` |
| `major`, `minor` | ellipses: diameters in x and y units (`major` alone for both, negative for the default size) | 5% x 3% of the plot |
| `labels`, `label` | labels: the texts, and gnuplot option words `'left rotate by 30 offset 1,0 point tc "red"'` | required, none |
| `width`, `origins` | sectors: annular widths, and centres `(2, n)` | required, `[0, 0]` |
| `at` | parallelaxes: the position of the axis | its number |
| `labels` | also the row names of a spider plot (its key), on any of its items, and of a column stack (`columnstacked` histograms) | none |
| `curve` | filledcurves: gnuplot words `'x1'`, `'x2'`, `'xy=2,0'`, `'above'`, `'below'` (with `base` or a band `ylow`) | closed, or to `base`/`ylow` |
| `xlabels` | text labels of the points (gnuplot `xtic(N)`), blank for none: they replace the x ticks | — |
| `width` | boxes only: the width of each box (NaN: the default) | `set_boxwidth`, else touching |
| `base` | filledcurves only: fill down to the line y = `base` (with `ylow`: the band between `ylow` and `y`) | the closed polygon |
| `fs` | the filled styles (boxes, filledcurves, histograms, circles, pie, gauge, radar, rose, boxerrorbars, boxxyerror, candlesticks, boxplot, ellipses, polygons, sectors): gnuplot fill style words, `'solid 0.5 noborder'` | `set_style_fill` |
| `format` | readouts only: printf format with a field width, `'%9.2e'`; a readout takes `lc`, no other style option | `'%10.3e'` |
| `lc` | color, any SVG color (`'#e51e10'`, `'red'`; scripts read gnuplot's [color names](/guide/gnuplot/styles#color-names) instead) | the linetype colors, by series |
| `lw` | line width [px] | 1 |
| `dt` | dash type 1..5 | 1 (solid) |
| `ps` | point size factor | 1 |
| `pt` | gnuplot point type: 0 a dot, 1 plus, 2 cross, 3 star, 4-5 square, 6-7 circle, 8-9 triangle, 10-11 inverted triangle, 12-13 diamond, 14-15 pentagon (odd ones from 5 filled), cycling every 15 | round dot |
| `ylow`, `yhigh` | vertical error bar ends, for `yerrorbars`, `xyerrorbars`, and `histograms` with `set_style_histogram('errorbars')` | — |
| `xlow`, `xhigh` | horizontal error bar ends, for `xerrorbars`, `xyerrorbars` | — |
| `axes` | `x1y1`; `x1y2` for the second y axis, `x2y1` for the second x axis, `x2y2` both (each scaled on its own, ticks off until `set_y2tics`/`set_x2tics`) | `x1y1` |

`x` and `y` may contain NaN: those points, and non-positive values on log axes, are gaps in the line.

```fortran
call fig%plot(x, y, title='measured', with='yerrorbars', ylow=y - dy, yhigh=y + dy)
call fig%plot(x, fit, title='model', lc='black', dt=2_I4P)
```

### Ranges

As gnuplot `set xrange [min:max]`: an absent end is autoscaled, and an autoscaled end extends outward to the next
tick. `min > max` reverses the axis.

```fortran
call fig%set_xrange(min=10.0_R8P, max=0.0_R8P)   ! reversed
call fig%set_yrange(max=1.0_R8P)                 ! top fixed, bottom autoscaled
call fig%set_xrange()                            ! back to full autoscale
```

### Multiplot

`set_multiplot(rows, cols, title)` lays out a grid filled row by row, starting from the first panel. Settings and
plots apply to the current panel; `next_panel` moves on, carrying the settings over (not the series), as gnuplot does.
Panels never plotted stay blank.

```fortran
call fig%set_multiplot(1_I4P, 2_I4P, title='Run monitor')
call fig%set_title('residual')
call fig%set_logscale('y')
call fig%plot(it, res)
call fig%next_panel
call fig%set_title('drag coefficient')
call fig%unset_logscale('y')
call fig%plot(it, cd)
```

Without `rows` and `cols`, `set_multiplot` starts a manual multiplot: each `next_panel` adds a panel, placed in the
box of `set_origin` and `set_size` (page fractions from the bottom left, below the title), for insets:

```fortran
call fig%set_multiplot(title='Run monitor')
call fig%plot(it, cd, title='cd')
call fig%next_panel
call fig%set_origin(0.35_R8P, 0.35_R8P)
call fig%set_size(0.55_R8P, 0.5_R8P)
call fig%set_logscale('y')
call fig%plot(it, res)
```

### Output

`save` picks the format from the file name: `.svg` static vector, `.html`/`.htm` interactive page, `.png` standalone
raster PNG, `.pdf` PDF, `.tex` a LaTeX picture (cairolatex), `.txt` text, `-` text on the standard output. See
[Output Formats](output-formats).

### What a document needs

`save(file, info=meta)` also returns a `figure_info`: what a report or a paper writes around the figure.

```fortran
use foresight, only : figure_info, figure_object
type(figure_object) :: fig
type(figure_info)   :: meta

call fig%set_caption('Residuals of the run.')
call fig%save('residuals.svg', info=meta)
print '(A)', '!['//meta%alt//']('//meta%file//')'
print '(A)', '*'//meta%caption//'*'
```

| Field | Value |
|---|---|
| `file` | the file written (`NAME.tex` for a LaTeX picture) |
| `graphics` | the PDF a LaTeX picture includes (`NAME.pdf`, `NAME-inc.pdf` when standalone), empty otherwise |
| `format` | `svg`, `html`, `png`, `pdf`, `tex` or `txt` |
| `width_px`, `height_px` | the page size [px]; 0 for text |
| `width_cm`, `height_cm` | the page size [cm] at 96 px to the inch, the PDF's page; 0 for text |
| `alt` | an alternative text: the multiplot title, then each panel's title, axis labels and key titles, as sentences (`Plot: Residual history. x axis: iteration. y axis: residual. Series: rho, u.`); enhanced markup dropped, TeX math kept; `Plot.` when the figure has none of these texts |
| `caption` | `set_caption`'s text (`set caption "..."` in scripts), empty if unset |

The caption is not drawn: it belongs to the document (a LaTeX `\caption`, the text under a Markdown image). An `html`
page shows it under the plot on request, `fig%set_html_caption(.true.)` (scripts: `set terminal html caption`), its
Markdown rendered by BARUCH; raw HTML is shown as text and `javascript:` links lose their destination, so a caption
from a user cannot inject script into the page. Off by default: a document embedding the page captions it itself.
[Path F](../tutorial/03-papers-and-reports/08-a-figure-in-a-report) writes reports with it.

## Scripts from Fortran

`script_object` runs gnuplot-subset scripts, the same interpreter the command line uses. Errors are returned, never
stopped on:

```fortran
type(script_object)           :: gp
character(len=:), allocatable :: iomsg
integer(I4P)                  :: iostat

call gp%init('monitor.html')                    ! default output
call gp%run_file('monitor.gp', iostat, iomsg)
if (iostat /= 0) print '(A)', iomsg              ! e.g. monitor.gp:7: unsupported command "bind"
call gp%execute('replot', iostat, iomsg)        ! one statement
```

| Procedure | Purpose |
|---|---|
| `init(output, [theme])` | reset; plots go to `output` until `set output`; `theme` the default output theme |
| `run_file(file, iostat, iomsg, [args])` | run a script file; `args(:)` (at most 9) are `ARG1` ... `ARG9` and the array `ARGV`, `ARGC` their number, `ARG0` the file, as `gnuplot -c` |
| `run_text(text, iostat, iomsg, [source])` | run script text, `source` names it in messages |
| `execute(statement, iostat, iomsg)` | run one statement |

After a run, `gp%output` is the current output file, `gp%data_files(k)%text`, for `k` up to
`size(gp%data_files)`, are the data files read (and the scripts loaded), `gp%last_plot` the items of the last
`plot`, and `gp%figure` the `figure_object` the script built: a program can go on with the API on it, or save it
elsewhere. `gp%symbols%value_of(name, v, found)` and `gp%symbols%string_of(name, text, found)` read the script
variables (`STATS_mean`, `FIT_WSSR`, ...).

## Times

`use foresight` exports gnuplot's time conversions, seconds since 1970-01-01 00:00 UTC
([Time data](/guide/gnuplot/data#time-data)):

```fortran
use foresight, only : civil_time, strftime, strptime
real(R8P) :: t
logical   :: ok

t = civil_time(2024_I8P, 3_I8P, 1_I8P, 10_I8P, 30_I8P, 0.0_R8P)    ! 2024-03-01 10:30:00
print '(A)', strftime('%a %d %b %Y %H:%M', t)                      ! Fri 01 Mar 2024 10:30
call strptime('%Y-%m-%d %H:%M', '2024-03-02 08:00', t, ok)         ! ok false if the text does not match
call fig%set_time_axes('x')
call fig%set_format('%H:%M', 'x')
```

## Fitting a model

`fit` is gnuplot's `fit` for a Fortran function `model(x, p)`: the same Marquardt-Levenberg steps, so the same
parameters, errors and iterations as gnuplot to its printed digits. It is silent unless `report` is given:

```fortran
use foresight, only : fit, fit_result
real(R8P)        :: h(5) = [0.1_R8P, 0.05_R8P, 0.025_R8P, 0.0125_R8P, 0.00625_R8P]
real(R8P)        :: e(5) = [2.10e-3_R8P, 5.30e-4_R8P, 1.29e-4_R8P, 3.33e-5_R8P, 8.20e-6_R8P]
real(R8P)        :: q(2) = [1.0_R8P, 1.0_R8P]    ! initial c, p; fitted on return
type(fit_result) :: r

call fit(power_law, h, e, q, names=['c', 'p'], result=r)                  ! silent
call fit(power_law, h, e, q, names=['c', 'p'], report='-')                ! gnuplot's report on the standard error
call fit(power_law, h, e, q, names=['c', 'p'], report='fit.log')          ! appended to a file
if (len(r%message) > 0) print '(A)', r%message   ! e.g. Singular matrix in Invert_RtR; q unchanged
contains
   function power_law(x, p) result(f)
   real(R8P), intent(in) :: x, p(:)
   real(R8P)             :: f
   f = p(1) * x**p(2)
   endfunction power_law
```

| Argument | Purpose |
|---|---|
| `model` | `function model(x, p)`, real `x`, real `p(:)`: the model at `x` (interface `model_function`) |
| `x`, `y` | the data |
| `params` | initial values in, fitted values out (unchanged on failure) |
| `names` | parameter names in the report (`p1`, `p2`, ... if absent) |
| `err` | errors of `y`: weights `1/err**2` (unit weights if absent) |
| `settings` | `fit_settings`: `limit` (1e-5), `limit_abs`, `maxiter` (0, none), `start_lambda`, `lambda_factor` (10), `prescale`, `errorscaling` (gnuplot's `set fit` options) |
| `result` | `fit_result`: `params`, `errors` (gnuplot's `a_err`), `correlation`, `wssr`, `stdfit`, `p`, `ndf`, `niter`, `converged`, `message` (empty on success), `progress`, `stop_text` (why it stopped), `last_wssr`, `has_errors`, `weighted` |
| `report` | `'-'` the standard error (progress lines and results, as gnuplot's terminal), a file name (appended, gnuplot's `fit.log`) |

`fit_report(result, names, destination, [source], [function_text], [progress])` writes gnuplot's report of a
`fit_result` (`destination` `'-'` the standard error, else a file, appended). Scripts fit user functions with
`fit f(x) 'file' using 1:2 via a, b` ([gnuplot subset](/guide/gnuplot/commands#fit)).

## Statistics

`stats` is gnuplot's `stats` for Fortran arrays, the same values as gnuplot's `STATS_*` variables:

```fortran
use foresight, only : stats, stats_report, stats_result
type(stats_result) :: r

r = stats(cd)                                  ! one column: r%y%mean, r%y%stddev, r%y%median, ...
r = stats(h, error)                            ! two columns: r%x, r%y, r%slope, r%intercept, r%correlation, ...
print '(A,F8.5,A,F8.5)', 'cd = ', r%y%mean, ' +- ', r%y%stddev
call stats_report(r, unit=error_unit, formatted=.true.)   ! gnuplot's report
```

| Component | Value |
|---|---|
| `records` | number of values |
| `invalid`, `blank`, `blocks`, `headers`, `outofrange`, `columns` | the counts gnuplot reports of a file (a script's `stats`) |
| `x`, `y` (`stats_column`) | `mean`, `stddev`, `ssd` (sample), `skewness`, `kurtosis`, `adev`, `mean_err`, `stddev_err`, `skewness_err`, `kurtosis_err`, `sum`, `sumsq`, `min`, `max`, `median`, `lo_quartile`, `up_quartile`, `index_min`, `index_max` (0-based); `y` is the only column of `stats(y)` |
| `two` | two columns given |
| `slope`, `intercept`, `slope_err`, `intercept_err`, `correlation`, `sumxy`, `pos_min_y`, `pos_max_y` | the least squares line of two columns, gnuplot's |

`stats_report(r, unit, formatted)` writes gnuplot's report: its screen layout (`formatted`), or the name-tab-value
lines gnuplot writes to a `set print` file. Scripts call `stats 'file' using N[:M]` ([gnuplot subset](/guide/gnuplot/commands#stats)).

## Errors

By default, the figure API stops with `error stop` on invalid inputs: `x` and `y` of different sizes, an unsupported
style, error bar styles without their bounds, a log axis over a non-positive fixed range, a full multiplot layout.
The interpreter instead reports every error through `iostat`/`iomsg`.

In long-running solvers or in-situ post-processing where a bad plot call must never abort the simulation, switch the
figure to solver-safe mode with `set_abort_on_error(.false.)`: invalid calls return immediately without mutating state
and record the first error until `clear_error()` is called.

```fortran
call fig%set_abort_on_error(.false.)
call fig%plot(x, y, with=user_style)
if (.not. fig%ok()) then
   write(error_unit, '(A)') fig%last_error()
   call fig%clear_error()
endif
```

A file that cannot be written (a missing directory, a full disk, an unsupported extension) also stops the program when
`abort_on_error` is true, unless `save` is asked for the status (or `set_abort_on_error(.false.)` is active): a run
should not die for a plot.

```fortran
call fig%save('figures/residuals.svg', iostat=status, iomsg=message)   ! integer(I4P), character(len=:), allocatable
if (status /= 0) write(error_unit, '(A)') message
```

`iostat` is 0 and `iomsg` empty when the file is written. Files are written under a temporary name and renamed: after a
failure the previous file is still there, whole (a `tex` save writes two files, its PDF first). The size of the file is
compared with what was written, since gfortran reports no error for the data a full disk loses.

## Threads

OpenMP parallelism in foresight has two distinct layers:

1. **Internal CFD-HPC block & tile parallelism (all three compilers, including gfortran):** every numeric CFD extraction
   and 3D rendering kernel (`slice_field`, `los_field`, `slice_oblique_field`, `isosurface_object%extract_mesh`,
   `volume_object%pool_mesh`/`gaussian_blur`/`to_u8`, `scene3d_object` 32×32 tile rasterization/SSAO/SSAA, and
   `raycast_volume_composite`) uses `default(none)` OpenMP regions with zero deferred-length character operations inside
   parallel regions, achieving **6–8×** bit-identical scaling on `gfortran` (`threads-gnu-cfd`, `foresight-gnu-omp`),
   `nvfortran` (`threads-nvf`), and `ifx` (`threads-intel`, `foresight-intel-omp`). See
   [OpenMP Block & Tile Parallelism](cfd-3d#openmp-block-tile-parallelism).
2. **Concurrent `figure_object` / `script_object` rendering across threads:** distinct figures and interpreters may be
   drawn and saved at once by distinct threads with the compilers whose deferred-length character runtime is thread-safe:

| Compiler | CFD/3D internal OpenMP | Concurrent `figure_object` / `script_object` |
|---|---|---|
| `nvfortran 26.9` (`-mp`, `threads-nvf`) | yes (6.8×, 0 diffs) | yes: 64 figures + 32 interpreters on 16 threads, 0 diffs |
| `ifx 2026.2` (`-qopenmp`, `threads-intel`) | yes (7.8×, 0 diffs) | yes: 64 figures + 32 interpreters on 16 threads, 0 diffs |
| `gfortran 11` to `16.2` (`-fopenmp`, `threads-gnu-cfd`) | **yes** (6.2×, 0 diffs) | **no**, whatever the flags (GCC PR 113797) |

gfortran keeps the length of the result of every deferred-length character function in a static variable, shared by
all the threads that call it, with `-fopenmp` and `-frecursive` too: foresight's text formatting is made of such
functions. A one-line change of gfortran (`TREE_STATIC` to `TREE_ADDRESSABLE` in `gcc/fortran/trans-expr.cc`, found
on 16.2.0) makes the same program correct; the defect is
[GCC PR 113797](https://gcc.gnu.org/bugzilla/show_bug.cgi?id=113797). With gfortran, keep `figure_object%save` on one
thread (or parallelize across MPI ranks via `foresight-mpi`), while enjoying full OpenMP scaling inside CFD extraction
and 3D rendering.

No one-time global initialisation is required before starting threads (image base64 encoding is pure and stateless).
One figure is never used by several threads at once. Script interpreters
(`script_object`) are independent too, with the same compilers: each its variables, function blocks, `rand`
generator, `set overflow` mode and `palette(z)` palette, its figure its custom dash patterns, so distinct
interpreters may run on distinct threads (`foresight_threads_test` runs 32 of them, with function blocks,
assignments inside expressions, `rand`, `palette(z)` and custom dash patterns, on 16 threads). One interpreter is
never used by several threads at once. foresight keeps no state of its own at module level: what is left there is
PENF's initialisation.
