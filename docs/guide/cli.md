---
title: Command Line
---

# Command Line

```
usage: foresight [options] [SCRIPT]
       foresight [options] -c SCRIPT [ARG1 ... ARG9]

Render a scientific plotting or CFD scene SCRIPT to HTML (default), SVG, PNG, PDF, TeX or text.

options:
  -c, --call SCRIPT ARGS  run SCRIPT with ARGS as ARG1 ... ARG9 (ARGC their number), as gnuplot -c
  -e, --execute COMMANDS  run COMMANDS before SCRIPT (repeatable)
  -o, --output FILE       default output file (.html, .svg, .png, .pdf, .tex, .txt or -)
  -t, --theme NAME        default output theme: classic vfd lcd washi night paper
  -w, --watch [SECONDS]   re-run when SCRIPT or its data files change (default 1 s)
      --max-cycles N      stop watching after N polls
      --frames RANGE      render checkpoints matching --run (all or START:END[:STRIDE])
      --run PREFIX        checkpoint path prefix for --frames
      --orbit N[,EL[,R]]  render N-frame 360-deg camera orbit of a scene { ... } script
      --out-dir DIR       output directory for numbered frames and frames.txt (default frames)
      --prefix NAME       frame filename prefix (default frame)
      --encode FILE       encode frames to .gif/.apng (pure Fortran) or .mp4 (via ffmpeg)
      --fps N             frame rate for --encode (default 24)
      --temporal-stats P  stream Chan-Welford mean/RMS/TKE across checkpoint series prefix P
      --welch-psd FILE    compute Welch one-sided PSD from 1D probe log FILE (--col, --fs, --nperseg)
      --pod PREFIX        compute Sirovich snapshot POD across checkpoint series (--field, --modes)
  -V, --version           show the version
  -h, --help              show this help
```

## Output file

Plots go to `SCRIPT.html` (the script name without directory and extension), or `foresight.html` when only `-e`
commands are given. `-o` changes that default: any output `save` takes (`.svg`, `.png`, `.html` or `.htm`, `.pdf`, `.tex`,
`.txt`, `-` the standard output); inside the script, `set output` wins, and `set terminal` changes the extension of the default output
only (`set terminal dumb` or `block` sends it to the standard output). See [Output Formats](output-formats). After a
run that plotted, `foresight: FILE` on the standard output names the file written (not for the standard output, nor
for a script that only prints).

```bash
foresight residuals.gp                          # residuals.html
foresight -o report.svg residuals.gp            # report.svg
foresight -e "set terminal svg" residuals.gp    # residuals.svg
foresight -e "set logscale y" -e "plot 'log.dat' u 1:3"   # foresight.html, no script file
```

## Theme

`-t NAME` (`--theme NAME`) draws every plot of the run in the theme `NAME`, as `set terminal ... theme NAME` would,
unless the script sets a theme of its own: the same scripts in the light and dark colors of a site, for instance.
Without `-t`, the environment variable `FORESIGHT_THEME` gives the default (see
[Output Formats](output-formats#themes)).

```bash
foresight -t washi -o light.svg residuals.gp
foresight -t night -o dark.svg residuals.gp
```

## `-e`

`-e` commands run before the script, in the same interpreter: use them to override terminal, output or settings
without editing the script, or to plot without a script at all.

## `-c`

`-c SCRIPT ARG1 ...` runs the script with arguments, as `gnuplot -c`: inside it `ARG1` ... `ARG9` hold them as strings
(empty beyond the last), the array `ARGV` too, `ARGC` their number and `ARG0` the script name; the rest of the command
line is the arguments, at most 9. Without `-c`, `ARGC` is 0. A script calls another one with arguments by `call` (see
[Datablocks and scripts](/guide/gnuplot/scripting#datablocks-and-scripts)).

```bash
foresight -c panel.gp cd 3          # ARG1 = "cd", ARG2 = "3"
```

## Batch animations and orbits

`--orbit N[,ELEV[,RADIUS]]` parses a `scene { ... }` script once and renders `N` frames spanning a 360° spherical orbit into `--out-dir` (`frames.txt` + numbered PNGs). `--frames START:END[:STRIDE]` with `--run PREFIX` discovers matching XH5F or VTK checkpoints and evaluates the script per frame (substituting `{{FRAME}}`, `{{FILE}}`, `{{ITERATION}}`, `{{TIME}}`, and `{{OUT}}`). Add `--encode out.gif` or `out.apng` (pure Fortran, zero external deps) or `--encode out.mp4` (via `ffmpeg`) with `--fps N`. See [Animations & Batch](animations).

## Temporal statistics, Welch PSD, and Sirovich POD

Run unsteady CFD temporal and modal diagnostics directly from the command line or inside `.gp` scripts (`temporal psd|stats|pod ...`):

```bash
# Welch one-sided Power Spectral Density from column 2 of a probe log (fs = 1000 Hz)
foresight --welch-psd probe.csv --col 2 --fs 1000 --nperseg 256 --window hann -o psd.csv

# Cross-PSD, magnitude-squared coherence, and cross-phase between columns 2 and 3 (or --file2 probe2.csv)
foresight --coherence probe.csv --col 2 --col2 3 --fs 1000 --nperseg 256 --window hann -o coherence.csv

# Streaming Chan-Welford mean, RMS, and TKE across a checkpoint series on slice z = 0
foresight --temporal-stats out/run --field 'r' --axis z --pos 0.0 --u u --v v --w w -o stats.csv

# Sirovich snapshot POD across a checkpoint series (writes pod_energy.csv and pod_coeffs.csv)
foresight --pod out/run --field 'vorticity(u,v,w)' --axis z --pos 0.0 --modes 8 -o pod_out

# Towne-Schmidt-Colonius Spectral POD (writes spod_out_spod_eigs.csv and spod_out_spod_energy.csv)
foresight --spod out/run --field 'vorticity(u,v,w)' --axis z --pos 0.0 --fs 100 --nperseg 64 --modes 4 -o spod_out

# Exact Dynamic Mode Decomposition (writes dmd_out_dmd_spectrum.csv)
foresight --dmd out/run --field 'vorticity(u,v,w)' --axis z --pos 0.0 --dt 0.01 --rank 10 -o dmd_out
```

Inside a `.gp` script, `temporal psd`, `temporal coherence`, `temporal stats`, `temporal pod`, `temporal spod`, and `temporal dmd` can generate CSV outputs and plot them immediately on the next line.

## Watch mode

`--watch [SECONDS]` runs the script, then polls every `SECONDS` (default 1, digits and a dot: `-w 0.5`) the script,
the scripts it loaded and every data file it read (size and content); when one changes, it runs again from a fresh
interpreter, printing `foresight: watching, Ctrl-C to stop` first. HTML output reloads itself in the browser every
`SECONDS` rounded to whole seconds (at least 1), keeping the zoom, unless the script sets its own
`set terminal html refresh S`; text output on the standard output clears the screen and redraws. `--max-cycles N`
stops after N polls (tests, demos), with status 0 whatever the last cycle gave. See [Live Monitoring](monitoring).

## Exit status

| Status | Meaning |
|---|---|
| 0 | success |
| 1 | error in the commands or the script, reported as `file:line: message` |
| 2 | command line error |

Errors print one line on the standard error, never a backtrace:

```
foresight: -e:1: unsupported command "bind"
```
