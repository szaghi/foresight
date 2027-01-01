---
title: Temporal Statistics, Welch PSD, and Snapshot POD
---

# 5. Temporal Statistics, Welch PSD, and Snapshot POD

**Goal:** Perform unsteady statistical, spectral, and modal analysis of CFD time series directly in pure Fortran (zero
FFTW, zero LAPACK, zero Python) — streaming Chan–Welford Reynolds stresses & TKE, radix-2/Bluestein FFT & Welch PSD,
and weighted Sirovich snapshot Proper Orthogonal Decomposition (POD) — from Fortran, `.gp` scripts, or one-line CLI
flags.

```mermaid
flowchart LR
   TS["Probe Signal<br/>(CSV / .dat)"] --> PSD["welch_psd / --welch-psd<br/>Radix-2 & Bluestein FFT"]
   CK["Transient Checkpoints<br/>(XH5F / VTK series)"] --> CW["temporal_stats_series<br/>Chan–Welford Mean / RMS /<br/>Reynolds Stress / TKE"]
   CK --> POD["pod_snapshots / --pod<br/>Sirovich Jacobi + MGS<br/>Modes & Modal Energy"]
   PSD & CW & POD --> PL["CSV / VTK / PNG / SVG"]
```

## Complete Fortran Program

Save as `tut9_05_temporal.f90`. It synthesizes a two-tone vortex-shedding probe (`12 Hz` and `28 Hz`, saved as
`tut9_signal.dat`), computes its one-sided Welch PSD (`welch_psd`), streams 32 unsteady 2D wake snapshots through
`temporal_stats_object` (Chan–Welford TKE & Reynolds stresses), decomposes them with `pod_snapshots`, and plots the
3-panel summary into `tut9_05_temporal.png`:

<<< @/examples/snippets/tut9_05_temporal.f90{fortran}

<Plot name="tut9_05_temporal" png dark :width="1080" :height="380" />

### Building and running it

```bash
gfortran -O2 -I lib/mod tut9_05_temporal.f90 lib/libforesight.a -o tut9_05_temporal
./tut9_05_temporal                # writes tut9_signal.dat and tut9_05_temporal.png
```

## Complete Script Equivalent (`.gp`)

The `temporal` script directive (`temporal psd | stats | pod ...`) runs inside any `.gp` script so you can compute a
spectrum or modal decomposition and plot it in the very next line:

<<< @/examples/snippets/tut9_05_psd.gp{gp}

```bash
foresight tut9_05_psd.gp          # computes tut9_psd.csv and plots tut9_05_script.png
```

<Plot name="tut9_05_script" png dark :width="740" :height="420" />

## One-Line Command-Line Flags (`foresight`)

Every temporal analyzer is also directly callable as a standalone CLI command without writing a script:

```bash
# 1. One-sided Welch PSD from column 2 of a probe log (fs = 100 Hz, Hann window):
foresight --welch-psd tut9_signal.dat --col 2 --fs 100 --nperseg 128 --window hann -o tut9_psd.csv

# 1b. Two-probe Cross-PSD, magnitude-squared coherence, and convective phase lag:
foresight --coherence probes.dat --col 2 --col2 3 --fs 256 --nperseg 256 --window hann -o coherence.csv

# 2. Streaming Chan-Welford mean, RMS, Reynolds stresses & TKE across a checkpoint series:
foresight --temporal-stats run/wake --field u --u u --v v --w w --axis z --pos 0.0 -o wake_stats.vti

# 3. Weighted Sirovich snapshot POD (writes mode_001..006.vti + pod_energy.csv):
foresight --pod run/wake --field u --axis z --pos 0.0 --modes 6 -o wake_pod

# 4. Towne-Schmidt-Colonius Spectral POD (writes wake_spod_spod_eigs.csv + wake_spod_spod_energy.csv):
foresight --spod run/wake --field u --axis z --pos 0.0 --fs 64 --nperseg 64 --modes 4 -o wake_spod

# 5. Exact Dynamic Mode Decomposition (writes wake_dmd_dmd_spectrum.csv):
foresight --dmd run/wake --field u --axis z --pos 0.0 --dt 0.01 --rank 8 -o wake_dmd
```

## High-Resolution Von Kármán Wake POD, Coherence, SPOD & DMD Cookbook Examples

<Plot name="cb_temporal_pod_psd" png dark :width="1080" :height="680" caption="Primary and quadrature shedding POD modes, cumulative modal energy, and Welch PSD with harmonics" />

<Plot name="cb_modal_spod" png dark :width="1080" :height="380" caption="Spectral POD (SPOD) eigenvalue spectrum showing sharp rank-1 separation at 10 Hz and 22 Hz and the corresponding coherent traveling-wave spatial modes" />

<Plot name="cb_modal_dmd" png dark :width="1080" :height="380" caption="Exact DMD discrete Ritz eigenvalues relative to the unit circle and recovered spatial modes for damped (6 Hz) and growing (15 Hz) wake instabilities" />

## Why it works

- **Cancellation-proof streaming stats (`temporal_stats_object`):** Shifts samples by the first-snapshot anchor before
  applying Chan–Welford online updates, keeping $O(N_{\text{dof}})$ memory across thousands of checkpoints while
  remaining accurate even under $10^6$ DC offsets.
- **Arbitrary-length pure-Fortran FFT (`fft_1d`):** Uses iterative radix-2 Cooley–Tukey for $N = 2^m$ and exact
  Bluestein chirp-$z$ convolution for arbitrary $N \ge 1$ (including prime segment lengths), so `welch_psd` conserves
  Parseval variance to machine precision with zero FFTW linkage.
- **Weighted Sirovich Snapshot POD (`pod_snapshots`):** Forms the symmetric $M \times M$ correlation matrix
  $C_{ij} = \langle\mathbf{u}'(t_i), \mathbf{u}'(t_j)\rangle_W$ in OpenMP, solves the eigenproblem via pure-Fortran
  cyclic Jacobi, and applies modified Gram–Schmidt $W$-reorthogonalization ($\|\Phi^T W \Phi - I\|_\infty \le 10^{-13}$).
  Export modes directly to `mesh_plane` (`pod%mode_to_plane`), `volume_object` (`pod%mode_to_volume`), or VTK
  (`pod%write_mode_vtk`).

## Try this

- Change `window='hann'` to `'blackman'` or `'rect'` in `tut9_05_temporal.f90` to compare spectral leakage vs. main-lobe
  width around the 12 Hz and 28 Hz peaks.
- Reconstruct snapshot 1 from only the first 2 POD modes with `call pod%reconstruct(1_I4P, 2_I4P, rec)` and measure the
  L2 reconstruction error against `snaps(:, 1)`.
- Pass a vector of cell volumes `weights=dv` into `pod_snapshots(snaps, pod, weights=dv, ...)` for non-uniform or AMR
  grids so modal energy corresponds to the true physical $L^2(\Omega)$ integral.

## Pitfalls

- **DC offset in `welch_psd`:** `welch_psd` detrends each segment mean by default; when plotting on a log y-axis, skip
  bin 1 ($f = 0\,\text{Hz}$) or floor at `1e-12` (`max(psd(2:), 1e-12)`) so zero bins do not trigger a log-scale error.
- **Subtracting the temporal mean in POD:** Pass `subtract_mean=.true.` (the default) when analyzing unsteady
  fluctuations; set `subtract_mean=.false.` only when you deliberately want Mode 0 to represent the mean flow.

Reference: [Batch Time-Series & Animations](/guide/animations#temporal-statistics-welch-psd-and-snapshot-pod),
[Command Line](/guide/cli).
**Next:** [Cookbook recipes →](/tutorial/cookbook)
