#!/usr/bin/env bash
# Median save times and file sizes of a line plot and a 400x400 image (svg, html, pdf), from the objects of a test build.
#
# Usage: scripts/bench_save.sh [BUILD_DIR]   (default exe, as left by `fobis build --mode tests-gnu`; gfortran on PATH)
# Compare two commits by running it on a build of each, on an idle machine, the same compiler and flags.
set -euo pipefail
build=${1:-exe}
[[ -d "$build/obj" && -d "$build/mod" ]] || { echo "no $build/obj or $build/mod: build tests-gnu first" >&2; exit 2; }
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
objects=$(ls "$build"/obj/*.o | grep -v '_test\.o$')
gfortran -O2 -I"$build/mod" scripts/bench/save_bench.F90 $objects -o "$work/save_bench"
(cd "$work" && ./save_bench)
