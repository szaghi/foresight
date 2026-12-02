#!/usr/bin/env bash
# scripts/ci/matrix.sh in its debug mode only: one of the parallel nvfortran jobs of .github/workflows/matrix.yml.
MATRIX_MODES=debug exec bash "$(dirname "$0")/matrix.sh"
