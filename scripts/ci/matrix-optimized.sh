#!/usr/bin/env bash
# scripts/ci/matrix.sh in its optimized mode only: one of the parallel nvfortran jobs of .github/workflows/matrix.yml.
MATRIX_MODES=optimized exec bash "$(dirname "$0")/matrix.sh"
