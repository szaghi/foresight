#!/usr/bin/env bash
# scripts/ci/matrix.sh in its hdf5 mode only (the tests that read MOTIOn's HDF5 files): the gfortran and nvfortran jobs of
# .github/workflows/matrix.yml.
MATRIX_MODES=hdf5 exec bash "$(dirname "$0")/matrix.sh"
