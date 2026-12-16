#!/usr/bin/env bash
# The project's pipeline on one toolchain, run by .github/workflows/matrix.yml on each toolchain of the fobos
# [scaffold] matrix, with the fortran-toolchains environment contract: FC, CC, CXX, TOOLCHAIN, TOOLCHAIN_OS and
# TOOLCHAIN_FAMILY (gnu, nvf, intel, lfortran). Created once by fobis scaffold, then the project's: edit it freely. The same
# script runs locally, in `docker run <image>` and in CI.
#
# foresight: the suite in the debug and the optimized mode of the toolchain (tests-nvf-debug, tests-nvf, ...): the
# nvfortran 26.9 miscompilations worked around in the library show at -O0 or only at -O2 (#3); then the threads test.
# At last the tests of MOTIOn's HDF5 files (szaghi/foresight#14), built with the HDF5 of the image (hdf5).
# MATRIX_MODES picks some of them (debug, optimized, threads, hdf5; all by default): nvfortran builds foresight about ten
# times slower than ifx, so .github/workflows/matrix.yml runs its three as parallel jobs (scripts/ci/matrix-*.sh).
# The builds use the runner's 4 processors (fobis -j 4).
#
# The families in NONBLOCKING_FAMILIES are evaluated, not enforced, by scripts/ci/evaluate.sh: FoBiS tests-<family>
# only (no debug and no threads mode), judged against scripts/ci/<family>-known-failures.txt, always exit 0. LFortran is
# one until it builds every test and that list is empty (its header names the LFortran gaps in the way).
set -euo pipefail
NONBLOCKING_FAMILIES="lfortran"
case " $NONBLOCKING_FAMILIES " in *" $TOOLCHAIN_FAMILY "*) exec bash scripts/ci/evaluate.sh ;; esac
echo "toolchain: $TOOLCHAIN ($TOOLCHAIN_OS, $TOOLCHAIN_FAMILY), FC=$FC"
MATRIX_MODES=${MATRIX_MODES:-debug optimized threads hdf5}
echo "modes: $MATRIX_MODES"
HDF5_TESTS="foresight_mesh_test foresight_mesh_script_test" # the tests that read HDF5 files
# the matrix workflow does not fetch the dependencies (PENF, BeFoR64, FACE, StringiFor, BARUCH, VTKFortran)
fobis fetch
for kind in $MATRIX_MODES; do
   case $kind in
      debug)     mode="tests-$TOOLCHAIN_FAMILY-debug" ;;
      optimized) mode="tests-$TOOLCHAIN_FAMILY" ;;
      # the threads test (szaghi/foresight#12): figures and interpreters on 16 threads against one thread; not with
      # gfortran, whose deferred-length result lengths are static (GCC PR 113797)
      threads)   [[ "$TOOLCHAIN_FAMILY" == gnu ]] && continue; mode="threads-$TOOLCHAIN_FAMILY" ;;
      # only the tests that read HDF5 files; the image's HDF5 is parallel: the compiler wrapper gives the MPI libraries
      hdf5)      mode="tests-$TOOLCHAIN_FAMILY-hdf5" ;;
      *)         echo "::error::unknown mode $kind (debug, optimized, threads, hdf5)"; exit 2 ;;
   esac
   echo "::group::$mode"
   rm -rf exe
   if [[ $kind == hdf5 ]]; then
      wrapper=mpifort
      [[ "$TOOLCHAIN_FAMILY" == intel ]] && wrapper=mpiifx
      for test in $HDF5_TESTS; do
         fobis build --mode "$mode" --varset toolchain-image --fc "$wrapper" --target "src/tests/$test.F90" -j 4
         "exe/$test"
      done
      echo "::endgroup::"
      continue
   fi
   fobis build --mode "$mode" -j 4
   if [[ $kind == threads ]]; then
      OMP_NUM_THREADS=16 OMP_STACKSIZE=64M exe/foresight_threads_test
   else
      bash scripts/run_tests.sh
   fi
   echo "::endgroup::"
done
