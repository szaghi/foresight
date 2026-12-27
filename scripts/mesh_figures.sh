#!/usr/bin/env bash
# The figures of the documentation drawn from HDF5 checkpoints: docs/examples/mesh/*.gp into docs/public/mesh, twice, in the
# washi theme and, -dark, in the night one. Not part of docs_examples.sh: they need a foresight built with HDF5 and data
# that are not in the repository.
#
# Usage: mesh_figures.sh "FORESIGHT" DATA [NAME...]
#        mesh_figures.sh --iris-2d [OUT_DIR]
#        mesh_figures.sh --iris-3d [OUT_DIR]
#        mesh_figures.sh --iris-batch [OUT_DIR]
#   FORESIGHT    the command that runs it (`bin/foresight` of fobis build --mode foresight-gnu, or a container's)
#   DATA         the directory holding the files the scripts name, read only
#   NAME         the scripts to run (wedge, ...), all by default
#   --iris-2d    generate all five IRIS 2D CFD plates (plate, split, flow, stream, panels) purely from foresight
#   --iris-3d    generate IRIS 3D volume stills (front, rear) and 3D Q-criterion wake purely from foresight
#   --iris-batch run the 240-frame 1280x720 IRIS 3D orbit & transient OpenMP/MPI benchmark and generate GIFs
set -euo pipefail
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
if [ "${1:-}" = "--iris-2d" ]; then
  shift
  exec python3 "$root/scripts/check_iris_2d.py" "$@"
fi
if [ "${1:-}" = "--iris-3d" ]; then
  shift
  exec python3 "$root/scripts/check_iris_3d.py" "$@"
fi
if [ "${1:-}" = "--iris-batch" ]; then
  shift
  exec python3 "$root/scripts/check_iris_batch.py" "$@"
fi
read -ra foresight <<< "$1"; data=$(readlink -f "$2"); shift 2
work=${MESH_FIGURES_WORK:-$(mktemp -d)}; mkdir -p "$work"
names=("$@"); [ ${#names[@]} -gt 0 ] || for f in "$root"/docs/examples/mesh/*.gp; do names+=("$(basename "$f" .gp)"); done
for name in "${names[@]}"; do
  for theme in washi night; do
    dir=$work/$name-$theme; rm -rf "$dir"; mkdir -p "$dir"
    for f in "$data"/*; do ln -s "$f" "$dir/"; done
    cp "$root/docs/examples/mesh/$name.gp" "$dir/"
    (cd "$dir" && FORESIGHT_THEME=$theme "${foresight[@]}" "$name.gp" > /dev/null)
    suffix=; [ $theme = night ] && suffix=-dark
    cp "$dir/$name.svg" "$root/docs/public/mesh/$name$suffix.svg"
  done
  echo "docs/public/mesh/$name.svg"
done
