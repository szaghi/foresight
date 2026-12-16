#!/usr/bin/env bash
# The watch mode on the checkpoints of a running simulation (szaghi/foresight#14, 3.3): the files of a checkpoint arrive one
# by one, some of them cut short, under a watching foresight. The page must change once per complete checkpoint, never on
# a partial one, and keep its zoom.
#
# Usage: check_watch_mesh.sh "FORESIGHT"
#   FORESIGHT  the command that runs a foresight built with HDF5, `bin/foresight` or a container's, in the current directory
# The files are copies of the fixture of foresight_mesh_test, two ranks. Needs node and npm ci --prefix src/js for the zoom.
set -uo pipefail
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
read -ra foresight <<< "$1"
work=${CHECK_WATCH_WORK:-$(mktemp -d)}; mkdir -p "$work"; cd "$work" || exit 1
rm -rf run ./*.html ./*.log ./*.gp; mkdir run
fix=$root/src/tests/mesh/two-000000007 status=0
full() { cp "$fix$2" "run/two-$1$2.part"; mv "run/two-$1$2.part" "run/two-$1$2"; } # full ITERATION SUFFIX
half() { head -c $(($(stat -c %s "$fix$2") / 2)) "$fix$2" > "run/two-$1$2"; }        # the same cut short
cat > t.gp << 'GP'
stats 'run/two' mesh step last ghosts 2 field 'f' slice z 0.3
set title sprintf('iteration %d, t = %g', MESH_iteration, MESH_time)
plot 'run/two' mesh step MESH_iteration ghosts 2 field 'f' slice z 0.3
GP
expect() { # expect TEXT DRAWS ITERATION: after a few polls, the plots drawn and the iteration shown (none: no page)
  sleep 2
  local draws shown=none
  draws=$(grep -c '^foresight: t.html' watch.log)
  [ -f t.html ] && shown=$(grep -o 'iteration [0-9]*' t.html | head -1 | cut -d' ' -f2)
  if [ "$draws" = "$2" ] && [ "$shown" = "$3" ]; then echo "ok   $1: $draws drawn, iteration $shown"
  else echo "FAIL $1: $draws drawn ($2 expected), iteration $shown ($3 expected)"; status=1; fi
}
full 000000100 -proc000000.h5
GFORTRAN_UNBUFFERED_PRECONNECTED=y "${foresight[@]}" --watch 0.2 --max-cycles 150 t.gp > watch.log 2>&1 &
watcher=$!
expect 'one rank of two, no checkpoint before' 0 none
full 000000100 -proc000001.h5
expect 'both ranks, the XDMF file not yet' 0 none
half 000000100 .xdmf
expect 'the XDMF file cut short' 0 none
full 000000100 .xdmf
expect 'the first checkpoint complete' 1 100
cp t.html first.html
full 000000200 -proc000000.h5
expect 'the next one: one rank' 1 100
half 000000200 -proc000001.h5
expect 'the other rank cut short' 1 100
full 000000200 .xdmf
expect 'the XDMF file before the ranks are whole' 1 100
full 000000200 -proc000001.h5
expect 'the second checkpoint complete' 2 200
full 000000150 -proc000000.h5; full 000000150 -proc000001.h5; full 000000150 .xdmf
expect 'an older checkpoint arriving late' 2 200
wait $watcher
# a script that fails on a complete checkpoint (the ghosts forgotten) tells it once, not at every poll
echo "plot 'run/two' mesh step last field 'f' slice z 0.3" > bad.gp
"${foresight[@]}" --watch 0.1 --max-cycles 10 bad.gp > bad.log 2>&1
n=$(grep -c 'how many ghost layers' bad.log)
if [ "$n" = 1 ]; then echo 'ok   a failing script tells its error once'; else echo "FAIL a failing script tells its error $n times"; status=1; fi
if [ -d "$root/src/js/node_modules" ]; then node "$root/src/js/reload_test.js" first.html t.html || status=1
else echo 'FAIL the zoom is not checked: npm ci --prefix src/js first'; status=1; fi
[ $status = 0 ] || { echo '--- watch.log'; head -20 watch.log; }
exit $status
