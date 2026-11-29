#!/usr/bin/env bash
# libcerf.sh: gnuplot's reference pages of the demos calling the libcerf functions (cerf, Fresnel, watchpoints), from a
# gnuplot 6.0.0 linked to libcerf 2.4: the system's gnuplot is mostly built without it (GPVAL_COMPILE_OPTIONS
# -LIBCERF) and leaves those pages empty.
#
#   $FORESIGHT_FIDELITY (default ~/.cache/foresight-fidelity, prepared by fetch.sh) receives
#     libcerf/             libcerf 2.4 (downloaded once, checked against its SHA-256) and that gnuplot, built there
#     gp/<demo>_pNN.svg    the demos' pages, replacing the system gnuplot's
#
# The svg terminal needs neither cairo nor gd: this gnuplot writes the same bytes as the system's where both draw.
# Run once after fetch.sh, before run.sh (which renders gnuplot's pages only when they are missing).
set -euo pipefail
W=${FORESIGHT_FIDELITY:-$HOME/.cache/foresight-fidelity}
URL=https://jugit.fz-juelich.de/mlz/libcerf/-/archive/v2.4/libcerf-v2.4.tar.gz
SHA=85c2f2c84a118f2f1714406d9251482e86ed4f15bac44f37888fa9d883fff04a
DEMOS="cerf Fresnel watchpoints"
[ -f "$W/gnuplot-6.0.0.tar.gz" ] || { echo "libcerf.sh: run scripts/fidelity/fetch.sh first" >&2; exit 1; }
C=$W/libcerf
mkdir -p "$C"
T=$C/libcerf-v2.4.tar.gz
[ -f "$T" ] || curl -fsSL --retry 3 -o "$T" "$URL"
echo "$SHA  $T" | sha256sum -c --quiet - || { echo "libcerf.sh: $T: SHA-256 mismatch (delete it to download again)" >&2; exit 1; }
if [ ! -x "$C/inst/bin/gnuplot" ]; then
  rm -rf "$C/src" "$C/build" "$C/gp"
  mkdir -p "$C/src" "$C/gp"
  tar xzf "$T" -C "$C/src" --strip-components=1
  cmake -S "$C/src" -B "$C/build" -DCMAKE_INSTALL_PREFIX="$C/inst" -DCMAKE_BUILD_TYPE=Release -DBUILD_TESTING=OFF \
    > "$C/cmake.log" 2>&1
  cmake --build "$C/build" -j 4 > "$C/make.log" 2>&1
  cmake --install "$C/build" > "$C/install.log" 2>&1
  tar xzf "$W/gnuplot-6.0.0.tar.gz" -C "$C/gp" --strip-components=1
  (cd "$C/gp" && PKG_CONFIG_PATH=$C/inst/lib/pkgconfig:$C/inst/lib64/pkgconfig ./configure --prefix="$C/inst" \
     --without-qt --without-x --without-cairo --without-lua --disable-wxwidgets --without-readline --with-libcerf \
     --without-gd --without-latex --without-tutorial > "$C/gp_configure.log" 2>&1 && \
   make -j 4 -C src > "$C/gp_make.log" 2>&1 && make -C src install > "$C/gp_install.log" 2>&1)
fi
export LD_LIBRARY_PATH=$C/inst/lib:$C/inst/lib64${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}
"$C/inst/bin/gnuplot" -e 'print GPVAL_COMPILE_OPTIONS' 2>&1 | grep -q '+LIBCERF' || \
  { echo "libcerf.sh: $C/inst/bin/gnuplot has no libcerf (see $C/gp_configure.log)" >&2; exit 1; }
mkdir -p "$W/gp" "$W/jobs"
for d in $DEMOS; do
  job=$W/jobs/libcerf_$d
  rm -rf "$job"; cp -r "$W/demo" "$job"
  rm -f "$W/gp/${d}"_p[0-9][0-9].svg "$W/gp/${d}"_p[0-9][0-9].png
  (cd "$job" && timeout 120 "$C/inst/bin/gnuplot" -c "fid_$d.dem" "$W/gp" < /dev/null > /dev/null 2>&1) || true
  rm -rf "$job"
  echo "libcerf.sh: $d: $(ls "$W/gp/${d}"_p[0-9][0-9].svg 2>/dev/null | wc -l) pages"
done
