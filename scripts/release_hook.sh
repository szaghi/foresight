#!/usr/bin/env bash
# Release hook called by scripts/release.sh after updating VERSION:
# keeps FORESIGHT_VERSION in src/lib/foresight.F90 in sync and prints its path.
set -euo pipefail
version="${1:?usage: scripts/release_hook.sh vX.Y.Z}"
file=src/lib/foresight.F90
sed -i -E "s|(FORESIGHT_VERSION = ')[^']+(')|\1${version}\2|" "$file"
printf '%s\n' "$file"
