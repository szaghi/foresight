#!/usr/bin/env python3
"""foresight's CFD fields against other codes, on a real checkpoint (szaghi/foresight#14, G1 and G2).

  check_mesh.py blocks DUMP CHECKPOINT GHOSTS   the blocks read by foresight (mesh_dump blocks) against h5py's: names,
                                                corners, spacings, every interior value bitwise

CHECKPOINT is a rank's file of MOTIOn's XH5F format; GHOSTS the ghost layers it holds. DUMP is written by
scripts/mesh_dump.F90, built with the objects of a tests-*-hdf5 mode:

  fobis build --mode tests-gnu-hdf5 && gfortran -I exe/mod scripts/mesh_dump.F90 $(ls exe/obj/*.o | grep -v _test.o) \\
      -L <hdf5 lib> -lhdf5 -lz -o mesh_dump

Needs numpy and h5py.
"""

from __future__ import annotations

import re
import sys
from pathlib import Path

import h5py
import numpy as np

NAME_LEN = 128


class Reader:
    """A raw binary file read piece by piece."""

    def __init__(self, path: str):
        self.raw, self.p = Path(path).read_bytes(), 0

    def take(self, dtype: str, n: int = 1):
        """The next `n` numbers."""
        a = np.frombuffer(self.raw, dtype, n, self.p)
        self.p += a.nbytes
        return a

    def name(self) -> str:
        """The next name."""
        return self.take(f"S{NAME_LEN}")[0].decode().strip()


def rank_files(path: str) -> list[Path]:
    """The files of every rank."""
    return sorted(Path(path).parent.glob(re.sub(r"-proc\d+\.h5$", "-proc*.h5", Path(path).name)))


def check_blocks(dump: str, checkpoint: str, g: int) -> int:
    """Every block and interior value, bitwise."""
    r = Reader(dump)
    nb, nf = (int(v) for v in r.take("<i4", 2))
    names = [r.name() for _ in range(nf)]
    time, it = float(r.take("<f8")[0]), int(r.take("<i8")[0])
    got = {}
    for _ in range(nb):
        name, n = r.name(), r.take("<i4", 3)
        lo, d = r.take("<f8", 3), r.take("<f8", 3)
        got[name] = (n, lo, d, {f: r.take("<f8", int(n.prod())).reshape(n[::-1]) for f in names})
    bad = values = blocks = 0
    low, high = np.full(3, np.inf), np.full(3, -np.inf)
    for path in rank_files(checkpoint):
        with h5py.File(path, "r") as h5:
            for key in h5:
                if not key.endswith("-origin"):
                    continue
                b = key[: -len("-origin")]
                blocks += 1
                d = h5[f"{b}-dxdydz"][()][::-1]
                lo = h5[key][()][::-1] + g * d
                if b not in got or not (np.array_equal(got[b][2], d) and np.array_equal(got[b][1], lo)):
                    bad += 1
                    continue
                low, high = np.minimum(low, lo), np.maximum(high, lo + got[b][0] * d)
                for f in names:
                    v = h5[f"{b}-{f}"][()][g:-g or None, g:-g or None, g:-g or None]
                    values += v.size
                    bad += v.tobytes() != got[b][3][f].tobytes()
    ok = bad == 0 and blocks == nb
    print(f"{'ok  ' if ok else 'FAIL'} blocks: {nb} read, {blocks} in the files, fields {' '.join(names)}, {values} values, "
          f"{bad} differing; domain {low} {high}; time {time}, iteration {it}")
    return 0 if ok else 1


def main() -> int:
    """Entry point."""
    if len(sys.argv) == 5 and sys.argv[1] == "blocks":
        return check_blocks(sys.argv[2], sys.argv[3], int(sys.argv[4]))
    print(__doc__)
    return 2


if __name__ == "__main__":
    sys.exit(main())
