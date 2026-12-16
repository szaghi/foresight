#!/usr/bin/env python3
"""foresight's CFD fields against other codes, on a real checkpoint (szaghi/foresight#14, G1 and G2).

  check_mesh.py blocks DUMP CHECKPOINT GHOSTS   the blocks read by foresight (mesh_dump blocks) against h5py's: names,
                                                corners, spacings, every interior value bitwise

  check_mesh.py reference ADAM MESH_DUMP CHECKPOINT GHOSTS WORK
                                                G2: the density, the gradient and the laplacian on the plane of a 2D
                                                checkpoint against ADAM's iris/scripts/shadowgraph.py (`--npy`, an
                                                independent code), 1e-12 of the largest value; the pressure behind an
                                                oblique shock against theory (the wedge-oblique verification); and the
                                                slice z = 0 of shadowgraph.py's synthetic 3D grid of two levels against
                                                its closed form. MESH_DUMP is the command that runs mesh_dump, WORK a
                                                directory for the files

CHECKPOINT is a rank's file of MOTIOn's XH5F format; GHOSTS the ghost layers it holds. DUMP is written by
scripts/mesh_dump.F90, built with the objects of a tests-*-hdf5 mode:

  fobis build --mode tests-gnu-hdf5 && gfortran -I exe/mod scripts/mesh_dump.F90 $(ls exe/obj/*.o | grep -v _test.o) \\
      -L <hdf5 lib> -lhdf5 -lz -o mesh_dump

Needs numpy and h5py.
"""

from __future__ import annotations

import importlib.util
import re
import shlex
import subprocess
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


def run_dump(command: str, out: Path, *args) -> Reader:
    """Run mesh_dump: its output."""
    request, checkpoint, g, null, *rest = (str(a) for a in args)
    subprocess.run([*shlex.split(command), request, checkpoint, g, null, str(out), *rest], check=True)
    return Reader(str(out))


def slice_of(r: Reader):
    """(values [first axis, second axis], low corner, spacing) of a slice."""
    n, lo, d = r.take("<i4", 2), r.take("<f8", 2), r.take("<f8", 2)
    return r.take("<f8", int(n.prod())).reshape(n[::-1]).T, lo, d


def check_reference(adam: str, command: str, checkpoint: str, g: int, work: str) -> int:
    """Slices against shadowgraph.py's images and closed form, the pressure against theory."""
    sys.dont_write_bytecode = True  # nothing is written in ADAM's tree
    spec = importlib.util.spec_from_file_location("shadowgraph", Path(adam) / "iris/scripts/shadowgraph.py")
    sg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(sg)
    out, status = Path(work), 0
    run, step = Path(checkpoint).parent, int(re.search(r"-(\d{9})-proc", checkpoint).group(1))
    for kind, field in (("density", "r"), ("schlieren", "grad(r)"), ("shadowgraph", "laplacian(r)")):
        want, ext, _ = sg.image_of_run(run, step, kind, "z", [])
        got, lo, d = slice_of(run_dump(command, out / "slice.bin", "slice", checkpoint, g, "z", field))
        err = np.abs(got - want).max() / np.abs(want).max() if got.shape == want.shape else np.inf
        ok = err <= 1e-12 and np.allclose(lo, (ext[0], ext[2]))
        status |= not ok
        print(f"{'ok  ' if ok else 'FAIL'} {field}: {got.shape[0]} x {got.shape[1]} points, largest difference {err:.2e} of "
              f"the largest value ({kind})")
    p = run_dump(command, out / "point.bin", "point", checkpoint, g, "z", "(gamma-1)*(rE-0.5*(ru**2+rv**2+rw**2)/r)", 0.6,
                 0.25, 0.5).take("<f8")[0]
    ok = abs(p / 1.6963 - 1.0) <= 1e-3
    status |= not ok
    print(f"{'ok  ' if ok else 'FAIL'} pressure behind the shock at (0.6, 0.25): {p:.5f}, theory 1.6963")
    # shadowgraph.py's synthetic grid: 1 + exp(-r^2 / sigma^2), 4^3 blocks of 32^3 cells, the central ones refined
    sigma, ngc = 0.15, 2
    sg.write_synthetic(out / "blob", 4, sigma, ngc, 32)
    got, lo, d = slice_of(run_dump(command, out / "slice.bin", "slice", out / "blob/blob-000000000-proc000000.h5", ngc, "none",
                                   "r", "z", "0.0"))
    x, y = (lo[a] + (np.arange(got.shape[a]) + 0.5) * d[a] for a in range(2))
    exact = 1.0 + np.exp(-(x[:, None] ** 2 + y[None, :] ** 2) / sigma**2)
    err = float(np.linalg.norm(got - exact) / np.linalg.norm(exact))
    ok = err <= 1e-3
    status |= not ok
    print(f"{'ok  ' if ok else 'FAIL'} slice z = 0 of a Gaussian on two levels: {got.shape[0]} x {got.shape[1]} points, "
          f"relative L2 error {err:.2e}")
    return int(status)


def main() -> int:
    """Entry point."""
    if len(sys.argv) == 7 and sys.argv[1] == "reference":
        return check_reference(sys.argv[2], sys.argv[3], sys.argv[4], int(sys.argv[5]), sys.argv[6])
    if len(sys.argv) == 5 and sys.argv[1] == "blocks":
        return check_blocks(sys.argv[2], sys.argv[3], int(sys.argv[4]))
    print(__doc__)
    return 2


if __name__ == "__main__":
    sys.exit(main())
