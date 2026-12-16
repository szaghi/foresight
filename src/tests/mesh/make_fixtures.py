#!/usr/bin/env python3
"""The HDF5 files of foresight_mesh_test, written by h5py in the layout of MOTIOn's XH5F files.

two-000000007-proc00000{0,1}.h5, two-000000007.xdmf: the mesh of the test (15 blocks of 4 x 4 x 4 cells, two levels, 2
ghost layers) on two ranks, the first file in HDF5's oldest layout, the second in its newest; `f` is a linear field, `h`
a hash of the block and the cell. plane.h5: a 2D run on one rectilinear block, 1 ghost layer, its field named `rho-u`.

Usage: python3 src/tests/mesh/make_fixtures.py     (needs h5py and numpy; the files are committed)
"""

from pathlib import Path

import h5py
import numpy as np

HERE = Path(__file__).resolve().parent
NG, NC = 2, 4


def blocks():
    """(corner, spacing) of every block, in the order of the test."""
    n = 0
    for kb in range(2):
        for jb in range(2):
            for ib in range(2):
                if ib + jb + kb == 0:
                    for c in range(8):
                        n += 1
                        yield n, 0.25 * np.array([c & 1, (c // 2) & 1, c // 4], float), 0.5 / (2 * NC)
                else:
                    n += 1
                    yield n, 0.5 * np.array([ib, jb, kb], float), 0.5 / NC


def main():
    files = [h5py.File(HERE / f"two-000000007-proc{p:06d}.h5", "w", libver=v) for p, v in ((0, "earliest"), (1, "latest"))]
    for n, lo, d in blocks():
        rank = n % 2
        name, out = f"block_{n:09d}-proc{rank:06d}", files[rank]
        i = np.arange(1, NC + 2 * NG + 1)
        x, y, z = (lo[a] + (i - NG - 0.5) * d for a in range(3))
        zz, yy, xx = np.meshgrid(z, y, x, indexing="ij")
        kk, jj, ii = np.meshgrid(i, i, i, indexing="ij")
        out[f"{name}-origin"] = (lo - NG * d)[::-1]
        out[f"{name}-dxdydz"] = np.array([d, d, d])
        out[f"{name}-time_iteration"] = np.array([7], np.int32)
        out[f"{name}-f"] = 1.0 + 2.0 * xx - 3.0 * yy + 0.5 * zz
        out[f"{name}-h"] = ((n * 7919 + ii * 31 + jj * 17 + kk * 13) % 1009) * 0.1
    for f in files:
        f.close()
    (HERE / "two-000000007.xdmf").write_text(
        '<?xml version="1.0" encoding="utf-8"?>\n<Xdmf Version="3.0">\n  <Domain>\n    <Grid Name="adam" '
        'GridType="Collection">\n      <Geometry Type="ORIGIN_DXDYDZ">\n        <Time Value="+0.125000000000000E+000"/>\n'
        "      </Geometry>\n"
        + "".join(
            f"      <DataItem Format=\"HDF\">two-000000007-proc{p:06d}.h5:block_{n:09d}-proc{p:06d}-f</DataItem>\n"
            for p, n in ((0, 2), (1, 1))
        )
        + "    </Grid>\n  </Domain>\n</Xdmf>\n"
    )
    with h5py.File(HERE / "plane.h5", "w") as out:
        out["b-x"] = np.array([-1.0, 0.0, 1.0, 3.0, 6.0, 10.0])
        out["b-y"] = np.array([-1.0, 0.0, 1.0, 2.0, 3.0])
        out["b-z"] = np.array([-1.0, 0.0, 1.0, 2.0])
        out["b-rho-u"] = np.arange(60.0).reshape(3, 4, 5)


if __name__ == "__main__":
    main()
