#!/usr/bin/env python3
"""Verify G6: headless IRIS 3D volume stills and 3D Q-criterion wake purely in Fortran, with 1/8/16-thread scaling.

Builds `scripts/iris_3d_demo.F90` with OpenMP against `lib/libforesight.a`, runs it across 1, 8, and 16 OpenMP threads
using real IRIS `fig-259/inputs/body.stl` when available, verifies PNG integrity, dimensions (1280x720), dynamic range,
chroma, and 0 byte diffs across all thread counts.
"""
from __future__ import annotations

import hashlib
import os
import shutil
import struct
import subprocess
import sys
import tempfile
import zlib
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]


def decode_png_rgba(path: Path) -> tuple[int, int, bytes]:
    raw = path.read_bytes()
    if raw[:8] != b"\x89PNG\r\n\x1a\n":
        raise ValueError(f"{path}: invalid PNG signature")
    pos = 8
    width = height = bit_depth = color_type = 0
    idat = bytearray()
    while pos < len(raw):
        length, ctype = struct.unpack(">I4s", raw[pos : pos + 8])
        data = raw[pos + 8 : pos + 8 + length]
        pos += 12 + length
        if ctype == b"IHDR":
            width, height, bit_depth, color_type = struct.unpack(">IIBB", data[:10])
        elif ctype == b"IDAT":
            idat.extend(data)
        elif ctype == b"IEND":
            break
    if bit_depth != 8 or color_type not in (2, 6):
        raise ValueError(f"{path}: unexpected PNG format bit_depth={bit_depth} color_type={color_type}")
    bpp = 4 if color_type == 6 else 3
    stride = width * bpp
    buf = zlib.decompress(bytes(idat))
    out = bytearray(height * stride)
    prev = bytes(stride)
    for y in range(height):
        filt = buf[y * (stride + 1)]
        row = bytearray(buf[y * (stride + 1) + 1 : (y + 1) * (stride + 1)])
        if filt == 1:
            for i in range(bpp, stride):
                row[i] = (row[i] + row[i - bpp]) & 0xFF
        elif filt == 2:
            for i in range(stride):
                row[i] = (row[i] + prev[i]) & 0xFF
        elif filt == 3:
            for i in range(stride):
                left = row[i - bpp] if i >= bpp else 0
                row[i] = (row[i] + ((left + prev[i]) >> 1)) & 0xFF
        elif filt == 4:
            for i in range(stride):
                a = row[i - bpp] if i >= bpp else 0
                b = prev[i]
                c = prev[i - bpp] if i >= bpp else 0
                p = a + b - c
                pa, pb, pc = abs(p - a), abs(p - b), abs(p - c)
                pr = a if (pa <= pb and pa <= pc) else (b if pb <= pc else c)
                row[i] = (row[i] + pr) & 0xFF
        out[y * stride : (y + 1) * stride] = row
        prev = bytes(row)
    return width, height, bytes(out)


def check_still(path: Path, exp_w: int, exp_h: int) -> dict[str, int | str]:
    if not path.is_file():
        raise AssertionError(f"missing {path}")
    w, h, data = decode_png_rgba(path)
    if (w, h) != (exp_w, exp_h):
        raise AssertionError(f"{path.name}: got {w}x{h}, expected {exp_w}x{exp_h}")
    bpp = len(data) // (w * h)
    lums = []
    chroma = 0
    for y in range(0, h, 4):
        row_off = y * w * bpp
        for x in range(0, w, 4):
            off = row_off + x * bpp
            r, g, b = data[off], data[off + 1], data[off + 2]
            lums.append((r + g + b) // 3)
            if abs(r - b) > 16:
                chroma += 1
    span = max(lums) - min(lums)
    if span < 80 or chroma < 200:
        raise AssertionError(f"{path.name}: low dynamic range ({span}) or chroma ({chroma})")
    sha = hashlib.sha256(path.read_bytes()).hexdigest()[:16]
    return {"w": w, "h": h, "bytes": path.stat().st_size, "span": span, "chroma": chroma, "sha": sha}


def main() -> int:
    out_dir = Path(sys.argv[1]) if len(sys.argv) > 1 else None
    tmp_root = Path(tempfile.mkdtemp(prefix="iris3d_"))
    try:
        lib_a = ROOT / "lib" / "libforesight.a"
        if not lib_a.is_file():
            subprocess.run(["fobis", "build", "--mode", "foresight-static-gnu"], cwd=ROOT, check=True)

        fc = os.environ.get("FC", "gfortran")
        mod_dir = tmp_root / "mod"
        mod_dir.mkdir(parents=True, exist_ok=True)
        # Compile the 3D renderer + volume raycaster + foresight facade with OpenMP
        objs: list[str] = []
        for src in (
            "src/lib/foresight_volume_render.F90",
            "src/lib/foresight_render3d.F90",
            "src/lib/foresight_script.F90",
            "src/lib/foresight.F90",
        ):
            obj = tmp_root / (Path(src).stem + ".o")
            subprocess.run(
                [fc, "-O2", "-fopenmp", f"-I{mod_dir}", f"-I{ROOT / 'lib' / 'mod'}", f"-J{mod_dir}",
                 "-c", str(ROOT / src), "-o", str(obj)],
                cwd=ROOT,
                check=True,
            )
            objs.append(str(obj))

        exe = tmp_root / "iris_3d_demo"
        subprocess.run(
            [fc, "-O2", "-fopenmp", f"-I{mod_dir}", f"-I{ROOT / 'lib' / 'mod'}",
             str(ROOT / "scripts" / "iris_3d_demo.F90"), *objs, str(lib_a), "-o", str(exe)],
            cwd=ROOT,
            check=True,
        )

        body_stl = Path.home() / "fortran" / "adam" / "iris" / "figures" / "fig-259" / "inputs" / "body.stl"
        files = ("fig-259-3d-front.png", "fig-259-3d-rear.png", "fig-259-3d-q-wake.png")
        ref_hashes: dict[str, str] = {}

        for nthreads in (1, 8, 16):
            run_dir = tmp_root / f"t{nthreads}"
            run_dir.mkdir(parents=True, exist_ok=True)
            cmd = [str(exe), str(run_dir)]
            if body_stl.is_file():
                cmd.append(str(body_stl))
            env = os.environ.copy()
            env["OMP_NUM_THREADS"] = str(nthreads)
            res = subprocess.run(cmd, cwd=ROOT, env=env, check=True, text=True, capture_output=True)
            print(res.stdout.strip())
            for name in files:
                st = check_still(run_dir / name, 1280, 720)
                sha = str(st["sha"])
                if nthreads == 1:
                    ref_hashes[name] = sha
                    print(
                        f"ok   {name:22s} {st['w']}x{st['h']}  {st['bytes']:7d} B  "
                        f"span={st['span']:3d}  chroma={st['chroma']:5d}  sha={sha}"
                    )
                elif sha != ref_hashes[name]:
                    raise AssertionError(
                        f"{name}: byte mismatch between 1T ({ref_hashes[name]}) and {nthreads}T ({sha})"
                    )

        print("ok   bit-identical across 1, 8, and 16 OpenMP threads (0 byte diffs).")
        if out_dir is not None:
            out_dir.mkdir(parents=True, exist_ok=True)
            for name in files:
                shutil.copy2(tmp_root / "t8" / name, out_dir / name)
            print(f"wrote 3D stills to {out_dir}")
        print("check_iris_3d: all 3 headless IRIS 3D stills passed.")
        return 0
    finally:
        shutil.rmtree(tmp_root, ignore_errors=True)


if __name__ == "__main__":
    raise SystemExit(main())
