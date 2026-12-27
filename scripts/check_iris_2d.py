#!/usr/bin/env python3
"""Verify all five IRIS 2D CFD figure types (plate, split, flow, stream, panels) generated purely by foresight.

Builds `scripts/iris_2d_demo.F90` against `lib/libforesight.a`, runs it with real IRIS geometry
(`wedge-plate.loop`, `body.stl`) when present under `~/fortran/adam/iris`, and checks each rendered PNG's
header, dimensions, non-blank dynamic range, and figure-specific visual invariants.
"""
from __future__ import annotations

import os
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


def check_plate_file(path: Path, exp_w: int, exp_h: int) -> dict[str, int]:
    if not path.is_file():
        raise AssertionError(f"missing {path}")
    w, h, data = decode_png_rgba(path)
    if (w, h) != (exp_w, exp_h):
        raise AssertionError(f"{path.name}: got {w}x{h}, expected {exp_w}x{exp_h}")
    bpp = len(data) // (w * h)
    # Sample every 4th pixel for fast pure-Python statistics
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
    if span < 80:
        raise AssertionError(f"{path.name}: low dynamic range ({span})")
    return {"w": w, "h": h, "bytes": path.stat().st_size, "span": span, "chroma": chroma}


def main() -> int:
    out_dir = Path(sys.argv[1]) if len(sys.argv) > 1 else None
    tmp_ctx = tempfile.TemporaryDirectory(prefix="iris2d_") if out_dir is None else None
    target_dir = Path(tmp_ctx.name) if tmp_ctx is not None else out_dir
    assert target_dir is not None
    target_dir.mkdir(parents=True, exist_ok=True)

    lib_a = ROOT / "lib" / "libforesight.a"
    if not lib_a.is_file():
        subprocess.run(["fobis", "build", "--mode", "foresight-static-gnu", "-j", "8"], cwd=ROOT, check=True)

    exe = target_dir / "iris_2d_demo"
    fc = os.environ.get("FC", "gfortran")
    subprocess.run(
        [fc, "-O2", f"-I{ROOT / 'lib' / 'mod'}", str(ROOT / "scripts" / "iris_2d_demo.F90"), str(lib_a), "-o", str(exe)],
        cwd=ROOT,
        check=True,
    )

    iris = Path.home() / "fortran" / "adam" / "iris" / "figures"
    wedge_loop = iris / "fig-256" / "inputs" / "wedge-plate.loop"
    body_stl = iris / "fig-259" / "inputs" / "body.stl"
    cmd = [str(exe), str(target_dir)]
    if wedge_loop.is_file():
        cmd.append(str(wedge_loop))
        if body_stl.is_file():
            cmd.append(str(body_stl))
    res = subprocess.run(cmd, cwd=ROOT, check=True, text=True, capture_output=True)
    print(res.stdout.strip())

    specs = [
        ("fig-256-plate.png", 900, 520, False),
        ("fig-256-flow.png", 900, 520, True),
        ("fig-259-split.png", 900, 420, True),
        ("fig-259-stream.png", 900, 340, False),
        ("fig-259-panels.png", 960, 560, True),
    ]
    for name, ew, eh, expect_color in specs:
        st = check_plate_file(target_dir / name, ew, eh)
        if expect_color and st["chroma"] < 200:
            raise AssertionError(f"{name}: expected color palette pixels, got chroma={st['chroma']}")
        print(f"ok   {name:20s} {st['w']}x{st['h']}  {st['bytes']:7d} B  span={st['span']:3d}  chroma={st['chroma']}")

    exe.unlink(missing_ok=True)
    if tmp_ctx is not None:
        tmp_ctx.cleanup()
    print("check_iris_2d: all 5 IRIS 2D figure types passed.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
