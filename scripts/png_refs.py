#!/usr/bin/env python3
"""png_refs.py OUTDIR | --docs FILE: the reference PNG images of foresight's PNG reader test, with the pixels each should
decode to; with --docs, the picture of the documentation's recipe (a shaded relief map, 120 x 80, RGB).

Every color type and bit depth of the PNG specification (gray 1/2/4/8/16, RGB 8/16, palette 1/2/4/8 with and without
transparency, gray+alpha 8/16, RGBA 8/16), interlaced (Adam7) and not, each row filtered by one of the five filters in
turn, the data compressed stored, with fixed and with dynamic Huffman codes; plus damaged files (a bad CRC, a cut file,
a bad signature) the reader must refuse. For NAME.png it writes NAME.rgba: the pixels as gnuplot 6.0 reads them through
libgd (rows from the top, 4 bytes each, red green blue alpha): 16-bit samples by their high byte, gray levels below 8 bits
scaled by 255*v/(2**depth - 1) (integer division), alpha a as 255 - 2*(127 - a//2), opaque 255, a transparent palette or
gray entry (tRNS) by its alpha, tRNS of RGB images ignored (libgd keeps them opaque). Python's standard library only.
"""

from __future__ import annotations

import struct
import sys
import zlib
from pathlib import Path

W, H = 13, 7  # odd sizes: partial Adam7 passes, rows ending inside a byte


def chunk(kind: bytes, data: bytes) -> bytes:
    """A PNG chunk with its CRC."""
    return struct.pack(">I", len(data)) + kind + data + struct.pack(">I", zlib.crc32(kind + data) & 0xFFFFFFFF)


def pack_row(samples: list[int], depth: int) -> bytes:
    """Samples of one row packed at `depth` bits (big endian for 16)."""
    if depth == 8:
        return bytes(samples)
    if depth == 16:
        return b"".join(struct.pack(">H", s) for s in samples)
    out, acc, nbits = bytearray(), 0, 0
    for s in samples:
        acc = (acc << depth) | s
        nbits += depth
        if nbits == 8:
            out.append(acc)
            acc, nbits = 0, 0
    if nbits:
        out.append(acc << (8 - nbits))
    return bytes(out)


def paeth(a: int, b: int, c: int) -> int:
    """The Paeth predictor."""
    p = a + b - c
    pa, pb, pc = abs(p - a), abs(p - b), abs(p - c)
    if pa <= pb and pa <= pc:
        return a
    return b if pb <= pc else c


def filter_rows(rows: list[bytes], bpp: int, start: int) -> bytes:
    """Rows filtered by types 0..4 in turn (from `start`), each prefixed by its type."""
    out, prev = bytearray(), bytes(len(rows[0])) if rows else b""
    for k, row in enumerate(rows):
        ft = (start + k) % 5
        f = bytearray()
        for i, x in enumerate(row):
            a = row[i - bpp] if i >= bpp else 0
            b = prev[i]
            c = prev[i - bpp] if i >= bpp else 0
            pred = (0, a, b, (a + b) // 2, paeth(a, b, c))[ft]
            f.append((x - pred) & 0xFF)
        out.append(ft)
        out += f
        prev = row
    return bytes(out)


ADAM7 = [(0, 0, 8, 8), (4, 0, 8, 8), (0, 4, 4, 8), (2, 0, 4, 4), (0, 2, 2, 4), (1, 0, 2, 2), (0, 1, 1, 2)]


def image_data(pix: list[list[list[int]]], depth: int, channels: int, interlace: bool) -> bytes:
    """The filtered scanlines of the samples `pix[y][x][c]`, Adam7 passes when interlaced."""
    bpp = max(1, depth * channels // 8)
    if not interlace:
        rows = [pack_row([s for px in line for s in px], depth) for line in pix]
        return filter_rows(rows, bpp, 0)
    out = b""
    for n, (x0, y0, dx, dy) in enumerate(ADAM7):
        xs, ys = range(x0, W, dx), range(y0, H, dy)
        if not xs or not ys:
            continue
        rows = [pack_row([s for x in xs for s in pix[y][x]], depth) for y in ys]
        out += filter_rows(rows, bpp, n)
    return out


def compress(raw: bytes, mode: str) -> bytes:
    """zlib stream: stored, fixed or dynamic Huffman codes."""
    if mode == "stored":
        return zlib.compress(raw, 0)
    strategy = zlib.Z_FIXED if mode == "fixed" else zlib.Z_DEFAULT_STRATEGY
    c = zlib.compressobj(9, zlib.DEFLATED, 15, 9, strategy)
    return c.compress(raw) + c.flush()


def write(out: Path, name: str, ctype: int, depth: int, pix, rgba, extra: bytes = b"", interlace=False, mode="dynamic"):
    """NAME.png and NAME.rgba."""
    channels = {0: 1, 2: 3, 3: 1, 4: 2, 6: 4}[ctype]
    ihdr = struct.pack(">IIBBBBB", W, H, depth, ctype, 0, 0, 1 if interlace else 0)
    data = compress(image_data(pix, depth, channels, interlace), mode)
    # the image data split in two IDAT chunks: a reader must join them
    half = len(data) // 2
    png = b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", ihdr) + extra + chunk(b"IDAT", data[:half]) + chunk(b"IDAT", data[half:])
    png += chunk(b"IEND", b"")
    (out / f"{name}.png").write_bytes(png)
    (out / f"{name}.rgba").write_bytes(bytes(v for line in rgba for px in line for v in px))
    return png


def gd_alpha(a8: int) -> int:
    """gnuplot's alpha of an 8-bit PNG alpha read through libgd."""
    return 255 - 2 * (127 - (a8 >> 1))


def relief(path: Path) -> None:
    """A shaded relief map: hills of Gaussians, colored by height from sea blue to snow white, lit from the north west."""
    import math

    w, h = 120, 80
    hills = [(30, 25, 14, 1.0), (75, 50, 18, 0.8), (95, 20, 10, 0.6), (50, 62, 9, 0.5)]

    def z(x: float, y: float) -> float:
        return sum(a * math.exp(-((x - cx) ** 2 + (y - cy) ** 2) / (2 * r * r)) for cx, cy, r, a in hills)

    stops = [(0.0, (40, 90, 160)), (0.12, (70, 140, 190)), (0.15, (90, 150, 80)), (0.45, (170, 160, 90)),
             (0.75, (140, 110, 80)), (1.0, (245, 245, 245))]
    rows = []
    for y in range(h):
        line = []
        for x in range(w):
            v = z(x, y)
            shade = max(0.55, min(1.25, 1.0 + 6.0 * (z(x - 1, y - 1) - z(x + 1, y + 1))))
            for (a, ca), (b, cb) in zip(stops, stops[1:], strict=False):
                if v <= b or b == 1.0:
                    t = 0.0 if b == a else min(1.0, max(0.0, (v - a) / (b - a)))
                    c = [ca[k] + t * (cb[k] - ca[k]) for k in range(3)]
                    break
            line.append([max(0, min(255, int(ch * (shade if v > 0.13 else 1.0)))) for ch in c])
        rows.append(line)
    data = b"".join(b"\x00" + bytes(c for px in line for c in px) for line in rows)
    ihdr = struct.pack(">IIBBBBB", w, h, 8, 2, 0, 0, 0)
    png = b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", ihdr) + chunk(b"IDAT", zlib.compress(data, 9)) + chunk(b"IEND", b"")
    path.write_bytes(png)


def main() -> None:
    if sys.argv[1] == "--docs":
        relief(Path(sys.argv[2]))
        return
    out = Path(sys.argv[1])
    out.mkdir(parents=True, exist_ok=True)
    names = []
    for interlace in (False, True):
        tag = "i" if interlace else "n"
        modes = ["stored", "fixed", "dynamic"]
        m = 0
        for depth in (1, 2, 4, 8, 16):
            top = (1 << depth) - 1
            pix = [[[(x * 3 + y * 5 + x * y) % (top + 1)] for x in range(W)] for y in range(H)]
            if depth == 16:
                pix = [[[(x * 4111 + y * 9973 + x * y * 131) % 65536] for x in range(W)] for y in range(H)]

            def g8(v: int, depth: int = depth) -> int:
                if depth == 16:
                    return v >> 8
                if depth == 8:
                    return v
                return 255 * v // ((1 << depth) - 1)

            rgba = [[[g8(p[0])] * 3 + [255] for p in line] for line in pix]
            name = f"g{depth}{tag}"
            write(out, name, 0, depth, pix, rgba, interlace=interlace, mode=modes[m % 3])
            names.append(name)
            m += 1
        # gray with a transparent shade (tRNS): that shade's alpha 1
        pix = [[[(x * 37 + y * 11) % 256] for x in range(W)] for y in range(H)]
        rgba = [[[p[0]] * 3 + [1 if p[0] == 74 else 255] for p in line] for line in pix]
        name = f"g8t{tag}"
        write(out, name, 0, 8, pix, rgba, extra=chunk(b"tRNS", struct.pack(">H", 74)), interlace=interlace)
        names.append(name)
        for depth in (8, 16):
            mx = (1 << depth) - 1
            pix = [[[(x * 997 + y * 13) % (mx + 1), (x * 31 + y * 7919) % (mx + 1), (x * y * 17 + 5) % (mx + 1)]
                    for x in range(W)] for y in range(H)]
            hb = (lambda v: v >> 8) if depth == 16 else (lambda v: v)
            rgba = [[[hb(c) for c in p] + [255] for p in line] for line in pix]
            name = f"rgb{depth}{tag}"
            # a tRNS color libgd ignores for truecolor images
            extra = chunk(b"tRNS", struct.pack(">HHH", *pix[0][0])) if depth == 8 else b""
            write(out, name, 2, depth, pix, rgba, extra=extra, interlace=interlace, mode=modes[m % 3])
            names.append(name)
            m += 1
            pix = [[p + [(x * 23 + y * 41) % (mx + 1)] for x, p in enumerate(line)] for y, line in enumerate(pix)]
            rgba = [[[hb(c) for c in p[:3]] + [gd_alpha(hb(p[3]))] for p in line] for line in pix]
            name = f"rgba{depth}{tag}"
            write(out, name, 6, depth, pix, rgba, interlace=interlace, mode=modes[m % 3])
            names.append(name)
            m += 1
            pix = [[[(x * 401 + y * 89) % (mx + 1), (x * 7 + y * 61) % (mx + 1)] for x in range(W)] for y in range(H)]
            rgba = [[[hb(p[0])] * 3 + [gd_alpha(hb(p[1]))] for p in line] for line in pix]
            name = f"ga{depth}{tag}"
            write(out, name, 4, depth, pix, rgba, interlace=interlace, mode=modes[m % 3])
            names.append(name)
            m += 1
        for depth in (1, 2, 4, 8):
            n = min(1 << depth, 200)
            plte = [((k * 73) % 256, (k * 151 + 40) % 256, (k * 29 + 200) % 256) for k in range(n)]
            pix = [[[(x + 2 * y + x * y) % n] for x in range(W)] for y in range(H)]
            for trans in (False, True):
                extra = chunk(b"PLTE", bytes(c for e in plte for c in e))
                alphas = [255] * n
                if trans:
                    alphas = [(k * 97) % 256 for k in range(min(n, 5))]
                    alphas[0] = 0
                    extra += chunk(b"tRNS", bytes(alphas))
                    alphas = alphas + [255] * (n - len(alphas))
                rgba = [[list(plte[p[0]]) + [gd_alpha(alphas[p[0]])] for p in line] for line in pix]
                name = f"p{depth}{'t' if trans else ''}{tag}"
                write(out, name, 3, depth, pix, rgba, extra=extra, interlace=interlace, mode=modes[m % 3])
                names.append(name)
                m += 1
    # damaged files, from a good one
    good = (out / "rgb8n.png").read_bytes()
    bad = bytearray(good)
    bad[40] ^= 0xFF  # inside IHDR or the first IDAT: its CRC no longer matches
    (out / "bad_crc.png").write_bytes(bytes(bad))
    (out / "bad_cut.png").write_bytes(good[: len(good) // 2])
    (out / "bad_signature.png").write_bytes(b"\x89PNX" + good[4:])
    (out / "list.txt").write_text("\n".join(names) + "\n")
    print(f"png_refs.py: {len(names)} images and 3 damaged files in {out}")


if __name__ == "__main__":
    main()
