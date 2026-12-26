#!/usr/bin/env python3
"""check_cairolatex.py [GOLDEN_DIR]: each text of foresight's LaTeX pictures where its PDF device draws it.

For each LaTeX picture golden NAME.tex with a PDF golden NAME.pdf of the same figure (lines, annotations,
histograms): every `\\put` of the picture is matched with a PDF `BT ... ET` text block of the same characters
(decoded through the embedded Type 3 font's `/ToUnicode` CMap, with math `$` and LaTeX's `\\strut{}`, `\\times` and
escapes read back), and must lie at that text's center, the PDF anchor raised by 0.35 font size (rotated with it)
from the bottom left of the Cairo canvas (`canvas_inset` included), in 0.05 bp: within 0.1 bp on both axes.
(Before a08f384 this script compared against NAME.svg; since a08f384 svg and cairolatex follow gnuplot's distinct
character cells and Cairo's 1 pt canvas inset, so NAME.pdf is the matching device.)
The counts must agree. Exits 1 on any mismatch.
"""

from __future__ import annotations

import math
import os
import re
import sys

PUT = re.compile(r"\\put\((-?\d+),(-?\d+)\)\{(\\rotatebox\{-?[\d.]+\}\{)?\\makebox\(0,0\)(?:\[([lr])\])?")
OBJ = re.compile(r"(\d+) 0 obj\n(.*?)\nendobj", re.S)
FONT_REF = re.compile(r"/(E\d+_\d+) (\d+) 0 R")
CMAP_PAIR = re.compile(r"<([0-9A-Fa-f]{2})>\s*<([0-9A-Fa-f]{4})>")
TM = re.compile(r"([-\d.]+)\s+([-\d.]+)\s+([-\d.]+)\s+([-\d.]+)\s+([-\d.]+)\s+([-\d.]+)\s+Tm")
RUN = re.compile(r"/(E\d+_\d+)\s+([-\d.]+)\s+Tf\s+\[(.*?)\]\s+TJ", re.S)
TJ_TOK = re.compile(r"<([0-9A-Fa-f]{2})>|([-\d.]+)")
NAMES = ["lines", "annotations", "histograms"]
TOLERANCE = 2  # 0.1 bp in 0.05 bp units


def tex_plain(text: str) -> str:
    """The characters of a LaTeX label as the PDF shows them."""
    text = text.replace("\\strut{}", "").replace("\\times", "\u00d7")
    text = re.sub(r"\^\{([^}]*)\}", r"\1", text)
    text = re.sub(r"\\([#$%^&_{}\\])", r"\1", text)
    return text.replace("$", "").replace("-", "\u2212")


def puts(path: str) -> list[tuple[int, int, str, str]]:
    """The `\\put`s of a LaTeX picture: x, y [0.05 bp], align ('l'|'r'|'c'), plain text."""
    out = []
    with open(path) as f:
        for line in f:
            line = line.strip()
            m = PUT.search(line)
            if m:
                # the box's text: the rest less `}%` (the put), `}` (a rotatebox) and the box's braces
                rest = line[m.end():-2]
                if m.group(3):
                    rest = rest[:-1]
                align = m.group(4) or "c"
                out.append((int(m.group(1)), int(m.group(2)), align, tex_plain(rest[1:-1])))
    return out


def pdf_texts(path: str) -> tuple[float, list[tuple[float, float, float, float, float, str]]]:
    """Canvas height [px] and each PDF text block: (tx, ty, angle [rad], size [px], advance [px], text)."""
    with open(path, "rb") as f:
        pdf = f.read().decode("latin1")
    objs = {int(m.group(1)): m.group(2) for m in OBJ.finditer(pdf)}
    font_map: dict[str, dict[int, str]] = {}
    font_widths: dict[str, tuple[int, list[float], float]] = {}
    for fm in FONT_REF.finditer(objs[3]):
        fname, fobj = fm.group(1), int(fm.group(2))
        fdict = objs[fobj]
        tu = re.search(r"/ToUnicode (\d+) 0 R", fdict)
        cmap: dict[int, str] = {}
        if tu:
            for cm in CMAP_PAIR.finditer(objs[int(tu.group(1))]):
                cmap[int(cm.group(1), 16)] = chr(int(cm.group(2), 16))
        fc = int(re.search(r"/FirstChar (\d+)", fdict).group(1))
        ws = [float(x) for x in re.search(r"/Widths \[(.*?)\]", fdict, re.S).group(1).split()]
        fmat = re.search(r"/FontMatrix \[([\d.eE+-]+)", fdict)
        scale = float(fmat.group(1)) if fmat else 0.001
        font_map[fname] = cmap
        font_widths[fname] = (fc, ws, scale)
    st = re.search(r"stream\n(.*?)\nendstream", objs[4], re.S).group(1)
    y_cm = float(re.search(r"0\.75 0 0 -0\.75 0 ([\d.]+) cm", st).group(1))
    h_canvas = y_cm / 0.75
    out = []
    for block in re.findall(r"BT\s+(.*?)\s+ET", st, re.S):
        tm = TM.search(block)
        if not tm:
            continue
        a, b_m, tx, ty = float(tm.group(1)), float(tm.group(2)), float(tm.group(5)), float(tm.group(6))
        ang = math.atan2(b_m, a)
        txt = ""
        adv = 0.0
        base_size = 12.0
        first = True
        for rm in RUN.finditer(block):
            fn, sz, arr = rm.group(1), float(rm.group(2)), rm.group(3)
            if first:
                base_size = sz
                first = False
            fc, ws, sc = font_widths[fn]
            cmap = font_map[fn]
            for hex_code, kern in TJ_TOK.findall(arr):
                if hex_code:
                    code = int(hex_code, 16)
                    txt += cmap.get(code, "?")
                    adv += ws[code - fc] * sc * sz
                else:
                    adv -= float(kern) * 0.001 * sz
        out.append((tx, ty, ang, base_size, adv, txt.replace("-", "\u2212")))
    return h_canvas, out


def expected_put(
    h_canvas: float, item: tuple[float, float, float, float, float, str], align: str
) -> tuple[float, float]:
    """Expected `\\put` coordinates [0.05 bp] of a PDF text block for alignment `align`."""
    tx, ty, ang, sz, adv, _ = item
    shift = 0.0 if align == "l" else (adv if align == "r" else 0.5 * adv)
    ax = tx + shift * math.cos(ang)
    ay = ty + shift * math.sin(ang)
    cx = ax + 0.35 * sz * math.sin(ang)
    cy = h_canvas - ay + 0.35 * sz * math.cos(ang)
    return 20.0 * 0.75 * cx, 20.0 * 0.75 * cy


def main() -> None:
    """Match, report, exit."""
    golden = sys.argv[1] if len(sys.argv) > 1 else "src/tests/goldens"
    failed = 0
    for name in NAMES:
        p = puts(os.path.join(golden, name + ".tex"))
        h_canvas, s = pdf_texts(os.path.join(golden, name + ".pdf"))
        worst, bad = 0.0, []
        if len(p) != len(s):
            bad.append(f"{len(p)} puts, {len(s)} PDF texts")
        free = list(s)
        for x, y, align, text in p:
            same = [t for t in free if t[5] == text]
            if not same:
                bad.append(f"no PDF text {text!r}")
                continue
            best = min(
                same,
                key=lambda t: max(
                    abs(expected_put(h_canvas, t, align)[0] - x),
                    abs(expected_put(h_canvas, t, align)[1] - y),
                ),
            )
            free.remove(best)
            ex, ey = expected_put(h_canvas, best, align)
            d = max(abs(ex - x), abs(ey - y))
            worst = max(worst, d)
            if d > TOLERANCE:
                bad.append(f"{text!r} at ({x},{y}), expected ({ex:.1f},{ey:.1f})")
        status = "ok  " if not bad else "FAIL"
        print(f"{status} {name}: {len(p)} texts, worst {worst / 20:.3f} bp" + ("; " + "; ".join(bad[:5]) if bad else ""))
        failed += bool(bad)
    print(f"check_cairolatex: {len(NAMES) - failed}/{len(NAMES)} pictures, every text within 0.1 bp")
    sys.exit(1 if failed else 0)


if __name__ == "__main__":
    main()
