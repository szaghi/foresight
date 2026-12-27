#!/usr/bin/env python3
"""Phase 7 Gate G7 benchmark: 240-frame 1280x720 IRIS 3D orbit & transient batch job.

Builds `scripts/iris_3d_bench.F90` in both OpenMP and MPI+OpenMP modes, runs:
  1. 240-frame 1280x720 360-degree IRIS 3D volume orbit (OpenMP 16T vs MPI np=2 x 8T)
     and asserts 0 byte diffs across all 240 PNGs + frames.txt.
  2. 36-frame 1280x720 3D revolved supersonic transient (OpenMP 16T vs MPI np=2 x 8T)
     and asserts 0 byte diffs across all 36 PNGs + frames.txt.
  3. Encodes H.264 MP4s for size measurement and compact showcase GIFs
     (`fig-259-3d-orbit.gif`, `fig-259-3d-transient.gif`) in OUT_DIR.

Records wall time, peak RSS (KB -> MB via `/usr/bin/time -v`), and output sizes.
"""

from __future__ import annotations

import hashlib
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import time


ROOT = Path(__file__).resolve().parent.parent
DEFAULT_STL = Path.home() / "fortran/adam/iris/figures/fig-259/inputs/body.stl"
GCC_BIN = Path("/opt/gcc/bin/16.2.0/bin")
GCC_LIB = "/opt/gcc/bin/16.2.0/lib64:/opt/gcc/bin/16.2.0/lib"
OMPI_BIN = Path("/opt/openmpi/bin/5.0.11/gnu/16.2.0/bin")
OMPI_LIB = "/opt/openmpi/bin/5.0.11/gnu/16.2.0/lib"


def build_env(with_mpi: bool = False) -> dict[str, str]:
    """Construct PATH/LD_LIBRARY_PATH for gfortran 16.2 (+ OpenMPI 5.0.11)."""
    env = os.environ.copy()
    path_parts = []
    lib_parts = []
    if with_mpi and OMPI_BIN.exists():
        path_parts.append(str(OMPI_BIN))
        lib_parts.append(OMPI_LIB)
    if GCC_BIN.exists():
        path_parts.append(str(GCC_BIN))
        lib_parts.append(GCC_LIB)
    path_parts.append(env.get("PATH", ""))
    if env.get("LD_LIBRARY_PATH"):
        lib_parts.append(env["LD_LIBRARY_PATH"])
    env["PATH"] = ":".join(p for p in path_parts if p)
    env["LD_LIBRARY_PATH"] = ":".join(p for p in lib_parts if p)
    return env


def run_timed(cmd: list[str], env: dict[str, str]) -> tuple[float, float, str]:
    """Execute command under `/usr/bin/time -v`, returning (wall_s, peak_rss_mb, stdout)."""
    wrapped = ["/usr/bin/time", "-v", *cmd]
    t0 = time.perf_counter()
    proc = subprocess.run(wrapped, env=env, capture_output=True, text=True, check=False)
    wall = time.perf_counter() - t0
    if proc.returncode != 0:
        sys.stderr.write(proc.stdout + proc.stderr)
        raise RuntimeError(f"command failed ({proc.returncode}): {' '.join(cmd)}")
    m = re.search(r"Maximum resident set size \(kbytes\):\s*(\d+)", proc.stderr)
    rss_mb = int(m.group(1)) / 1024.0 if m else 0.0
    return wall, rss_mb, proc.stdout.strip()


def sha256_file(path: Path) -> str:
    """Compute SHA-256 hex digest of a file."""
    h = hashlib.sha256()
    with path.open("rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def verify_dir_parity(dir_a: Path, dir_b: Path, nframes: int) -> int:
    """Return number of differing files between two frame directories (frames + frames.txt)."""
    diffs = 0
    for k in range(1, nframes + 1):
        fa = dir_a / f"frame_{k:04d}.png"
        fb = dir_b / f"frame_{k:04d}.png"
        if not fa.exists() or not fb.exists() or sha256_file(fa) != sha256_file(fb):
            diffs += 1
    if sha256_file(dir_a / "frames.txt") != sha256_file(dir_b / "frames.txt"):
        diffs += 1
    return diffs


def encode_mp4(frame_dir: Path, out_mp4: Path, fps: int) -> float:
    """Encode frame_%04d.png to H.264 MP4 and return size in MiB."""
    subprocess.run(
        [
            "ffmpeg",
            "-y",
            "-v",
            "error",
            "-framerate",
            str(fps),
            "-i",
            str(frame_dir / "frame_%04d.png"),
            "-c:v",
            "libx264",
            "-pix_fmt",
            "yuv420p",
            "-crf",
            "26",
            str(out_mp4),
        ],
        check=True,
    )
    return out_mp4.stat().st_size / (1024.0 * 1024.0)


def encode_showcase_gif(frame_dir: Path, out_gif: Path, fps: int, stride: int, width: int) -> float:
    """Encode a compact palette-optimized showcase GIF (strided + scaled) and return size in KiB."""
    vf = (
        f"select='not(mod(n,{stride}))',setpts=N/({fps}*TB),"
        f"scale={width}:-1:flags=lanczos,"
        f"split[s0][s1];[s0]palettegen=max_colors=128:stats_mode=diff[p];"
        f"[s1][p]paletteuse=dither=bayer:bayer_scale=3"
    )
    subprocess.run(
        [
            "ffmpeg",
            "-y",
            "-v",
            "error",
            "-framerate",
            str(fps * stride),
            "-i",
            str(frame_dir / "frame_%04d.png"),
            "-vf",
            vf,
            str(out_gif),
        ],
        check=True,
    )
    return out_gif.stat().st_size / 1024.0


def main() -> int:
    """Build and run the G7 240-frame orbit & transient benchmark."""
    out_dir = Path(sys.argv[1]) if len(sys.argv) > 1 else ROOT / "docs/public/examples"
    out_dir.mkdir(parents=True, exist_ok=True)
    stl_arg = str(DEFAULT_STL) if DEFAULT_STL.exists() else ""

    env_omp = build_env(with_mpi=False)
    env_mpi = build_env(with_mpi=True)

    # 1. Build OpenMP library objects (via foresight-gnu-omp) and MPI objects (via foresight-mpi-gnu)
    subprocess.run(["fobis", "build", "--mode", "foresight-gnu-omp", "-j", "16"], cwd=ROOT, env=env_omp, check=True)
    subprocess.run(["fobis", "build", "--mode", "foresight-mpi-gnu", "-j", "16"], cwd=ROOT, env=env_mpi, check=True)

    work = Path(tempfile.mkdtemp(prefix="foresight_g7_"))
    try:
        omp_objs = [str(p) for p in (ROOT / "bin/obj").glob("*.o") if p.name != "foresight_cli.o"]
        mpi_objs = [str(p) for p in (ROOT / "bin-mpi/obj").glob("*.o") if p.name != "foresight_mpi_cli.o"]
        omp_bin = work / "iris_3d_bench_omp"
        mpi_bin = work / "iris_3d_bench_mpi"

        subprocess.run(
            [
                "gfortran",
                "-O2",
                "-fopenmp",
                f"-I{ROOT / 'bin/mod'}",
                str(ROOT / "scripts/iris_3d_bench.F90"),
                *omp_objs,
                "-o",
                str(omp_bin),
            ],
            env=env_omp,
            check=True,
        )
        subprocess.run(
            [
                "mpifort",
                "-O2",
                "-fopenmp",
                "-DFORESIGHT_USE_MPI",
                f"-I{ROOT / 'bin-mpi/mod'}",
                str(ROOT / "scripts/iris_3d_bench.F90"),
                *mpi_objs,
                "-o",
                str(mpi_bin),
            ],
            env=env_mpi,
            check=True,
        )

        # 2. 240-frame 1280x720 360-deg orbit: OpenMP 16T vs MPI np=2 x 8T
        d_orb_omp = work / "orbit_omp"
        d_orb_mpi = work / "orbit_mpi"
        e16 = {**env_omp, "OMP_NUM_THREADS": "16"}
        e2x8 = {**env_mpi, "OMP_NUM_THREADS": "8"}

        w_orb_omp, rss_orb_omp, out_orb_omp = run_timed(
            [str(omp_bin), "orbit", str(d_orb_omp), "240", "1280", "720", stl_arg], e16
        )
        print(f"OMP-16T orbit:     {out_orb_omp} | total={w_orb_omp:.2f}s peak_rss={rss_orb_omp:.1f} MiB")

        w_orb_mpi, rss_orb_mpi, out_orb_mpi = run_timed(
            ["mpirun", "--oversubscribe", "-np", "2", str(mpi_bin), "orbit", str(d_orb_mpi), "240", "1280", "720", stl_arg],
            e2x8,
        )
        print(f"MPI-2x8T orbit:    {out_orb_mpi} | total={w_orb_mpi:.2f}s peak_rss={rss_orb_mpi:.1f} MiB")

        orb_diffs = verify_dir_parity(d_orb_omp, d_orb_mpi, 240)
        if orb_diffs != 0:
            raise RuntimeError(f"orbit parity failed: {orb_diffs} differing files between OpenMP and MPI")
        print("PASS orbit parity: 240 PNGs + frames.txt byte-identical (0 diffs)")

        orb_mp4_mb = encode_mp4(d_orb_omp, work / "fig-259-3d-orbit.mp4", 24)
        orb_gif_kb = encode_showcase_gif(d_orb_omp, out_dir / "fig-259-3d-orbit.gif", fps=12, stride=5, width=480)
        print(f"orbit media:       240f 1280x720 MP4={orb_mp4_mb:.2f} MiB | docs GIF (48f 480w)={orb_gif_kb:.1f} KiB")

        # 3. 36-frame 1280x720 transient: OpenMP 16T vs MPI np=2 x 8T
        d_tr_omp = work / "trans_omp"
        d_tr_mpi = work / "trans_mpi"

        w_tr_omp, rss_tr_omp, out_tr_omp = run_timed(
            [str(omp_bin), "transient", str(d_tr_omp), "36", "1280", "720", stl_arg], e16
        )
        print(f"OMP-16T transient: {out_tr_omp} | total={w_tr_omp:.2f}s peak_rss={rss_tr_omp:.1f} MiB")

        w_tr_mpi, rss_tr_mpi, out_tr_mpi = run_timed(
            ["mpirun", "--oversubscribe", "-np", "2", str(mpi_bin), "transient", str(d_tr_mpi), "36", "1280", "720", stl_arg],
            e2x8,
        )
        print(f"MPI-2x8T transient:{out_tr_mpi} | total={w_tr_mpi:.2f}s peak_rss={rss_tr_mpi:.1f} MiB")

        tr_diffs = verify_dir_parity(d_tr_omp, d_tr_mpi, 36)
        if tr_diffs != 0:
            raise RuntimeError(f"transient parity failed: {tr_diffs} differing files between OpenMP and MPI")
        print("PASS transient parity: 36 PNGs + frames.txt byte-identical (0 diffs)")

        tr_mp4_mb = encode_mp4(d_tr_omp, work / "fig-259-3d-transient.mp4", 12)
        tr_gif_kb = encode_showcase_gif(d_tr_omp, out_dir / "fig-259-3d-transient.gif", fps=12, stride=1, width=480)
        print(f"transient media:   36f 1280x720 MP4={tr_mp4_mb:.2f} MiB | docs GIF (36f 480w)={tr_gif_kb:.1f} KiB")
    finally:
        shutil.rmtree(work, ignore_errors=True)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
