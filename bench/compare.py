#!/usr/bin/env python3
"""Time gfortran, ofort and sfort on the same Fortran benchmark programs.

Each program is compiled with gfortran and run, then run with ofort and with
sfort. The table gives the best wall-clock time of several runs (including
startup; gfortran's compile time is listed separately), each interpreter's
time relative to the others, and whether its output equals gfortran's.

Usage:
    python bench/compare.py --bench-dir c:/c/ofort/benchmarks
    python bench/compare.py --bench-dir DIR --reps 5 -k scalar
    python bench/compare.py --bench-dir DIR --ofort-args "--fast --no-specialize"

By default every xbench_*.f90 in the directory is run (as in ofort's
benchmarks); give file names or patterns with --files to choose others.
"""
import argparse
import glob
import os
import shlex
import shutil
import statistics
import subprocess
import sys
import tempfile
import time

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)


def find_sfort():
    """The release build of sfort, built by fpm if needed."""
    try:
        p = subprocess.run(["fpm", "run", "--profile", "release", "--runner", "echo"], cwd=ROOT,
                           capture_output=True, text=True, timeout=1200)
    except (OSError, subprocess.TimeoutExpired):
        p = None
    if p is not None and p.returncode == 0:
        lines = [l.strip() for l in p.stdout.splitlines() if l.strip()]
        if lines and os.path.isfile(os.path.join(ROOT, lines[-1])):
            return os.path.abspath(os.path.join(ROOT, lines[-1]))
    sys.exit("could not build sfort with 'fpm build --profile release'; pass --sfort")


def timed(cmd, cwd, reps, timeout):
    """Best time of reps runs, the output of the last, and an error or None."""
    best, out = None, b""
    for _ in range(reps):
        t0 = time.perf_counter()
        try:
            p = subprocess.run(cmd, cwd=cwd, capture_output=True, timeout=timeout)
        except subprocess.TimeoutExpired:
            return None, b"", "timeout"
        except OSError as e:
            return None, b"", str(e)
        t = time.perf_counter() - t0
        out = p.stdout.replace(b"\r\n", b"\n").strip()
        if p.returncode != 0:
            err = (p.stderr or p.stdout).decode(errors="replace").strip().splitlines()
            return None, out, "exit {}{}".format(p.returncode, ": " + err[0] if err else "")
        best = t if best is None else min(best, t)
    return best, out, None


def fmt(t):
    return "{:8.3f}".format(t) if t is not None else "       -"


def ratio(a, b):
    return a / b if a and b else None


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--bench-dir", required=True, help="directory of the benchmark programs")
    ap.add_argument("--files", nargs="*", default=["xbench_*.f90"], help="file names or patterns in it")
    ap.add_argument("-k", help="only programs whose name contains this text")
    ap.add_argument("--sfort", help="sfort executable (default: newest under build/)")
    ap.add_argument("--ofort", default="ofort", help="ofort executable (default: ofort on PATH)")
    ap.add_argument("--ofort-args", default="--fast", help='options for ofort (default: "--fast")')
    ap.add_argument("--gfortran", default="gfortran", help="gfortran command")
    ap.add_argument("--gfortran-flags", default="-O3 -march=native", help='default: "-O3 -march=native"')
    ap.add_argument("--reps", type=int, default=3, help="runs of each program; the best is kept (default 3)")
    ap.add_argument("--timeout", type=float, default=600, help="seconds allowed for one run (default 600)")
    ap.add_argument("--no-ofort", action="store_true", help="skip ofort")
    ap.add_argument("--show-output", action="store_true", help="print each program's outputs when they differ")
    args = ap.parse_args()

    sfort = os.path.abspath(args.sfort) if args.sfort else find_sfort()
    ofort = shutil.which(args.ofort) or args.ofort
    files = []
    for pat in args.files:
        files += sorted(glob.glob(os.path.join(args.bench_dir, pat)))
    files = sorted(set(files))
    if args.k:
        files = [f for f in files if args.k in os.path.basename(f)]
    if not files:
        sys.exit("no benchmark programs found in " + args.bench_dir)

    print("sfort:    " + sfort)
    if not args.no_ofort:
        print("ofort:    " + ofort + " " + args.ofort_args)
    print("gfortran: {} {}".format(args.gfortran, args.gfortran_flags))
    print("best of {} runs; times in seconds, including startup\n".format(args.reps))

    hdr = "{:34s} {:>8s} {:>8s} {:>8s} {:>8s} {:>8s} {:>8s}  {}".format(
        "program", "sfort", "ofort", "gfortran", "gf comp", "sf/of", "sf/gf", "output vs gfortran (sfort, ofort)")
    print(hdr)
    print("-" * len(hdr))
    rows = []
    work = tempfile.mkdtemp(prefix="bench_")
    try:
        for path in files:
            name = os.path.basename(path)
            shutil.copy(path, work)
            exe = os.path.join(work, name[:-4] + ".exe")
            t0 = time.perf_counter()
            p = subprocess.run([args.gfortran] + shlex.split(args.gfortran_flags) + ["-w", name, "-o", exe],
                               cwd=work, capture_output=True)
            tcomp = time.perf_counter() - t0
            if p.returncode != 0:
                tg, og, eg, tcomp = None, b"", "compile failed", None
            else:
                tg, og, eg = timed([exe], work, args.reps, args.timeout)
            if args.no_ofort:
                to, oo, eo = None, b"", "skipped"
            else:
                to, oo, eo = timed([ofort] + shlex.split(args.ofort_args) + [name], work, args.reps, args.timeout)
            ts, os_, es = timed([sfort, name], work, args.reps, args.timeout)

            def verdict(out, err):
                if err:
                    return err[:30]
                if eg:
                    return "?"
                return "same" if out == og else "differs"

            rs, rg = ratio(ts, to), ratio(ts, tg)
            print("{:34s} {} {} {} {} {:>8s} {:>8s}  {}, {}".format(
                name[:-4], fmt(ts), fmt(to), fmt(tg), fmt(tcomp),
                "{:.2f}".format(rs) if rs else "-", "{:.2f}".format(rg) if rg else "-",
                verdict(os_, es), verdict(oo, eo)), flush=True)
            rows.append((name, ts, to, tg, os_, oo, og))
    finally:
        shutil.rmtree(work, ignore_errors=True)

    print()
    for label, i, j in (("sfort/ofort", 1, 2), ("sfort/gfortran", 1, 3), ("ofort/gfortran", 2, 3)):
        rs = [r[i] / r[j] for r in rows if r[i] and r[j]]
        if rs:
            print("geometric mean {:15s} {:6.2f}  ({} programs)".format(label + ":", statistics.geometric_mean(rs),
                                                                       len(rs)))
    if args.show_output:
        for name, ts, to, tg, os_, oo, og in rows:
            if os_ != og or oo != og:
                print("\n---", name)
                print("gfortran:", og.decode(errors="replace"))
                print("sfort:   ", os_.decode(errors="replace")[:300])
                print("ofort:   ", oo.decode(errors="replace")[:300])
    print("\nNote: programs using random_number differ from run to run, and gfortran with")
    print("-march=native may use FMA; sfort matches gfortran -O0 or -ffp-contract=off.")


if __name__ == "__main__":
    main()
