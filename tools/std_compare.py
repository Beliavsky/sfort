#!/usr/bin/env python3
"""Compare sfort's standard conformance checks with gfortran's.

For each program test (tests/programs/*.f90) and each standard, runs
"gfortran -std=X -fsyntax-only" and "sfort -std=X --check" and reports the
programs one accepts and the other rejects, with the first message of the
one that rejects. Disagreements are where sfort's checks are missing or too
strict, or where gfortran's are (check before trusting either).

Usage: python tools/std_compare.py [--sfort PATH] [--gfortran PATH]
                                   [--std f95,f2003,...] [-k TEXT] [-v]
"""
import argparse
import glob
import os
import re
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
STDS = ["f95", "f2003", "f2008", "f2018", "f2023"]


def find_sfort():
    found = glob.glob(os.path.join(ROOT, "build", "*", "app", "sfort.exe"))
    found += glob.glob(os.path.join(ROOT, "build", "*", "app", "sfort"))
    if not found:
        sys.exit("sfort not built; run fpm build")
    return max(found, key=os.path.getmtime)


def options(path):
    """The test's SFORT-OPTIONS (the preprocessor and form ones go to both)."""
    m = re.search(r"^! SFORT-OPTIONS: (.*?)\s*$", open(path, encoding="utf-8").read(), re.M)
    return m.group(1).split() if m else []


def first_error(text):
    for line in text.splitlines():
        if "rror" in line:
            return line.strip()[:160]
    lines = [l for l in text.splitlines() if l.strip()]
    return lines[0][:160] if lines else ""


def run(cmd, cwd):
    p = subprocess.run(cmd, cwd=cwd, capture_output=True, timeout=120)
    return p.returncode, (p.stdout + p.stderr).decode(errors="replace")


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--sfort", default=None)
    ap.add_argument("--gfortran", default="gfortran")
    ap.add_argument("--std", default=",".join(STDS))
    ap.add_argument("-k", default="")
    ap.add_argument("-v", action="store_true")
    args = ap.parse_args()
    sfort = args.sfort or find_sfort()
    stds = args.std.split(",")
    files = sorted(glob.glob(os.path.join(ROOT, "tests", "programs", "*.f90")))
    files = [f for f in files if args.k in os.path.basename(f)]
    agree = 0
    disagree = []
    with tempfile.TemporaryDirectory() as tmp:
        for path in files:
            name = os.path.basename(path)
            opts = options(path)
            gopts = [o for o in opts if o == "-cpp" or o[:2] in ("-D", "-U", "-I") or
                     o in ("-ffixed-form", "-ffree-form") or o.startswith("-ffixed-line-length-")]
            for std in stds:
                grc, gout = run([args.gfortran, "-std=" + std, "-fsyntax-only", "-fcoarray=single", "-J", tmp] +
                                gopts + [path], tmp)
                src, sout = run([sfort, "-std=" + std, "--check"] + opts + [name], os.path.dirname(path))
                if (grc == 0) == (src == 0):
                    agree += 1
                    continue
                who = "sfort rejects" if src != 0 else "gfortran rejects"
                why = first_error(sout if src != 0 else gout)
                disagree.append((name, std, who, why))
                if args.v:
                    print(name, std, who, why)
    for name, std, who, why in disagree:
        print("%-40s %-6s %-17s %s" % (name, std, who, why))
    print("%d agree, %d disagree" % (agree, len(disagree)))


if __name__ == "__main__":
    main()
