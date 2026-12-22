#!/usr/bin/env python3
"""Manifests of John Burkardt's Fortran 90 codes, for compare_manifests.py.

The collection (https://people.sc.fsu.edu/~jburkardt/f_src/f_src.html)
has a directory per library, NAME/NAME.f90, and one of its tests,
NAME_test/, where each script (NAME_test.sh; some have more, as
dqed_test1.sh) compiles a test's sources and links them with the
libraries it names ($HOME/lib/LIB.o). For each such script S this writes
OUT/S_files.txt: the libraries' sources (in the reverse of the order they
are linked in, so that a library comes before those that use it), then
the test's sources. A test directory with no script but NAME_test.f90
gets that program with the library NAME. A program that calls TIMESTAMP
that none of its sources defines (it was in older versions of r8lib,
which his scripts link) gets the collection's timestamp library too.

A library that is itself a program (it has a PROGRAM statement) and has
no test program of its own gets OUT/NAME_files.txt; compare_manifests.py
runs it without arguments and with empty input, so one that needs either
only shows how it starts. Not written: a test whose script is missing,
uses a compiler or library outside the collection (-llapack, -lblas,
-fopenmp, C sources, ...), or names a library whose source is missing.
OUT/skipped.txt lists those, with the reason.

Usage:
  python tools/burkardt_manifests.py
  python tools/burkardt_manifests.py --src c:\\fortran\\public_domain\\github\\Burkardt-Fortran-90-codes --out c:\\fortran\\public_domain\\burkardt_manifests
then
  python tools/compare_manifests.py c:\\fortran\\public_domain\\burkardt_manifests --limit 20
"""

import argparse
import os
import re
import sys

DEFAULT_SRC = r"c:\fortran\public_domain\github\Burkardt-Fortran-90-codes"
DEFAULT_OUT = r"c:\fortran\public_domain\burkardt_manifests"

LIB_O = re.compile(r"(?:\$HOME|~)/lib/(\w+)\.o")  # ($HOME, or ~ as in fem2d_heat_test.sh)
COMPILE = re.compile(r"^\s*gfortran\s+-c\b(.*)$", re.MULTILINE)
# (Libraries of the system that the link may name and gfortran has.)
SYSTEM_LIBS = {"-lm", "-lc"}
OUTSIDE = re.compile(r"(?<![\w/$])-l\w+|-fopenmp|\bmpif90\b|\bgcc\b|\bg\+\+\b|\bf77\b|\bifort\b")
PROGRAM_STMT = re.compile(r"^\s*program\b", re.IGNORECASE | re.MULTILINE)
CALLS_TIMESTAMP = re.compile(r"^[^!\n]*\bcall\s+timestamp\b", re.IGNORECASE | re.MULTILINE)
DEFINES_TIMESTAMP = re.compile(r"^\s*subroutine\s+timestamp\b", re.IGNORECASE | re.MULTILINE)


def with_timestamp(paths, src):
    """paths, with the timestamp library first if they call TIMESTAMP and
    none defines it."""
    texts = [read(p) or "" for p in paths]
    lib = os.path.join(src, "timestamp", "timestamp.f90")
    if any(CALLS_TIMESTAMP.search(t) for t in texts) and not any(DEFINES_TIMESTAMP.search(t) for t in texts) \
            and os.path.isfile(lib):
        return [lib] + paths, True
    return paths, False


def read(path):
    try:
        return open(path, encoding="utf-8", errors="replace").read()
    except OSError:
        return None


def libraries(script, src):
    """The library sources script links (compile order), or a reason."""
    names = []
    for n in LIB_O.findall(script):
        if n not in names:
            names.append(n)
    paths = []
    for n in reversed(names):
        p = os.path.join(src, n, n + ".f90")
        if not os.path.isfile(p):
            return None, "library " + n + " has no source " + n + "/" + n + ".f90"
        paths.append(p)
    return paths, None


def outside(script):
    """What script needs from outside the collection, or ''."""
    words = sorted({w for w in OUTSIDE.findall(script) if w not in SYSTEM_LIBS})
    if re.search(r"\w\.(c|cpp|cc)\b", script):
        words.append("C sources")
    return ", ".join(words)


def test_sources(script, tdir):
    """The Fortran sources script compiles that are in tdir."""
    out = []
    for args in COMPILE.findall(script):
        for w in args.split():
            if w.startswith("-") or not w.lower().endswith((".f90", ".f")):
                continue
            p = os.path.join(tdir, os.path.basename(w))
            if os.path.isfile(p) and p not in out:
                out.append(p)
    return out


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--src", default=DEFAULT_SRC, help="the collection (default %(default)s)")
    ap.add_argument("--out", default=DEFAULT_OUT, help="directory of the manifests (default %(default)s)")
    args = ap.parse_args()
    src = os.path.abspath(args.src)
    if not os.path.isdir(src):
        sys.exit("no directory " + src)
    os.makedirs(args.out, exist_ok=True)
    dirs = sorted(d for d in os.listdir(src) if os.path.isdir(os.path.join(src, d)))
    written, skipped = [], []
    tested = set()
    for d in dirs:
        if not d.endswith("_test"):
            continue
        tdir = os.path.join(src, d)
        scripts = sorted(f for f in os.listdir(tdir) if f.endswith(".sh"))
        lib = d[: -len("_test")]
        if not scripts:
            prog = os.path.join(tdir, d + ".f90")
            lp = os.path.join(src, lib, lib + ".f90")
            if os.path.isfile(prog) and os.path.isfile(lp):
                tested.add(lib)
                written.append((d + "_files.txt", [lp, prog]))
            else:
                skipped.append((d, "no build script, and no " + d + ".f90 with a library " + lib))
            continue
        for sh in scripts:
            script = read(os.path.join(tdir, sh))
            name = sh[: -len(".sh")]
            tests = test_sources(script, tdir)
            if not tests:
                # (A run of the library's program: see below.)
                continue
            why = outside(script)
            if why:
                skipped.append((name, "needs " + why))
                continue
            libs, why = libraries(script, src)
            if why:
                skipped.append((name, why))
                continue
            tested.add(lib)
            written.append((name + "_files.txt", libs + tests))
    # Libraries that are programs.
    for d in dirs:
        if d.endswith("_test") or d in tested:
            continue
        p = os.path.join(src, d, d + ".f90")
        text = read(p)
        if text is None or not PROGRAM_STMT.search(text):
            continue
        script = read(os.path.join(src, d, d + ".sh")) or ""
        why = outside(script)
        if why:
            skipped.append((d, "needs " + why))
            continue
        libs, why = libraries(script, src)
        if why:
            skipped.append((d, why))
            continue
        written.append((d + "_files.txt", libs + [p]))
    added = 0
    for name, paths in written:
        paths, more = with_timestamp(paths, src)
        added += more
        open(os.path.join(args.out, name), "w", encoding="utf-8").write("\n".join(paths) + "\n")
    with open(os.path.join(args.out, "skipped.txt"), "w", encoding="utf-8") as f:
        for d, why in skipped:
            f.write(d + ": " + why + "\n")
    multi = sum(1 for _, p in written if len(p) > 2)
    print(f"{len(written)} manifests in {args.out} ({multi} of more than two sources, {added} given the "
          f"timestamp library); {len(skipped)} skipped (skipped.txt)")


if __name__ == "__main__":
    main()
