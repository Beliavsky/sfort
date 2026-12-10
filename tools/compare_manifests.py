#!/usr/bin/env python3
"""Compare sfort with gfortran on programs given by source file manifests.

Each manifest (a file matching --pattern, default *files.txt, in DIR) lists
the source files of one program in compilation order. For each, the program
is built with gfortran and run, then run with "sfort @manifest", and the
two are compared: standard output, exit status, and the files each run
writes.

Your directory is not written to. Each program runs in its own scratch
directory (one for the gfortran build, one for sfort), into which the data
files its sources name in string literals ('prices.dat', "x.csv", ...) are
copied. The sources are compiled from copies in the scratch directory,
each in a directory of its own with the files it INCLUDEs, so that
gfortran sees only the module files it builds: not old .mod files beside
the sources, which would hide a manifest that is out of order or lacks a
source (messages name the sources themselves). gnuplot is taken off PATH
for the runs, standard input is empty.
A difference is checked by running the gfortran executable again: a
program whose own runs differ (random seeds, times) is reported as
nondeterministic, not as an sfort problem. When only some lines of output
differ between gfortran's two runs (an elapsed time, a date), with the
same number of lines, exit status and files written, the other lines are
compared with sfort's: "pass (stable lines)" when they agree, "output
differs" (at the first stable line that does not) otherwise.
--no-mask-unstable reports such programs as nondeterministic.

Before outputs are compared, the scratch directory of each run is
replaced by <dir> and the program's own name (gfortran's prog.exe,
sfort's sources and list) by <program>, so a program that prints where it
runs or its name (from GET_COMMAND_ARGUMENT(0)) is not reported as
differing.

Random seeds are fixed by default. gfortran seeds RANDOM_NUMBER from the
operating system when a program starts, and again at each "call
random_seed()" without arguments; so "call fixseed_rnd()", a subroutine
added to the program that puts a fixed seed, is inserted before the main
program's first executable statement and replaces each such call, and
both runs draw the same numbers (sfort uses gfortran's generator). Only
the copies are changed (yours are not written to), and a program's result
says in how many places
("seeds fixed"); if gfortran cannot build the changed sources, the
sources as they are are used ("seeds not fixed"). --no-fixed-seed runs
the sources as they are. Seeds made otherwise (from SYSTEM_CLOCK, say)
are left alone.

--max-failures N stops after N programs that sfort fails on (any outcome
below from "output differs" to "sfort timeout", or a nondeterministic one
where sfort's exit status differs); the programs not run then can be run
with --resume.

--order chooses the order in which manifests are run: name (the default),
reverse (reverse alphabetical), newest (most recently modified manifest
first, to look at new programs quickly) or random (a shuffle, so --limit N
gives a sample of the whole directory; the seed is in the summary, and
--seed repeats a shuffle). --limit N takes the first N in that order of
the manifests not done before (with --resume).

Results go to OUT.jsonl (a line per manifest, written as each finishes) and
OUT.txt (a summary by outcome, with details). --resume OUT.jsonl skips the
manifests done in an earlier run and adds to that file.

Each result has a digest of what was compared: the manifest, its sources,
the data files copied for it, and the options that change what a pass
means (--gfortran-flags, --no-fixed-seed, --no-mask-unstable).
--skip-passed FILE.jsonl (which may be given more than once) skips the
manifests that passed in those results with the same digest, so a
program changed since is run again. sfort itself is not in the digest: a
program that passed may fail with a newer sfort, which a run without
--skip-passed shows.

Usage:
  python tools/compare_manifests.py c:\\fortran\\2015
  python tools/compare_manifests.py c:\\fortran\\2015 -k abc --jobs 4
  python tools/compare_manifests.py c:\\fortran\\2015 --max-failures 20
  python tools/compare_manifests.py c:\\fortran\\2015 --order newest --limit 20
  python tools/compare_manifests.py c:\\fortran\\2015 --order random --limit 50 --seed 7
  python tools/compare_manifests.py c:\\fortran\\2015 --resume results_manifests_20261208_1830.jsonl

Outcomes:
  pass                  same output, exit status and files written
  pass (stable lines)   the same on the lines that gfortran's two runs agree on
  output differs        standard output differs (the first differing line)
  files differ          the files written differ
  exit status differs   same output, different exit status
  sfort rejects         sfort reports an error in the source (exit 1)
  sfort run-time error  sfort stops with an error (exit 2) where gfortran does not
  sfort timeout         sfort runs longer than --sfort-timeout
  nondeterministic      two gfortran runs differ
  gfortran build fails  gfortran cannot build it (sfort's result noted)
  gfortran timeout      the gfortran executable runs longer than --timeout
  gfortran crashes      the gfortran executable stops on a signal (a segmentation
                        fault, say); sfort's result is noted
  skipped               not a manifest (an entry that is not an existing Fortran source)
"""
import argparse
import concurrent.futures
import glob
import hashlib
import json
import os
import random
import re
import shutil
import subprocess
import sys
import tempfile
import threading
import time

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
FORTRAN_SUFFIXES = (".f90", ".f", ".for", ".f95", ".f03", ".f08", ".f18", ".ftn", ".fpp", ".F90", ".F")
BUILD_PRODUCTS = (".exe", ".o", ".obj", ".mod", ".smod", ".a", ".lib")
LITERAL = re.compile(r"""['"]([A-Za-z0-9_.\-]+\.[A-Za-z0-9]{1,6})['"]""")
# "call random_seed()" or "call random_seed" with nothing after it but a
# comment or the end of the statement (not in a comment line).
RANDOM_SEED_CALL = re.compile(r"\bcall(\s+)random_seed(\s*\(\s*\))?(?=\s*(?:!|;|$))", re.IGNORECASE | re.MULTILINE)
# (Of the length of "random_seed", so fixed-form lines keep their columns.)
FIXED_SEED_NAME = "fixseed_rnd"
FIXED_SEED_SOURCE = """! Added by tools/compare_manifests.py: a fixed seed in place of the
! operating system's, for RANDOM_SEED called without arguments.
subroutine fixseed_rnd()
   implicit none
   integer :: n, i
   integer, allocatable :: seed(:)
   call random_seed(size=n)
   allocate (seed(n))
   seed = [(1234567 + 7919*i, i = 1, n)]
   call random_seed(put=seed)
end subroutine fixseed_rnd
"""
OUTCOMES = ["pass", "pass (stable lines)", "output differs", "files differ", "exit status differs", "sfort rejects",
            "sfort run-time error", "sfort timeout", "nondeterministic", "gfortran build fails",
            "gfortran timeout", "gfortran crashes", "skipped"]


def find_sfort():
    found = glob.glob(os.path.join(ROOT, "build", "*", "app", "sfort.exe"))
    found += glob.glob(os.path.join(ROOT, "build", "*", "app", "sfort"))
    if not found:
        sys.exit("sfort not built; run fpm build, or give --sfort")
    return max(found, key=os.path.getmtime)


def run_env():
    """The environment for the runs: without gnuplot on PATH."""
    env = dict(os.environ)
    parts = env.get("PATH", "").split(os.pathsep)
    env["PATH"] = os.pathsep.join(p for p in parts if "gnuplot" not in p.lower())
    return env


def run(cmd, cwd, timeout, env):
    """(exit status or None on timeout, stdout, stderr, seconds)."""
    t0 = time.time()
    try:
        p = subprocess.run(cmd, cwd=cwd, env=env, stdin=subprocess.DEVNULL, capture_output=True, timeout=timeout)
        rc = p.returncode
        out, err = p.stdout, p.stderr
    except subprocess.TimeoutExpired as e:
        rc = None
        out, err = e.stdout or b"", e.stderr or b""
    except OSError as e:
        rc, out, err = -1, b"", str(e).encode()
    return (rc, out.replace(b"\r\n", b"\n"), err.replace(b"\r\n", b"\n").decode(errors="replace"),
            time.time() - t0)


def sources_of(manifest, directory):
    """The manifest's sources (absolute), or None if it is not a manifest."""
    try:
        tokens = open(manifest, encoding="utf-8", errors="replace").read().split()
    except OSError:
        return None
    tokens = [t for t in tokens if not t.startswith(("#", "!"))]
    if not tokens:
        return None
    paths = []
    for t in tokens:
        if not t.endswith(FORTRAN_SUFFIXES) and not t.lower().endswith(FORTRAN_SUFFIXES):
            return None
        p = t if os.path.isabs(t) else os.path.join(directory, t)
        if not os.path.isfile(p):
            return None
        paths.append(os.path.abspath(p))
    return paths


def fixed_form(path):
    return path.lower().endswith((".f", ".for", ".ftn")) or path.endswith(".F")


PROGRAM_STMT = re.compile(r"^\s*program\s+\w+\s*(!.*)?$", re.IGNORECASE)
# Statements of a specification part (after "program"): skipped to find
# the first executable statement.
SPEC_START = re.compile(r"^(use\b|implicit\b|import\b|integer\b|real\b|double\s*precision\b|double\s*complex\b|"
                        r"complex\b|logical\b|character\b|type\s*\(|class\s*\(|procedure\b|parameter\b|"
                        r"dimension\b|allocatable\b|pointer\b|target\b|save\b|external\b|intrinsic\b|namelist\b|"
                        r"common\b|equivalence\b|include\b|data\b|contiguous\b|volatile\b|asynchronous\b|"
                        r"protected\b|value\b|optional\b|intent\b|bind\b|format\b|#|enumerator\b)", re.IGNORECASE)
# The start of a block of the specification part, and its end.
SPEC_BLOCK = [(re.compile(r"^(abstract\s+)?interface\b", re.IGNORECASE), re.compile(r"^end\s*interface\b", re.I)),
              (re.compile(r"^type\b(?!\s*\()(?!\s+is\b)", re.IGNORECASE), re.compile(r"^end\s*type\b", re.I)),
              (re.compile(r"^enum\b", re.IGNORECASE), re.compile(r"^end\s*enum\b", re.I))]


def program_start(lines, fixed):
    """The index of the line before which the main program's first
    executable statement (or its CONTAINS or END) comes, or None."""
    start = None
    for j, line in enumerate(lines):
        if fixed and line[:1] in ("c", "C", "*", "!"):
            continue
        if PROGRAM_STMT.match(line):
            start = j + 1
            break
    if start is None:
        return None
    end_block = None
    continued = False
    for j in range(start, len(lines)):
        line = lines[j]
        if fixed:
            if line[:1] in ("c", "C", "*", "!"):
                continue
            if len(line) > 5 and line[5] not in (" ", "0", "\t"):
                continue
            st = line[6:].strip() if len(line) > 6 else ""
        else:
            st = line.strip()
        if not st or st.startswith("!"):
            continue
        code = st.split("!")[0].rstrip()
        was_continued = continued
        continued = not fixed and code.endswith("&")
        if was_continued:
            continue
        if end_block is not None:
            if end_block.match(st):
                end_block = None
            continue
        if SPEC_START.match(st):
            continue
        for begin, end in SPEC_BLOCK:
            if begin.match(st):
                end_block = end
                break
        if end_block is not None:
            continue
        return j
    return None


# INCLUDE 'file' or #include "file" (or <file>).
INCLUDE_LINE = re.compile(r"""^\s*(?:include\s*['"]([^'"]+)['"]|#\s*include\s*["<]([^">]+)[">])""", re.IGNORECASE)


def copy_includes(src, text, d, seen):
    """Copy the files that src (with text) includes, found beside it, into
    directory d (at the same relative paths), and the files they include."""
    for line in text.split("\n"):
        m = INCLUDE_LINE.match(line)
        if not m:
            continue
        name = m.group(1) or m.group(2)
        p = os.path.join(os.path.dirname(src), name)
        if not os.path.isfile(p) or os.path.abspath(p).lower() in seen:
            continue
        seen.add(os.path.abspath(p).lower())
        dst = os.path.join(d, name)
        os.makedirs(os.path.dirname(dst) or d, exist_ok=True)
        shutil.copy2(p, dst)
        try:
            inner = open(p, encoding="utf-8", errors="replace").read()
        except OSError:
            continue
        copy_includes(p, inner, os.path.dirname(dst), seen)


def fix_seed_lines(lines, fixed):
    """Insert a call of fixseed_rnd at the start of the main program
    (gfortran seeds from the operating system when a program starts) and
    put it in place of each RANDOM_SEED() call without arguments: the
    number of places changed."""
    n = 0
    j = program_start(lines, fixed)
    if j is not None:
        if fixed:
            lines.insert(j, "      call " + FIXED_SEED_NAME + "()")
        else:
            indent = lines[j][:len(lines[j]) - len(lines[j].lstrip())]
            lines.insert(j, indent + "call " + FIXED_SEED_NAME + "() ! (added by compare_manifests.py)")
        n += 1
    for j, line in enumerate(lines):
        st = line.lstrip()
        if not st or st.startswith("!") or (fixed and line[:1] in ("c", "C", "*")):
            continue
        # (Not after a "!" that begins a comment; strings with "!" are rare here.)
        code, bang, comment = line.partition("!")
        new, k = RANDOM_SEED_CALL.subn(lambda m: "call" + m.group(1) + FIXED_SEED_NAME + (m.group(2) or ""), code)
        if k:
            lines[j] = new + bang + comment
            n += k
    return n


def stage_sources(sources, work, fix_seeds):
    """Copies of the sources in work/src, each in a directory of its own
    with the files it includes, so that gfortran sees no module files but
    those it builds (not old .mod files beside the sources); with
    fix_seeds, random seeds fixed in them (and the subroutine's source
    added): (copies, places changed)."""
    out, total = [], 0
    seen = set()
    for i, src in enumerate(sources):
        d = os.path.join(work, "src", str(i))
        os.makedirs(d, exist_ok=True)
        dst = os.path.join(d, os.path.basename(src))
        try:
            text = open(src, encoding="utf-8", errors="surrogateescape", newline="").read()
        except OSError:
            out.append(src)
            continue
        if fix_seeds:
            # (Line ends kept: "\r" stays at the end of each line.)
            lines = text.split("\n")
            n = fix_seed_lines(lines, fixed_form(src))
            if n:
                cr = "\r" if text.count("\r\n") > text.count("\n") // 2 else ""
                for j in range(len(lines)):
                    if cr and lines[j] and not lines[j].endswith("\r") and j < len(lines) - 1:
                        lines[j] += cr
                text = "\n".join(lines)
                total += n
        with open(dst, "w", encoding="utf-8", errors="surrogateescape", newline="") as f:
            f.write(text)
        copy_includes(src, text, d, seen)
        out.append(dst)
    if total:
        p = os.path.join(work, "src", FIXED_SEED_NAME + ".f90")
        open(p, "w", encoding="utf-8").write(FIXED_SEED_SOURCE)
        out.append(p)
    return out, total


def data_files(sources, directory, max_mb):
    """Files of directory named in string literals of the sources (not
    sources), up to max_mb in all: (names, names left out as too big)."""
    names, big, total = [], [], 0
    seen = set()
    for s in sources:
        try:
            text = open(s, encoding="utf-8", errors="replace").read()
        except OSError:
            continue
        for m in LITERAL.finditer(text):
            n = m.group(1)
            # (Sources too: a program may read one as data.)
            if n.lower() in seen or n.lower().endswith(BUILD_PRODUCTS):
                continue
            seen.add(n.lower())
            p = os.path.join(directory, n)
            if not os.path.isfile(p):
                continue
            size = os.path.getsize(p)
            if total + size > max_mb * 2**20:
                big.append(n)
                continue
            total += size
            names.append(n)
    return names, big


def digest(path):
    h = hashlib.sha1()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def snapshot(d):
    out = {}
    for root, _, files in os.walk(d):
        for f in files:
            p = os.path.join(root, f)
            rel = os.path.relpath(p, d)
            if rel.lower().endswith(BUILD_PRODUCTS) or rel == "prog.exe":
                continue
            try:
                out[rel] = digest(p)
            except OSError:
                pass
    return out


def written(d, before):
    """Files of d new or changed since snapshot before: {name: digest}."""
    now = snapshot(d)
    return {k: v for k, v in now.items() if before.get(k) != v}


def normalized(out, directory, programs):
    """out with the names of the program (programs) replaced by <program>
    and directory by <dir>, as written with either slash."""
    for p in sorted(programs, key=len, reverse=True):
        for q in {p, p.replace("\\", "/"), p.replace("/", "\\")}:
            out = out.replace(q.encode(errors="replace"), b"<program>")
    for q in {directory, directory.replace("\\", "/")}:
        out = out.replace(q.encode(errors="replace"), b"<dir>")
    return out


def unstable_lines(a, b):
    """The numbers (0-based) of the lines of output a that differ from those
    of output b of another run, or None when they do not line up (different
    numbers of lines)."""
    la, lb = a.split(b"\n"), b.split(b"\n")
    if len(la) != len(lb):
        return None
    return {i for i in range(len(la)) if la[i] != lb[i]}


def first_difference(a, b, skip=()):
    la, lb = a.decode(errors="replace").split("\n"), b.decode(errors="replace").split("\n")
    for i in range(max(len(la), len(lb))):
        if i in skip:
            continue
        x = la[i] if i < len(la) else "<end of output>"
        y = lb[i] if i < len(lb) else "<end of output>"
        if x != y:
            return i + 1, x[:200], y[:200]
    return 0, "", ""


def first_error(err):
    for line in err.splitlines():
        if "rror" in line:
            return line.strip()[:300]
    lines = [l for l in err.splitlines() if l.strip()]
    return lines[0].strip()[:300] if lines else ""


def manifest_digest(manifest, sources, args):
    """A digest of what is compared for manifest: its text, its sources and
    data files (names and contents), and the options that change the
    comparison."""
    h = hashlib.sha1()
    opts = "%s|%s|%s" % (args.gfortran_flags, args.fixed_seed, args.mask_unstable)
    if args.sfort_flags:
        opts += "|" + args.sfort_flags
    h.update(opts.encode())
    names = [manifest] + sources + [os.path.join(args.dir, n) for n in data_files(sources, args.dir, args.max_copy_mb)[0]]
    for p in names:
        h.update(os.path.basename(p).lower().encode() + b"\0")
        try:
            h.update(digest(p).encode())
        except OSError:
            h.update(b"missing")
    return h.hexdigest()[:16]


def originals(text, copies, sources):
    """text (messages) with the paths of the copies of the sources replaced
    by the sources' own."""
    for c, o in zip(copies, sources):
        for q in {c, c.replace("\\", "/")}:
            text = text.replace(q, o)
    return text


def compare(manifest, args, env, work_root):
    name = os.path.basename(manifest)
    r = {"manifest": name}
    sources = sources_of(manifest, args.dir)
    if sources is None:
        r["outcome"] = "skipped"
        return r
    r["files"] = len(sources)
    r["digest"] = manifest_digest(manifest, sources, args)
    work = tempfile.mkdtemp(prefix=os.path.splitext(name)[0] + "_", dir=work_root)
    gdir, sdir = os.path.join(work, "g"), os.path.join(work, "s")
    os.makedirs(gdir)
    os.makedirs(sdir)
    try:
        data, big = data_files(sources, args.dir, args.max_copy_mb)
        for n in data:
            shutil.copy2(os.path.join(args.dir, n), os.path.join(gdir, n))
            shutil.copy2(os.path.join(args.dir, n), os.path.join(sdir, n))
        if big:
            r["not copied (too big)"] = big
        # (Copies of the sources, so that old .mod files beside them are not
        # seen; with random seeds fixed.)
        build, nfixed = stage_sources(sources, work, args.fixed_seed)
        if nfixed:
            r["seeds fixed"] = nfixed
        sfort_list = os.path.join(work, "manifest.txt")
        open(sfort_list, "w", encoding="utf-8").write("\n".join(build) + "\n")
        # gfortran: build, run
        gcmd = [args.gfortran] + args.gfortran_flags.split() + build + ["-o", "prog.exe"]
        rc, out, err, secs = run(gcmd, gdir, args.compile_timeout, env)
        if rc != 0 and nfixed:
            # (The changed sources do not build: the sources as they are.)
            del r["seeds fixed"]
            r["seeds not fixed"] = "gfortran cannot build the changed sources: " + \
                first_error(originals(err, build, sources))
            build, _ = stage_sources(sources, work, False)
            open(sfort_list, "w", encoding="utf-8").write("\n".join(build) + "\n")
            gcmd = [args.gfortran] + args.gfortran_flags.split() + build + ["-o", "prog.exe"]
            rc, out, err, secs = run(gcmd, gdir, args.compile_timeout, env)
        err = originals(err, build, sources)
        r["gfortran build s"] = round(secs, 2)
        g_built = rc == 0
        if not g_built:
            r["gfortran error"] = first_error(err) if rc is not None else "timed out"
        before_g = snapshot(gdir)
        if g_built:
            g_rc, g_out, g_err, secs = run([os.path.join(gdir, "prog.exe")], gdir, args.timeout, env)
            g_out = normalized(g_out, gdir, [os.path.join(gdir, "prog.exe"), "prog.exe"])
            r["gfortran run s"] = round(secs, 2)
            if g_rc is None:
                r["outcome"] = "gfortran timeout"
                return r
            g_files = written(gdir, before_g)
        # sfort
        before_s = snapshot(sdir)
        s_rc, s_out, s_err, secs = run([args.sfort] + args.sfort_flags.split() + ["@" + sfort_list], sdir,
                                       args.sfort_timeout, env)
        s_out = normalized(s_out, sdir, build + [sfort_list, manifest])
        s_err = originals(s_err, build, sources)
        r["sfort s"] = round(secs, 2)
        if not g_built:
            r["outcome"] = "gfortran build fails"
            r["sfort"] = ("timed out" if s_rc is None else "exit %d" % s_rc) + \
                ((": " + first_error(s_err)) if s_rc else "")
            return r
        if s_rc is None:
            r["outcome"] = "sfort timeout"
            return r
        s_files = written(sdir, before_s)
        r["gfortran exit"], r["sfort exit"] = g_rc, s_rc
        same_out = g_out == s_out
        same_files = g_files == s_files
        if "Program received signal" in g_err and not (same_out and g_rc == s_rc):
            # (Undefined behavior, which sfort may report as an error.)
            r["outcome"] = "gfortran crashes"
            r["gfortran signal"] = first_error(g_err) or g_err.strip().splitlines()[0][:200]
            r["sfort"] = "exit %d" % s_rc + ((": " + first_error(s_err)) if s_rc else "")
            return r
        if same_out and same_files and g_rc == s_rc:
            r["outcome"] = "pass"
            return r
        if s_rc == 1 and g_rc != 1 and not s_out:
            r["outcome"] = "sfort rejects"
            r["message"] = first_error(s_err)
            return r
        # (Is gfortran's own output stable?)
        shutil.rmtree(gdir, ignore_errors=True)
        os.makedirs(gdir)
        for n in data:
            shutil.copy2(os.path.join(args.dir, n), os.path.join(gdir, n))
        rc, out, err, secs = run(gcmd, gdir, args.compile_timeout, env)
        if rc == 0:
            before_g2 = snapshot(gdir)
            g2_rc, g2_out, _, _ = run([os.path.join(gdir, "prog.exe")], gdir, args.timeout, env)
            g2_out = normalized(g2_out, gdir, [os.path.join(gdir, "prog.exe"), "prog.exe"])
            g2_files = written(gdir, before_g2)
            skip = None
            if args.mask_unstable and g2_out != g_out and g2_rc == g_rc and g2_files == g_files:
                skip = unstable_lines(g_out, g2_out)
                # (sfort's output must line up with gfortran's too.)
                if skip is not None and s_out.count(b"\n") != g_out.count(b"\n"):
                    skip = None
            if skip is not None:
                # Only some lines are unstable: the others are compared.
                r["unstable lines"] = len(skip)
                if not first_difference(g_out, s_out, skip)[0] and same_files and g_rc == s_rc:
                    r["outcome"] = "pass (stable lines)"
                    return r
                if s_rc == 2 and g_rc != 2:
                    r["outcome"] = "sfort run-time error"
                    r["message"] = first_error(s_err)
                    return r
                line, g, s = first_difference(g_out, s_out, skip)
                if line:
                    r["outcome"] = "output differs"
                    r["first difference"] = {"line": line, "gfortran": g, "sfort": s}
                    if s_err.strip():
                        r["sfort stderr"] = first_error(s_err)
                    return r
                same_out = True
            elif g2_out != g_out or g2_rc != g_rc or g2_files != g_files:
                # (Outputs cannot be compared; whether sfort ran as gfortran
                # did, and the lines of output of each, can.)
                r["outcome"] = "nondeterministic"
                r["sfort exit same"] = s_rc == g_rc
                r["output lines"] = {"gfortran": g_out.count(b"\n"), "sfort": s_out.count(b"\n")}
                if s_rc != g_rc:
                    r["message"] = first_error(s_err)
                return r
        if s_rc == 2 and g_rc != 2:
            r["outcome"] = "sfort run-time error"
            r["message"] = first_error(s_err)
            line, g, s = first_difference(g_out, s_out)
            if line:
                r["first difference"] = {"line": line, "gfortran": g, "sfort": s}
            return r
        if not same_out:
            r["outcome"] = "output differs"
            line, g, s = first_difference(g_out, s_out)
            r["first difference"] = {"line": line, "gfortran": g, "sfort": s}
            if s_err.strip():
                r["sfort stderr"] = first_error(s_err)
            return r
        if not same_files:
            r["outcome"] = "files differ"
            r["differing files"] = sorted(k for k in set(g_files) | set(s_files) if g_files.get(k) != s_files.get(k))[:20]
            return r
        r["outcome"] = "exit status differs"
        r["message"] = first_error(s_err)
        return r
    except Exception as e:  # (a problem of this script: reported, the run goes on)
        r["outcome"] = "skipped"
        r["script error"] = repr(e)
        return r
    finally:
        if args.keep and r.get("outcome") not in ("pass", "skipped"):
            r["work directory"] = work
        else:
            shutil.rmtree(work, ignore_errors=True)


class Progress:
    """A one-line progress bar on stderr: done/total, bar, counts, ETA."""

    def __init__(self, total):
        self.total, self.done, self.t0 = total, 0, time.time()
        self.counts = {}
        self.last = ""
        self.lock = threading.Lock()
        self.tty = sys.stderr.isatty()

    def step(self, outcome, name):
        with self.lock:
            self.done += 1
            self.counts[outcome] = self.counts.get(outcome, 0) + 1
            self.last = name
            self.draw()

    def draw(self):
        width = 30
        frac = self.done / self.total if self.total else 1
        bar = "#" * int(width * frac) + "-" * (width - int(width * frac))
        el = time.time() - self.t0
        eta = el / self.done * (self.total - self.done) if self.done else 0
        short = {"pass": "pass", "pass (stable lines)": "pass~", "output differs": "out", "files differ": "files", "exit status differs": "exit",
                 "sfort rejects": "rej", "sfort run-time error": "rt", "sfort timeout": "tmo",
                 "nondeterministic": "nondet", "gfortran build fails": "gfail", "gfortran timeout": "gtmo",
                 "gfortran crashes": "gcrash", "skipped": "skip"}
        counts = " ".join("%s:%d" % (short[k], self.counts[k]) for k in OUTCOMES if k in self.counts)
        line = "[%s] %d/%d %s | %s elapsed, ETA %s | %s" % (bar, self.done, self.total, counts, hms(el), hms(eta),
                                                               self.last)
        if self.tty:
            cols = shutil.get_terminal_size((120, 20)).columns
            sys.stderr.write("\r" + line[:cols - 1].ljust(cols - 1))
        elif self.done % 25 == 0 or self.done == self.total:
            sys.stderr.write(line + "\n")
        sys.stderr.flush()


def hms(s):
    s = int(s)
    return "%d:%02d:%02d" % (s // 3600, s % 3600 // 60, s % 60)


SFORT_FAILURES = ("output differs", "files differ", "exit status differs", "sfort rejects", "sfort run-time error",
                  "sfort timeout")


def sfort_failed(r):
    if r["outcome"] in SFORT_FAILURES:
        return True
    return r["outcome"] == "nondeterministic" and r.get("sfort exit same") is False


def summary(results, args, started, ended, stopped=""):
    by = {}
    for r in results:
        by.setdefault(r["outcome"], []).append(r)
    lines = ["sfort compared with gfortran on manifests in %s" % args.dir,
             "sfort: %s %s" % (args.sfort, args.sfort_flags),
             "gfortran: %s %s" % (args.gfortran, args.gfortran_flags),
             "started %s, ended %s" % (started, ended),
             "order: %s" % args.order + (" (--seed %d)" % args.seed if args.order == "random" else "") +
             (", first %d" % args.limit if args.limit else "")]
    if args.skip_passed:
        lines.append("skipped %d manifests that passed before, unchanged (--skip-passed %s)" %
                     (args.nskipped_passed, " ".join(args.skip_passed)))
    if args.fixed_seed:
        fixed = [r for r in results if r.get("seeds fixed")]
        unfixed = [r for r in results if r.get("seeds not fixed")]
        lines.append("random seeds fixed (at the start of the main program and for RANDOM_SEED() without "
                     "arguments) in %d programs, %d places%s; --no-fixed-seed to run the sources as they are" %
                     (len(fixed), sum(r["seeds fixed"] for r in fixed),
                      "; not in %d whose changed sources gfortran cannot build" % len(unfixed) if unfixed else ""))
    else:
        lines.append("random seeds as in the sources (--no-fixed-seed)")
    lines.append("")
    if stopped:
        lines += [stopped, ""]
    real = [r for r in results if r["outcome"] not in ("skipped", "gfortran build fails", "gfortran timeout",
                                                         "gfortran crashes", "nondeterministic")]
    npass = len(by.get("pass", [])) + len(by.get("pass (stable lines)", []))
    lines.append("%d manifests; %d comparable (gfortran builds and runs them, deterministically): %d pass (%.1f%%)" %
                 (len(results), len(real), npass, 100.0 * npass / len(real) if real else 0))
    lines.append("")
    for k in OUTCOMES:
        if k in by:
            lines.append("  %-22s %5d" % (k, len(by[k])))
    # The commonest messages, which point to the features most worth doing.
    for k in ("sfort rejects", "sfort run-time error"):
        if k not in by:
            continue
        msgs = {}
        for r in by[k]:
            m = re.sub(r"^.*?:\d+:\d+: ", "", r.get("message", ""))
            m = re.sub(r'"[^"]*"', '"..."', m)
            msgs.setdefault(m, []).append(r["manifest"])
        lines += ["", "%s, by message (commonest first):" % k]
        for m, ms in sorted(msgs.items(), key=lambda x: -len(x[1]))[:40]:
            lines.append("  %4d  %s   (e.g. %s)" % (len(ms), m, ", ".join(ms[:3])))
    for k in OUTCOMES:
        if k in ("pass", "skipped") or k not in by:
            continue
        lines += ["", "== %s" % k]
        for r in sorted(by[k], key=lambda r: r["manifest"]):
            extra = {x: y for x, y in r.items() if x not in ("manifest", "outcome", "digest")}
            lines.append("  %s  %s" % (r["manifest"], json.dumps(extra)))
    return "\n".join(lines) + "\n"


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("dir", help="directory of the manifests and sources")
    ap.add_argument("--pattern", default="*files.txt", help="manifest file names (default *files.txt)")
    ap.add_argument("-k", default="", help="only manifests whose name contains this text")
    ap.add_argument("--limit", type=int, default=0, help="only the first N manifests (in --order, of those not done)")
    ap.add_argument("--order", choices=["name", "reverse", "newest", "random"], default="name",
                    help="order of the manifests: name (default), reverse, newest (modified most recently first), "
                         "random")
    ap.add_argument("--seed", type=int, default=None, help="seed of --order random (default: chosen and reported)")
    ap.add_argument("--jobs", type=int, default=4, help="programs compared at once (default 4)")
    ap.add_argument("--timeout", type=float, default=60, help="seconds for a gfortran executable (default 60)")
    ap.add_argument("--sfort-timeout", type=float, default=300, help="seconds for sfort (default 300)")
    ap.add_argument("--compile-timeout", type=float, default=300, help="seconds for a gfortran build (default 300)")
    ap.add_argument("--sfort", default=None, help="sfort executable (default: newest under build/)")
    ap.add_argument("--sfort-flags", default="", help='options for sfort, e.g. "-fwrapv"')
    ap.add_argument("--gfortran", default="gfortran")
    ap.add_argument("--gfortran-flags", default="", help='options for gfortran, e.g. "-O2"')
    ap.add_argument("--max-copy-mb", type=float, default=200, help="data copied per run, at most (default 200 MB)")
    ap.add_argument("--out", default=None, help="results prefix (default results_manifests_DATE_TIME)")
    ap.add_argument("--resume", default=None, help="a .jsonl of an earlier run: skip its manifests, add to it")
    ap.add_argument("--max-failures", type=int, default=0,
                    help="stop after N programs that sfort fails on (default: no limit)")
    ap.add_argument("--no-fixed-seed", dest="fixed_seed", action="store_false",
                    help="run the sources as they are, without replacing RANDOM_SEED() calls by a fixed seed")
    ap.add_argument("--no-mask-unstable", dest="mask_unstable", action="store_false",
                    help="report programs whose gfortran runs differ in some lines as nondeterministic, without "
                         "comparing the other lines")
    ap.add_argument("--skip-passed", action="append", default=[], metavar="FILE.jsonl",
                    help="skip the manifests that passed in these earlier results and have not changed since "
                         "(may be given more than once)")
    ap.add_argument("--keep", action="store_true", help="keep the scratch directories of programs that do not pass")
    args = ap.parse_args()
    args.dir = os.path.abspath(args.dir)
    args.sfort = os.path.abspath(args.sfort or find_sfort())
    manifests = sorted(glob.glob(os.path.join(args.dir, args.pattern)))
    manifests = [m for m in manifests if args.k in os.path.basename(m)]
    if args.order == "reverse":
        manifests.reverse()
    elif args.order == "newest":
        manifests.sort(key=lambda m: (-os.path.getmtime(m), m))
    elif args.order == "random":
        if args.seed is None:
            args.seed = random.SystemRandom().randrange(1, 10**6)
        random.Random(args.seed).shuffle(manifests)
    results = []
    if args.resume:
        jsonl = args.resume
        with open(jsonl, encoding="utf-8") as f:
            results = [json.loads(l) for l in f if l.strip()]
        done = {r["manifest"] for r in results}
        manifests = [m for m in manifests if os.path.basename(m) not in done]
        prefix = jsonl[:-6] if jsonl.endswith(".jsonl") else jsonl
    args.nskipped_passed = 0
    if args.skip_passed:
        passed = {}
        for f in args.skip_passed:
            with open(f, encoding="utf-8") as fh:
                for l in fh:
                    if not l.strip():
                        continue
                    r = json.loads(l)
                    if r.get("outcome") in ("pass", "pass (stable lines)") and r.get("digest"):
                        passed.setdefault(r["manifest"], set()).add(r["digest"])
        keep = []
        for m in manifests:
            ds = passed.get(os.path.basename(m))
            if ds:
                srcs = sources_of(m, args.dir)
                if srcs is not None and manifest_digest(m, srcs, args) in ds:
                    args.nskipped_passed += 1
                    continue
            keep.append(m)
        manifests = keep
    if args.limit:
        manifests = manifests[:args.limit]
    if not args.resume:
        prefix = args.out or "results_manifests_" + time.strftime("%Y%m%d_%H%M")
        jsonl = prefix + ".jsonl"
        open(jsonl, "w").close()
    print("%d manifests to compare (%d done before); sfort %s; results in %s.jsonl and %s.txt" %
          (len(manifests), len(results), args.sfort, prefix, prefix), file=sys.stderr)
    env = run_env()
    work_root = tempfile.mkdtemp(prefix="sfort_manifests_")
    started = time.strftime("%Y-%m-%d %H:%M:%S")
    progress = Progress(len(manifests))
    lock = threading.Lock()
    stopped = ""
    failures = 0
    try:
        with concurrent.futures.ThreadPoolExecutor(max_workers=max(1, args.jobs)) as pool:
            futures = {pool.submit(compare, m, args, env, work_root): m for m in manifests}
            pending = set(futures)
            for fut in concurrent.futures.as_completed(futures):
                pending.discard(fut)
                if fut.cancelled():
                    continue
                r = fut.result()
                with lock:
                    results.append(r)
                    with open(jsonl, "a", encoding="utf-8") as f:
                        f.write(json.dumps(r) + "\n")
                progress.step(r["outcome"], r["manifest"])
                if sfort_failed(r):
                    failures += 1
                if args.max_failures and failures >= args.max_failures and not stopped:
                    # Those not started are dropped; those running finish
                    # and are recorded.
                    for p in pending:
                        p.cancel()
                    stopped = "stopped after %d sfort failures (--max-failures); the rest: --resume %s" % \
                              (failures, jsonl)
                    sys.stderr.write("\n" + stopped + "; finishing the programs running\n")
    except KeyboardInterrupt:
        print("\ninterrupted: resume with --resume %s" % jsonl, file=sys.stderr)
        os._exit(1)
    finally:
        if not args.keep:
            shutil.rmtree(work_root, ignore_errors=True)
    sys.stderr.write("\n")
    text = summary(results, args, started, time.strftime("%Y-%m-%d %H:%M:%S"), stopped)
    open(prefix + ".txt", "w", encoding="utf-8").write(text)
    print("\n".join(text.split("\n")[:22]))
    print("details in %s.txt" % prefix)


if __name__ == "__main__":
    main()
