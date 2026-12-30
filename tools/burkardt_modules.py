#!/usr/bin/env python3
"""John Burkardt's Fortran 90 codes with their libraries as modules.

Converts the collection (https://github.com/Beliavsky/Burkardt-Fortran-90-codes)
into a directory OUT with the same structure, the raw material of
burkardt_packages.py:

  OUT/NAME/NAME.f90            library NAME as module NAME_mod, written by
                               sfort's Fortran backend (--emit-fortran
                               --keep-unused --module-name); fpm.toml makes
                               the directory an fpm package (library only),
                               depending on the libraries it uses
  OUT/NAME_test/NAME_test.f90  its test program, which USEs the modules
                               (--library-module), with the test's data
                               files and the original output NAME_test.txt
                               (a test in another directory, as
                               sgmga_test/sgmga_size_test.f90, stays there)
  OUT/sfort_kinds/             the module of the kind dp that the others use
  OUT/report.txt               what became of each code, and why
  OUT/README.md                what the directory holds, and the libraries
                               whose license needs care: those that state no
                               license, or have routines under another
                               author's copyright (kept, with a note in the
                               README and their fpm.toml)

A code with a corrected copy (the repository of corrections) is converted
from that. Each library is converted once, in the context of its own test
(the libraries before it in its manifest, burkardt_manifests.py's, may be
USEd). Each test is checked before it is kept: built with gfortran from
the files as written in OUT, it must print what the original program
prints (but for lines with the date and time; a program whose runs differ,
from random numbers or the clocks, is compared with the seed and the
clocks fixed in it and its libraries, converted the same way), and
pass gfortran's run-time checks as fpm test builds code (a test whose run
with the checks takes more than TIMEOUT is kept, with a note saying so in
its file and in the report). A library is kept when a test that uses it is
kept.

A procedure that many libraries copy (timestamp, r8vec_print, get_unit)
is PUBLIC only in its home, the library of its name or else a base library
(r8lib, i4lib, ...): elsewhere it is PRIVATE, but where something written
imports it from there. A test importing a copy whose text is the home's
imports it from the home instead, so the copy can be PRIVATE too. (After
the checks: neither changes what a program does.)

Usage:
  python tools/burkardt_modules.py --out DIR [--code NAME ...] [--limit N] [-j N]
"""

import argparse
import concurrent.futures
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import compare_manifests as cm  # (fix_seed_lines, FIXED_SEED_SOURCE)

ROOT = r"c:\fortran\public_domain"
DEFAULT_SRC = os.path.join(ROOT, "github", "Burkardt-Fortran-90-codes")
DEFAULT_FIXES = os.path.join(ROOT, "github", "Burkardt-Fortran-90-codes-changes")
DEFAULT_MANIFESTS = os.path.join(ROOT, "burkardt_manifests")

# A line that is a date and time (TIMESTAMP's, in either of its forms).
TIMESTAMP = re.compile(
    r"^\s*(\d{1,2}\s+[A-Z][a-z]+\s+\d{4}|[A-Z][a-z]+\s+\d{1,2}\s+\d{4})\s+\d{1,2}:\d{2}:\d{2}\.\d{3}\s+[AP]M\s*$",
    re.M)
LICENSE_LINE = re.compile(r"distributed under the (MIT|GNU LGPL|GNU GPL) license", re.I)
# Another author's terms, such as Zhang and Jin's in special_functions
# ("This routine is copyrighted by ...").
OTHER_NOTICE = re.compile(r"\bcopyrighted by\b", re.I)
EXTERNAL = re.compile(r"^\s*[^!\n]*\bexternal\s*::", re.I | re.M)
HELPER = re.compile(r"^module (sfort_\w+)\s*$.*?^end module \1\s*$\n?", re.M | re.S)
USES = re.compile(r"^\s*use\s+(\w+)_mod\b", re.I | re.M)
SFORT_OPTS = ["--implicit-typing", "--procedure-interfaces=functions", "--newunit", "--error-stop", "--emit-fortran"]
# A library alone: calls of subroutines its test supplies (asa113's CRSWAP)
# stay calls of external procedures.
LIB_OPTS = ["--allow-undefined"]
GF_OPT = ["-O2", "-ffp-contract=off"]
GF_CHECK = ["-g", "-fcheck=bounds,array-temps"]
TIMEOUT = 300
# The note of a test kept though its run with the checks took too long.
CHECK_NOTE = ("Not run with gfortran's run-time checks (-fcheck=bounds): built with them, it runs for more "
              "than {} minutes. Its output without them is the original's.")


def run(cmd, cwd=None):
    """(exit status, stdout, stderr) of cmd; status None for a timeout or a
    program that could not be started. (A program just linked may not
    start at once on Windows, while a virus scanner reads it: one retry.)"""
    for attempt in range(2):
        try:
            p = subprocess.run(cmd, cwd=cwd, capture_output=True, timeout=TIMEOUT, stdin=subprocess.DEVNULL)  # (--timeout)
        except subprocess.TimeoutExpired:
            return None, b"", b"timeout"
        except OSError as e:
            if attempt == 0:
                time.sleep(2)
                continue
            return None, b"", ("cannot run " + cmd[0] + ": " + str(e)).encode()
        return p.returncode, p.stdout, p.stderr


def first_line(err, want=None):
    """The first line of err that is not blank (containing want, if given
    and there is one)."""
    lines = [l.strip() for l in err.decode(errors="replace").splitlines() if l.strip()]
    if want:
        for l in lines:
            if want in l:
                return l
    return lines[0] if lines else ""


def masked(out):
    return TIMESTAMP.sub("<time>", out.decode(errors="replace").replace("\r\n", "\n"))


def license_note(path):
    """'' for a source under a license LICENSE_LINE knows; else what is wrong."""
    text = open(path, encoding="utf-8", errors="replace").read()
    if OTHER_NOTICE.search(text):
        return "has another author's copyright notice"
    if not LICENSE_LINE.search(text):
        return "states no license"
    return ""


def licenses(paths):
    """The licenses the sources state."""
    found = set()
    for p in paths:
        for m in LICENSE_LINE.finditer(open(p, encoding="utf-8", errors="replace").read()):
            found.add(m.group(1).upper().replace("GNU ", ""))
    return found


class Corpus:
    """The collection, its corrections and the manifests."""

    def __init__(self, args):
        self.src, self.fixes, self.args = args.src, args.fixes, args
        self.tests = {}  # code: [manifest paths, libraries then the test]
        for f in sorted(os.listdir(args.manifests)):
            if f.endswith("_test_files.txt"):
                code = f[:-len("_test_files.txt")]
                self.tests[code] = [l.strip() for l in open(os.path.join(args.manifests, f), encoding="utf-8")
                                    if l.strip()]

    def source(self, path):
        """path, or its corrected copy where there is one; and whether it is."""
        alt = os.path.join(self.fixes, os.path.relpath(path, self.src))
        return (alt, True) if os.path.isfile(alt) else (path, False)

    def local_paths(self, text):
        """Text without this machine's directories of the collection and the
        corrections in the paths it names (the first line's "generated by
        sfort from ...")."""
        for d, label in ((self.fixes, "corrected copy of "), (self.src, "")):
            for form in {d, d.replace("\\", "/"), d.replace("/", "\\")}:
                for sep in ("\\", "/"):
                    text = text.replace(form + sep, label)
        return text


def lib_name(path):
    return os.path.splitext(os.path.basename(path))[0]


def split_helpers(text, helpers):
    """Text without the helper modules it defines (sfort_kinds), which go
    in helpers (name: text). A helper whose text differs from one there is
    an error (ValueError)."""
    for m in HELPER.finditer(text):
        name, body = m.group(1), m.group(0)
        if name in helpers and helpers[name] != body:
            raise ValueError("helper module " + name + " differs between outputs")
        helpers[name] = body
    return HELPER.sub("", text)


def convert_library(name, manifest, corpus, work):
    """Library name as module name_mod, converted with the libraries before
    it in manifest available as modules: {text, helpers, deps, source,
    fixed} or a reason (str)."""
    libs = manifest[:-1]
    i = [lib_name(l) for l in libs].index(name)
    before = [corpus.source(l)[0] for l in libs[:i]]
    src, fixed = corpus.source(libs[i])
    opts = []
    for b in before:
        opts += ["--library-module", lib_name(b) + "_mod=" + b]
    out = os.path.join(work, name + ".f90")
    rc, _, err = run([corpus.args.sfort] + SFORT_OPTS + LIB_OPTS + ["--keep-unused", "--module-name", name + "_mod"]
                     + opts + before + [src, "-o", out])
    if rc != 0:
        return "sfort: " + first_line(err)
    helpers = {}
    try:
        text = split_helpers(corpus.local_paths(open(out, encoding="utf-8").read()), helpers)
    except ValueError as e:
        return str(e)
    deps = sorted({d.lower() for d in USES.findall(text)} - {name})
    return {"text": text, "helpers": helpers, "deps": deps, "source": src, "fixed": fixed}


def closure(names, libs):
    """names and the libraries they use, those used first."""
    order, seen = [], set()

    def visit(n):
        if n in seen:
            return
        seen.add(n)
        for d in libs[n]["deps"]:
            if d in libs and isinstance(libs[d], dict):
                visit(d)
        order.append(n)
    for n in names:
        visit(n)
    return order


def check_test(code, corpus, libs, work):
    """Code's test converted and checked: {text, helpers, data, uses,
    fixed} or a reason (str). libs: name: convert_library's result."""
    manifest = corpus.tests[code]
    # (The test's directory, usually NAME_test; some codes have several
    # tests in one, as sgmga_test/sgmga_size_test.f90.)
    tdir = os.path.dirname(os.path.abspath(manifest[-1]))
    names = [lib_name(l) for l in manifest[:-1]]
    for n in names:
        if isinstance(libs.get(n), str):
            return "library " + n + ": " + libs[n]
    srcs = [corpus.source(l) for l in manifest]
    fixed = any(c for _, c in srcs)
    srcs = [s for s, _ in srcs]
    lib_srcs, test_src = srcs[:-1], srcs[-1]
    opts = []
    for s in lib_srcs:
        opts += ["--library-module", lib_name(s) + "_mod=" + s]
    test_out = os.path.join(work, os.path.basename(test_src))
    rc, _, err = run([corpus.args.sfort] + SFORT_OPTS + opts + lib_srcs + [test_src, "-o", test_out])
    if rc != 0:
        return "test: sfort: " + first_line(err)
    helpers = {}
    try:
        text = split_helpers(corpus.local_paths(open(test_out, encoding="utf-8").read()), helpers)
        for n in names:
            for h, body in libs[n]["helpers"].items():
                if h in helpers and helpers[h] != body:
                    raise ValueError("helper module " + h + " differs between outputs")
                helpers[h] = body
    except ValueError as e:
        return str(e)
    # The files as they will be written, in an order gfortran can build.
    order = closure(names + sorted({d.lower() for d in USES.findall(text)} - set(names)), libs)
    for n in order:
        if not isinstance(libs.get(n), dict):
            return "uses " + n + "_mod, which is not converted"
        for h, body in libs[n]["helpers"].items():
            helpers.setdefault(h, body)
    bd = os.path.join(work, "new")
    os.makedirs(bd)
    files = []
    for h in sorted(helpers):
        files.append(os.path.join(bd, h + ".f90"))
        open(files[-1], "w", encoding="utf-8", newline="\n").write(helpers[h])
    for n in order:
        files.append(os.path.join(bd, n + ".f90"))
        open(files[-1], "w", encoding="utf-8", newline="\n").write(libs[n]["text"])
    files.append(os.path.join(bd, os.path.basename(test_src)))
    open(files[-1], "w", encoding="utf-8", newline="\n").write(text)
    # Run both in a directory with the test's data files.
    data = [os.path.join(tdir, f) for f in sorted(os.listdir(tdir))
            if not f.endswith((".f90", ".f", ".sh", ".html", ".o", ".exe", ".mod"))
            and os.path.isfile(os.path.join(tdir, f))]
    rund = os.path.join(work, "run")
    os.makedirs(rund)
    for f in data:
        shutil.copy(f, rund)
    g = corpus.args.gfortran
    new_exe, old_exe, chk_exe = (os.path.join(work, x + ".exe") for x in ("new", "old", "chk"))
    rc, _, err = run([g] + GF_OPT + ["-J", bd] + files + ["-o", new_exe], bd)
    if rc != 0:
        return "gfortran: " + first_line(err, "Error")
    od = os.path.join(work, "orig")
    os.makedirs(od)
    rc, _, err = run([g] + GF_OPT + ["-J", od] + srcs + ["-o", old_exe], od)
    if rc != 0:
        return "the original does not build"
    o1, o2, n1 = run([old_exe], rund), run([old_exe], rund), run([new_exe], rund)
    # (Once more where a run differs: Windows sometimes fails to start a
    # new executable, status 127 and no output, as an antivirus scans it.)
    if o1[0] is not None and o2[0] is not None and (o1[0], masked(o1[1])) != (o2[0], masked(o2[1])):
        o1, o2 = run([old_exe], rund), run([old_exe], rund)
    if o1[0] is not None and (n1[0], masked(n1[1])) != (o1[0], masked(o1[1])):
        n1 = run([new_exe], rund)
    if o1[0] is None or o2[0] is None:
        return "the original runs for more than {} s (--timeout)".format(TIMEOUT)
    if (o1[0], masked(o1[1])) != (o2[0], masked(o2[1])):
        why = fixed_check(srcs, corpus, work, rund)
        if why:
            return why
    elif (n1[0], masked(n1[1])) != (o1[0], masked(o1[1])):
        return "the output differs from the original's"
    # (fpm builds with run-time checks, -fcheck=bounds and the like.)
    cd = os.path.join(work, "chk")
    os.makedirs(cd)
    rc, _, err = run([g] + GF_CHECK + ["-J", cd] + files + ["-o", chk_exe], cd)
    if rc != 0:
        return "gfortran with run-time checks: " + first_line(err, "Error")
    c = run([chk_exe], rund)
    if c[0] is not None and c[0] != o1[0]:
        c = run([chk_exe], rund)
    note = ""
    if c[0] is None and o1[0] is not None:
        # (Too slow with the checks, as sandia_cvt_test: kept, and said so.)
        note = CHECK_NOTE.format(TIMEOUT // 60)
        text = "! " + note + "\n" + text
    elif c[0] != o1[0]:
        return "fails gfortran's run-time checks: " + first_line(c[2], "runtime error")
    return {"text": text, "helpers": helpers, "data": data, "uses": order, "fixed": fixed, "note": note,
            "source": test_src, "dir": os.path.relpath(tdir, corpus.src),
            "name": os.path.splitext(os.path.basename(test_src))[0] + ".f90"}


# The fixed seed as a module (compare_manifests.py's is an external
# subroutine, which a library converted alone could not call).
FIXED_SEED_MODULE = "sfort_fixed_seed"
FIXED_SEED_MODULE_SOURCE = """! A fixed seed in place of the operating system's, for RANDOM_SEED called
! without arguments (added by burkardt_modules.py, for its checks).
module sfort_fixed_seed
   implicit none
   private
   public :: fixseed_rnd
contains
   subroutine fixseed_rnd()
      integer :: n, i
      integer, allocatable :: seed(:)
      call random_seed(size=n)
      allocate (seed(n))
      seed = [(1234567 + 7919*i, i = 1, n)]
      call random_seed(put=seed)
   end subroutine fixseed_rnd
end module sfort_fixed_seed
"""
SEED_CALL = re.compile(r"\bcall\s+" + cm.FIXED_SEED_NAME + r"\b", re.I)


def add_seed_uses(lines, fixed):
    """A USE of FIXED_SEED_MODULE in each unit of lines that calls
    fixseed_rnd (as fix_seed_lines puts it in), after the unit's first
    statement."""
    stack, need, j = [], set(), 0
    while j < len(lines):
        line = lines[j]
        if fixed:
            if line[:1] in ("c", "C", "*", "!") or (len(line) > 5 and line[5] not in (" ", "0", "\t", "\r")):
                j += 1
                continue
            st = line[6:].strip() if len(line) > 6 else ""
        else:
            st = line.strip()
        code = st.split("!")[0].rstrip()
        low = code.lower()
        if not code:
            j += 1
            continue
        if cm.UNIT_END.match(low) and stack:
            stack.pop()
        elif cm.UNIT_HEAD.match(low) and not low.startswith("end"):
            k = j
            if fixed:
                while k + 1 < len(lines) and len(lines[k + 1]) > 5 and lines[k + 1][:1] not in ("c", "C", "*", "!") \
                        and lines[k + 1][5] not in (" ", "0", "\t", "\r"):
                    k += 1
            else:
                while lines[k].split("!")[0].rstrip().endswith("&") and k + 1 < len(lines):
                    k += 1
            stack.append(k + 1)
            j = k + 1
            continue
        if SEED_CALL.search(code) and stack:
            need.add(stack[-1])
        j += 1
    for k in sorted(need, reverse=True):
        lines.insert(k, ("      " if fixed else "  ") + "use " + FIXED_SEED_MODULE)
    return len(need)


def fixed_copies(srcs, d):
    """Copies in d of srcs (libraries, then the test) with the random seed
    and the clocks fixed (compare_manifests.py's fix_seed_lines and
    fix_clock_lines, the seed from FIXED_SEED_MODULE), and the two modules'
    sources first: (support files, copies)."""
    own = set()
    for s in srcs:
        own |= {m.lower() for m in cm.OWN_PROC.findall(open(s, encoding="utf-8", errors="replace").read())}
    support = [os.path.join(d, FIXED_SEED_MODULE + ".f90"), os.path.join(d, cm.FIXED_CLOCK_MODULE + ".f90")]
    open(support[0], "w", encoding="utf-8", newline="\n").write(FIXED_SEED_MODULE_SOURCE)
    open(support[1], "w", encoding="utf-8", newline="\n").write(cm.FIXED_CLOCK_SOURCE)
    out = []
    for i, s in enumerate(srcs):
        fixed = cm.fixed_form(s)
        lines = open(s, encoding="utf-8", errors="surrogateescape", newline="").read() \
            .replace("\r\n", "\n").split("\n")
        cm.fix_seed_lines(lines, fixed)
        add_seed_uses(lines, fixed)
        cm.fix_clock_lines(lines, fixed, own)
        sub = os.path.join(d, str(i))
        os.makedirs(sub)
        out.append(os.path.join(sub, os.path.basename(s)))
        open(out[-1], "w", encoding="utf-8", errors="surrogateescape", newline="\n").write("\n".join(lines))
    return support, out


def fixed_check(srcs, corpus, work, rund):
    """For a test whose runs differ: the program with its seed and clocks
    fixed (fixed_copies), converted as the libraries and the test are, must
    print what the original so fixed does; '' if so, else why not."""
    sd = os.path.join(work, "fixed")
    os.makedirs(sd)
    support, copies = fixed_copies(srcs, sd)
    lib_srcs, test_src = copies[:-1], copies[-1]
    helpers, texts = {}, []
    support_names = {FIXED_SEED_MODULE, cm.FIXED_CLOCK_MODULE}

    def split(text):
        # (The support modules, which each output has as far as it uses
        # them, are built from their sources instead.)
        found = {}
        for m in HELPER.finditer(text):
            if m.group(1) not in support_names:
                found[m.group(1)] = m.group(0)
        for h, body in found.items():
            if h in helpers and helpers[h] != body:
                raise ValueError("helper module " + h + " differs between outputs")
            helpers[h] = body
        return HELPER.sub("", text)
    for i, lib in enumerate(lib_srcs):
        opts = []
        for b in lib_srcs[:i]:
            opts += ["--library-module", lib_name(b) + "_mod=" + b]
        out = os.path.join(sd, "lib%d.f90" % i)
        rc, _, err = run([corpus.args.sfort] + SFORT_OPTS + LIB_OPTS + ["--keep-unused", "--module-name", lib_name(lib) + "_mod"]
                         + opts + support + lib_srcs[:i] + [lib, "-o", out])
        if rc != 0:
            return "with the seed and clocks fixed: library " + lib_name(lib) + ": sfort: " + first_line(err)
        try:
            texts.append(split(open(out, encoding="utf-8").read()))
        except ValueError as e:
            return "with the seed and clocks fixed: " + str(e)
    opts = []
    for s in lib_srcs:
        opts += ["--library-module", lib_name(s) + "_mod=" + s]
    out = os.path.join(sd, "test.f90")
    # (The test's procedures module named as without the support modules,
    # which come first.)
    rc, _, err = run([corpus.args.sfort] + SFORT_OPTS + ["--module-name", lib_name(test_src) + "_procs"]
                     + opts + support + lib_srcs + [test_src, "-o", out])
    if rc != 0:
        return "with the seed and clocks fixed: test: sfort: " + first_line(err)
    try:
        texts.append(split(open(out, encoding="utf-8").read()))
    except ValueError as e:
        return "with the seed and clocks fixed: " + str(e)
    # (The libraries in an order gfortran can build: each after those it uses.)
    names = [lib_name(l) for l in lib_srcs]
    order, seen = [], set()

    def visit(i):
        if i in seen:
            return
        seen.add(i)
        for d in USES.findall(texts[i]):
            if d.lower() in names:
                visit(names.index(d.lower()))
        order.append(i)
    for i in range(len(names)):
        visit(i)
    gd = os.path.join(sd, "new")
    os.makedirs(gd)
    files = list(support)
    for h in sorted(helpers):
        files.append(os.path.join(gd, h + ".f90"))
        open(files[-1], "w", encoding="utf-8", newline="\n").write(helpers[h])
    for i in order + [len(texts) - 1]:
        files.append(os.path.join(gd, "u%d.f90" % i))
        open(files[-1], "w", encoding="utf-8", newline="\n").write(texts[i])
    g = corpus.args.gfortran
    new_exe, old_exe = os.path.join(sd, "new.exe"), os.path.join(sd, "old.exe")
    rc, _, err = run([g] + GF_OPT + ["-J", gd] + files + ["-o", new_exe], gd)
    if rc != 0:
        return "gfortran, with the seed and clocks fixed: " + first_line(err, "Error")
    od = os.path.join(sd, "orig")
    os.makedirs(od)
    rc, _, err = run([g] + GF_OPT + ["-J", od] + support + copies + ["-o", old_exe], od)
    if rc != 0:
        return "the original with the seed and clocks fixed does not build: " + first_line(err, "Error")
    o1, o2, n = run([old_exe], rund), run([old_exe], rund), run([new_exe], rund)
    if (o1[0], masked(o1[1])) != (o2[0], masked(o2[1])):
        return "the original's runs differ even with the seed and clocks fixed"
    if (o1[0], masked(o1[1])) != (n[0], masked(n[1])):
        return "the output with the seed and clocks fixed differs from the original's"
    return ""


LIB_TOML = """name = "{name}"
version = "0.1.0"
{license_note}license = "{license}"
author = "John Burkardt"
maintainer = ""
description = "{name}: John Burkardt's Fortran 90 code as module {name}_mod"

[library]
source-dir = "."

[build]
auto-executables = false
auto-tests = false
auto-examples = false
{fortran}{deps}"""

KINDS_TOML = """name = "sfort_kinds"
version = "0.1.0"
license = "MIT"
description = "The kind dp that the modules written by sfort use"

[library]
source-dir = "."
"""


# Libraries of utilities that other codes copy procedures from.
BASE_LIBS = ["r8lib", "i4lib", "c8lib", "l4lib"]
PUBLIC = re.compile(r"^(\s*)public\s*::\s*((?:[^\n&]*&\s*\n\s*&?)*[^\n]*)\n", re.I | re.M)
USE_ONLY = re.compile(r"^\s*use\s+(\w+)_mod\s*,\s*only\s*:\s*((?:[^\n&]*&\s*\n\s*&?)*[^\n]*)", re.I | re.M)


PROC_START = re.compile(r"^[ \t]*(?:[\w(),=* \t]+\s)?(subroutine|function)\s+(\w+)", re.I | re.M)
PROC_END = re.compile(r"^\s*end\s+(subroutine|function)\s+(\w+)", re.I | re.M)


def procedure_texts(text):
    """{name: text} of the module procedures in text, each without comments
    and blank lines."""
    out, opened = {}, {}
    for m in sorted(list(PROC_START.finditer(text)) + list(PROC_END.finditer(text)), key=lambda m: m.start()):
        name = m.group(2).lower()
        if m.re is PROC_START:
            if m.group(0).lstrip().lower().startswith("end"):
                continue
            opened.setdefault(name, m.start())
        elif name in opened:
            lines = [ln.split("!")[0].strip().lower() for ln in text[opened.pop(name):m.end()].splitlines()]
            out[name] = "\n".join(ln for ln in lines if ln)
    return out


def private_copies(libs, texts, tests=()):
    """The libraries' texts with each procedure copied from another library
    no longer PUBLIC: a name public in several libraries stays public only in
    its home, the library of that name (timestamp) or else a base library
    (BASE_LIBS) that has it, and wherever something in texts (every module
    and test written) imports it. A test (in tests, {text}) importing it from
    another library whose copy is the home's text imports it from the home
    instead. Returns {library: names made private}."""
    public = {}
    for n, lib in libs.items():
        names = set()
        for m in PUBLIC.finditer(lib["text"]):
            names.update(x.strip().lower() for x in re.sub(r"&\s*\n\s*&?", " ", m.group(2)).split(","))
        public[n] = names
    owners = {}
    for n, names in public.items():
        for x in names:
            owners.setdefault(x, set()).add(n)

    procs = {}

    def proc(n, x):
        if n not in procs:
            procs[n] = procedure_texts(libs[n]["text"])
        return procs[n].get(x)

    def home_of(x):
        ns = owners.get(x, ())
        if len(ns) < 2:
            return None
        return x if x in ns else next((b for b in BASE_LIBS if b in ns), None)

    def reimport(m):
        n, ind = m.group(1).lower(), re.match(r"\s*", m.group(0)).group(0)
        if n not in libs:
            return m.group(0)
        stay, moved = [], {}
        for item in re.sub(r"&\s*\n\s*&?", " ", m.group(2)).split(","):
            x = item.split("=>")[-1].strip().lower()
            h = home_of(x)
            if h and h != n and "=>" not in item and proc(n, x) is not None and proc(n, x) == proc(h, x):
                moved.setdefault(h, []).append(item.strip())
            else:
                stay.append(item.strip())
        if not moved:
            return m.group(0)
        out = [ind + "use " + m.group(1) + "_mod, only: " + ", ".join(stay)] if stay else []
        out += [ind + "use " + h + "_mod, only: " + ", ".join(xs) for h, xs in moved.items()]
        return "\n".join(out)
    for r in tests:
        r["text"] = USE_ONLY.sub(reimport, r["text"])
        texts.append(r["text"])
    imported = set()
    for text in texts:
        for m in USE_ONLY.finditer(text):
            for x in re.sub(r"&\s*\n\s*&?", " ", m.group(2)).split(","):
                x = x.split("=>")[-1].strip().lower()
                imported.add((m.group(1).lower(), x))
    hidden = {}
    for x, ns in owners.items():
        if len(ns) < 2:
            continue
        home = home_of(x)
        if home is None:
            continue
        for n in ns:
            if n != home and (n, x) not in imported and proc(n, x) is not None and proc(home, x) is not None:
                hidden.setdefault(n, set()).add(x)
    for n, names in hidden.items():
        def keep(m):
            kept = [x.strip() for x in re.sub(r"&\s*\n\s*&?", " ", m.group(2)).split(",")
                    if x.strip() and x.strip().lower() not in names]
            if not kept:
                return ""
            line, out = m.group(1) + "public :: ", []
            for x in kept:
                if len(line) + len(x) > 100:
                    out.append(line.rstrip() + " &")
                    line = m.group(1) + "    "
                line += x + ", "
            out.append(line[:-2])
            return "\n".join(out) + "\n"
        libs[n]["text"] = PUBLIC.sub(keep, libs[n]["text"])
    return hidden


def write_library(out, name, lib, report_note):
    d = os.path.join(out, name)
    os.makedirs(d, exist_ok=True)
    open(os.path.join(d, name + ".f90"), "w", encoding="utf-8", newline="\n").write(lib["text"])
    deps = ""
    names = list(lib["deps"]) + sorted(h for h in lib["helpers"])
    if names:
        deps = "\n[dependencies]\n" + "".join('{} = {{ path = "../{}" }}\n'.format(n, n) for n in names)
    fortran = ""
    if EXTERNAL.search(lib["text"]):
        fortran = "\n[fortran]\n# (Some dummy procedures are EXTERNAL, as in the original code.)\nimplicit-external = true\n"
    lic = " AND ".join(sorted(licenses([lib["source"]])))
    note = license_note(lib["source"])
    # (Kept with a note: a source that states no license, or that has
    # routines under another author's copyright, such as Zhang and Jin's.)
    comment = ""
    if note == "states no license":
        comment = "# The source states no license: ask its author before using it beyond study.\n"
        lic = "unstated"
    elif note:
        comment = ("# Some routines are copyrighted by Shanjie Zhang and Jianming Jin, who permit\n"
                   "# their use in a program that acknowledges the copyright (see their comments);\n"
                   "# the license below covers the rest.\n")
        lic = (lic or "unstated") + " AND LicenseRef-other-copyright"
    open(os.path.join(d, "fpm.toml"), "w", newline="\n").write(
        LIB_TOML.format(name=name, license=lic or "unstated", license_note=comment,
                        fortran=fortran, deps=deps))


README = """# Burkardt-Fortran-Modules

John Burkardt's Fortran 90 codes
([his site](https://people.sc.fsu.edu/~jburkardt/f_src/f_src.html),
[collected](https://github.com/Beliavsky/Burkardt-Fortran-90-codes)) with
every procedure in a module. This is not an official distribution of his
codes.

- `NAME/NAME.f90` is library NAME as module `NAME_mod`, and `NAME/fpm.toml`
  makes the directory an fpm package that depends on the libraries it uses.
- `NAME_test/NAME_test.f90` is its test program, which USEs the modules,
  with the test's data files and the original program's output
  `NAME_test.txt`.
- `sfort_kinds/` holds the kind `dp` the modules use.
- `report.txt` says what became of each code, and why.

The modules were written by the Fortran backend of
[sfort](https://github.com/Beliavsky/sfort) (`--emit-fortran --keep-unused
--module-name`; tests with `--library-module`), from the
[corrected copies](https://github.com/Beliavsky/Burkardt-Fortran-90-codes-changes)
where they exist ({nfixed} codes). Each test was kept only if, built with
gfortran from these files, it prints what the original program prints (but
for dates and times; with the random seed and the clocks fixed where its
runs differ) and passes gfortran's run-time checks (`-fcheck=all`).

Having the procedures in modules gives every call an explicit interface, so
compilers check the arguments, and gives each library its own namespace:
helpers that many of his libraries copy (`timestamp`, `r8vec_print`,
`get_unit`, ...) are public only in their home library (the library of that
name, or r8lib, i4lib, ...), so a program can use several modules at once.
The backend also writes a local array or scalar that is given a value and
never changed as a named constant, writes SAVE on locals that keep a value
between calls rather than leaving it implied by their initializer, and
declares once, as a private constant of the module, a constant that several
of its procedures define alike (such as the kind `rk`). A STOP in a
procedure becomes ERROR STOP with the message printed before it (on the
standard error, ending the program with status 1 under gfortran), so that
the procedure may be PURE; an IF chain testing one variable against
constants becomes SELECT CASE.

{nt} test programs and {nl} libraries are here.

## Using a module with fpm

In your fpm.toml, with this repository at `../Burkardt-Fortran-Modules`:

```toml
[dependencies]
r8lib = {{ path = "../Burkardt-Fortran-Modules/r8lib" }}
```

and in your code `use r8lib_mod`.

## Licenses

Each library's fpm.toml gives the license its source states: most are MIT,
some GNU LGPL or GPL. These need care:

{notes}
"""


def write_readme(out, report):
    """OUT/README.md: what the directory holds, how it was made, and the
    libraries whose license needs care (from report)."""
    lines = []
    for n in sorted(report):
        v = report[n]
        if n.endswith("_test") or not v.startswith("kept"):
            continue
        if "states no license" in v:
            lines.append("- **{}**: its source states no license. It is here for study; ask its "
                         "author before using it beyond that.".format(n))
        elif "copyright notice" in v:
            lines.append("- **{}**: some of its routines are copyrighted by Shanjie Zhang and "
                         "Jianming Jin (*Computation of Special Functions*, 1996), who permit "
                         "incorporating them into a user program provided the copyright is "
                         "acknowledged, as each routine's comments say.".format(n))
    nt = sum(1 for k, v in report.items() if k.endswith("_test") and v.startswith("kept"))
    nl = sum(1 for k, v in report.items() if not k.endswith("_test") and v.startswith("kept"))
    nfixed = sum(1 for k, v in report.items() if not k.endswith("_test") and "corrected copy" in v)
    with open(os.path.join(out, "README.md"), "w", encoding="utf-8", newline="\n") as f:
        f.write(README.format(nt=nt, nl=nl, nfixed=nfixed, notes="\n".join(lines) or "(none)"))


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--out", required=True, help="directory to write")
    ap.add_argument("--code", action="append", help="a code whose test to convert (default every one)")
    ap.add_argument("--limit", type=int, help="only the first N codes")
    ap.add_argument("-j", type=int, default=4, help="tests checked at once (default 4)")
    ap.add_argument("--src", default=DEFAULT_SRC)
    ap.add_argument("--fixes", default=DEFAULT_FIXES)
    ap.add_argument("--manifests", default=DEFAULT_MANIFESTS)
    ap.add_argument("--sfort", default="sfort")
    ap.add_argument("--gfortran", default="gfortran")
    ap.add_argument("--work", help="directory for temporary files (default the system's)")
    ap.add_argument("--timeout", type=int, default=TIMEOUT,
                    help="seconds a program may run (default {}); more on a busy machine".format(TIMEOUT))
    args = ap.parse_args()
    globals()["TIMEOUT"] = args.timeout
    corpus = Corpus(args)
    codes = sorted(corpus.tests)
    if args.code:
        unknown = [c for c in args.code if c not in corpus.tests]
        if unknown:
            sys.exit("no test manifest for " + ", ".join(unknown))
        codes = args.code
    if args.limit:
        codes = codes[:args.limit]
    os.makedirs(args.out, exist_ok=True)
    report = {}  # name: what became of it

    # The libraries the tests use, each converted in its own test's context
    # (else in the first test's that uses it).
    ctx = {}
    for code in codes:
        for l in corpus.tests[code][:-1]:
            ctx.setdefault(lib_name(l), corpus.tests[code])
    for n in list(ctx):
        if n in corpus.tests and n in [lib_name(l) for l in corpus.tests[n][:-1]]:
            ctx[n] = corpus.tests[n]
    work = tempfile.mkdtemp(prefix="bfm_", dir=args.work)
    libs = {}

    def do_lib(n):
        w = os.path.join(work, "lib_" + n)
        os.makedirs(w)
        return n, convert_library(n, ctx[n], corpus, w)

    def do_test(code):
        w = os.path.join(work, "test_" + code)
        os.makedirs(w)
        return code, check_test(code, corpus, libs, w)

    t0 = time.time()
    with concurrent.futures.ThreadPoolExecutor(args.j) as ex:
        for n, r in ex.map(do_lib, sorted(ctx)):
            libs[n] = r
        print("{} libraries converted ({:.0f} s)".format(sum(isinstance(v, dict) for v in libs.values()),
                                                       time.time() - t0), flush=True)
        tests = {}
        for i, (code, r) in enumerate(ex.map(do_test, codes)):
            tests[code] = r
            if (i + 1) % 25 == 0:
                print("{} of {} tests ({:.0f} s)".format(i + 1, len(codes), time.time() - t0), flush=True)
    shutil.rmtree(work, ignore_errors=True)

    # Write what passed: the tests, and the libraries a kept test uses, a
    # procedure copied from another library private.
    kept_libs, helpers = set(), {}
    for r in tests.values():
        if isinstance(r, dict):
            kept_libs.update(r["uses"])
    written = {n: lib for n, lib in libs.items() if isinstance(lib, dict) and n in kept_libs}
    kept_tests = [r for r in tests.values() if isinstance(r, dict)]
    hidden = private_copies(written, [lib["text"] for lib in written.values()], kept_tests)
    for code, r in tests.items():
        if isinstance(r, str):
            report[code + "_test"] = r
            continue
        d = os.path.join(args.out, r["dir"])
        os.makedirs(d, exist_ok=True)
        open(os.path.join(d, r["name"]), "w", encoding="utf-8", newline="\n").write(r["text"])
        for f in r["data"]:
            shutil.copy(f, d)
        kept_libs.update(r["uses"])
        helpers.update(r["helpers"])
        report[code + "_test"] = "kept" + (" (corrected copy)" if r["fixed"] else "") + \
            ("; " + r["note"] if r["note"] else "")
    for n, lib in sorted(libs.items()):
        if isinstance(lib, str):
            report[n] = "not converted: " + lib
            continue
        if n not in kept_libs:
            report[n] = "not kept: no test that uses it passed"
            continue
        d = os.path.join(args.out, n)
        if os.path.isdir(d):
            shutil.rmtree(d)
        write_library(args.out, n, lib, report)
        note = license_note(lib["source"])
        report[n] = "kept" + (" (corrected copy)" if lib["fixed"] else "") + ("; " + note if note else "")
        if n in hidden:
            report[n] += "; {} procedures copied from other libraries private".format(len(hidden[n]))
    for h, body in helpers.items():
        d = os.path.join(args.out, h)
        os.makedirs(d, exist_ok=True)
        open(os.path.join(d, h + ".f90"), "w", encoding="utf-8", newline="\n").write(
            "! Written by sfort's Fortran backend: a module the other modules use.\n" + body)
        open(os.path.join(d, "fpm.toml"), "w", newline="\n").write(KINDS_TOML.replace("sfort_kinds", h))
    with open(os.path.join(args.out, "report.txt"), "w", newline="\n") as f:
        for n in sorted(report):
            f.write("{}\t{}\n".format(n, report[n]))
    write_readme(args.out, report)
    nt = sum(1 for k, v in report.items() if k.endswith("_test") and v.startswith("kept"))
    nl = sum(1 for k, v in report.items() if not k.endswith("_test") and v.startswith("kept"))
    print("{} of {} tests kept, {} libraries ({:.0f} s); report: {}".format(
        nt, len(codes), nl, time.time() - t0, os.path.join(args.out, "report.txt")))


if __name__ == "__main__":
    main()
