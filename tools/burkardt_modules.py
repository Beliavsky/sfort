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
  OUT/ford.md                  the FORD project file, for documentation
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
imports it from the home instead, so the copy can be PRIVATE too; a
PRIVATE copy nothing in its library calls is left out. (After the checks:
none of this changes what a program does.) The tests, but that of
the library timestamp, do not call TIMESTAMP: their date and time lines are left out, and left out of the
original's output when the two are compared.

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
import textwrap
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
# stay calls of external procedures; a dummy it changes only sometimes is
# INTENT(INOUT) though its users' calls are not seen (compilers such as enfor
# require an INTENT on every dummy).
LIB_OPTS = ["--allow-undefined", "--intents=every"]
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
    """Output out as text without its date and time lines (the original's
    TIMESTAMP calls; the tests written have none)."""
    lines = out.decode(errors="replace").replace("\r\n", "\n").split("\n")
    return "\n".join(ln for ln in lines if not TIMESTAMP.match(ln))


CALL_TIMESTAMP = re.compile(r"^[ \t]*call\s+timestamp\s*(?:\(\s*\))?[ \t]*\n", re.I | re.M)
NAME_LIST = re.compile(r"^([ \t]*)(public\s*::|external\s*::|use\s+\w+\s*,\s*only\s*:)\s*"
                       r"((?:[^\n&]*&[ \t]*\n[ \t]*&?)*[^\n]*)\n", re.I | re.M)


def proc_block(name):
    """A pattern for the text of procedure name, with a blank line before."""
    return re.compile(r"(?:^[ \t]*\n)?^[ \t]*(?:[\w(),=* \t]+\s)?(subroutine|function)\s+" + name +
                      r"\b.*?^\s*end\s+(?:subroutine|function)\s+" + name + r"\s*\n", re.I | re.M | re.S)


def without_names(text, names):
    """Text with names left out of its PUBLIC, EXTERNAL and USE ONLY lists,
    a list left empty without its line."""
    def fix(m):
        items = [x.strip() for x in re.sub(r"&[ \t]*\n[ \t]*&?", " ", m.group(3)).split(",")]
        kept = [x for x in items if x and x.split("=>")[0].strip().lower() not in names]
        if kept == [x for x in items if x]:
            return m.group(0)
        if not kept:
            return ""
        line, out = m.group(1) + m.group(2) + " ", []
        for x in kept:
            if len(line) + len(x) > 100:
                out.append(line.rstrip() + " &")
                line = m.group(1) + "    "
            line += x + ", "
        out.append(line[:-2])
        return "\n".join(out) + "\n"
    return NAME_LIST.sub(fix, text)


def without_timestamp(text):
    """A test program's text without TIMESTAMP: its calls, the name in
    USE and PUBLIC lists, its own copy, and a module left with nothing in
    it (with the USE of it). Burkardt's tests print the date and time when
    they start and end, which says nothing about the code tested."""
    text = CALL_TIMESTAMP.sub("", text)
    text = proc_block("timestamp").sub("", text)
    text = without_names(text, {"timestamp"})
    # (A module of the test's procedures that had only TIMESTAMP.)
    for m in list(re.finditer(r"^module\s+(\w+)\s*\n(.*?)^end module \1[ \t]*\n", text, re.M | re.S)):
        body = [ln.strip().lower() for ln in m.group(2).splitlines()]
        if all(not ln or ln.startswith("!") or ln in ("contains", "private") or ln.startswith("implicit none")
               for ln in body):
            name = m.group(1)
            if re.search(r"^\s*use\s+" + name + r"\b\s*,\s*only\s*:\s*\S", text, re.I | re.M):
                continue
            text = text.replace(m.group(0), "")
            text = re.sub(r"^\s*use\s+" + name + r"\b[^\n]*\n", "", text, flags=re.I | re.M)
    return re.sub(r"\n{3,}", "\n\n", text)


def unused_copies(text, names):
    """Of names, procedures of library text, those nothing else in it
    refers to (a reference from another of them left out counts not), and
    text without them."""
    dropped = set()
    changed = True
    while changed:
        changed = False
        for x in sorted(names - dropped):
            pat = proc_block(x)
            m = pat.search(text)
            if not m:
                continue
            rest = text[:m.start()] + text[m.end():]
            code = "\n".join(ln.split("!")[0] for ln in rest.splitlines())
            if not re.search(r"\b" + x + r"\b", code, re.I):
                text = rest
                dropped.add(x)
                changed = True
    return text, dropped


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
    # (--intents=every as for the libraries, so that the test's calls know
    # their INTENTs: copies of constants passed to INOUT, a callback's.)
    rc, _, err = run([corpus.args.sfort] + SFORT_OPTS + ["--intents=every"] + opts + lib_srcs +
                     [test_src, "-o", test_out])
    if rc != 0:
        return "test: sfort: " + first_line(err)
    helpers = {}
    try:
        text = split_helpers(corpus.local_paths(open(test_out, encoding="utf-8").read()), helpers)
        if "timestamp" not in names:
            # (Not the test of TIMESTAMP itself.)
            text = without_timestamp(text)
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
    instead. A copy made private that nothing in its library calls is left
    out (unused_copies; its names in libs[n]["dropped"]). Returns {library:
    names made private}."""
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
        # (Copies nothing in the library calls: left out.)
        libs[n]["text"], libs[n]["dropped"] = unused_copies(libs[n]["text"], names)
    return hidden


# Burkardt's preface headings that compact_comments joins to their value.
PREFACE_HEADS = ("Licensing", "Modified", "Author")
PREFACE_HEAD = re.compile(r"^( *)!  (" + "|".join(PREFACE_HEADS) + r"):\s*$")
PREFACE_VALUE = re.compile(r"^ *!    (\S.*?)\s*$")
UNIT_HEAD = re.compile(r"^( *)(?:(?:pure|impure|elemental|recursive|non_recursive|module)\s+)*"
                       r"(?:subroutine|function|program)\s+(\w+)", re.I)
MODULE_HEAD = re.compile(r"^module\s+(\w+)\s*$", re.I)
# The preface sections whose items compact_lists puts on adjacent lines.
ARG_HEAD = re.compile(r"^ *!  (Input|Output|Input/output|Input/Output|Parameters|Local|Local parameters):\s*$")
ANY_HEAD = re.compile(r"^ *!  \S")
ARG_ITEM = re.compile(r"^ *!    \S")
# Burkardt's rule line at the start of a procedure: !****...****80.
RULE_LINE = re.compile(r"^ *!\*{20,}(80)?\s*$")


HEADING = re.compile(r"^!  ([A-Z][\w /()-]*):\s*(.*)$")


def ford_docs(lines):
    """Lines with each procedure's preface (the comments after its first
    statement) as FORD documentation: moved before its USE statements,
    every line !!, a blank one too (a paragraph break), as Markdown: a
    heading bold, the items of an argument section a list, the text of a
    paragraph without its indentation, lines indented further a code
    block. The lines before a module (compact_comments) are !> list items,
    the module's documentation."""
    out = []
    i = 0
    n = len(lines)
    while i < n:
        line = lines[i]
        if line.startswith("! ") and i + 1 < n and HEADING.match("!  " + line[2:]) and \
                any(MODULE_HEAD.match(lines[k]) for k in range(i + 1, min(i + 4, n))):
            # (Before a module: its documentation.)
            m = HEADING.match("!  " + line[2:])
            out.append("!> - **" + m.group(1) + ":** " + m.group(2))
            i += 1
            continue
        m = UNIT_HEAD.match(line)
        if not m or line.lstrip().lower().startswith("end"):
            out.append(line)
            i += 1
            continue
        unit_start = len(out)
        out.append(line)
        i += 1
        while out[-1].rstrip().endswith("&") and i < n:
            out.append(lines[i])
            i += 1
        # USE statements, then the preface.
        uses = []
        while i < n and re.match(r"^\s*(use|import)\b", lines[i], re.I):
            uses.append(lines[i])
            i += 1
            while uses[-1].rstrip().endswith("&") and i < n:
                uses.append(lines[i])
                i += 1
        j = i
        while j < n and (lines[j].strip() == "" or lines[j].lstrip().startswith("!")):
            j += 1
        block = lines[i:j]
        while block and block[-1].strip() == "":
            block.pop()
        while j < n and re.match(r"^\s*(use|import)\b", lines[j], re.I):
            # (USE statements after the preface: with those before it.)
            uses.append(lines[j])
            j += 1
            while uses[-1].rstrip().endswith("&") and j < n:
                uses.append(lines[j])
                j += 1
        decls = []
        moved = argument_docs(block, " ".join(out[unit_start:]), lines, j)
        if moved:
            block, decls, j = moved
        # (The summary line without the procedure's name, which FORD shows:
        # "a_log() returns ..." and "a_log(): ..." as "Returns ...".)
        for q, x in enumerate(block):
            if x.strip():
                sm = re.match(r"^(\s*)!!\s*" + re.escape(m.group(2)) + r"(?:\s*\(\s*\))?\s*:?\s+(\S)(.*)$", x, re.I)
                if sm:
                    block[q] = sm.group(1) + "!! " + sm.group(2).upper() + sm.group(3)
                break
        if any(x.lstrip().startswith("!") for x in block):
            out.extend(preface_markdown(block))
        else:
            out.extend(block)
        out.extend(uses)
        out.extend(decls)
        i = j
    return out


TYPE_WORDS = {"integer": "integer", "real": "real", "double": "real", "logical": "logical",
              "character": "character", "complex": "complex"}
ITEM_TYPE = re.compile(r"^(integer|real|logical|character|complex|double\s+precision)"
                       r"(\s*\(\s*[^()]*\))?\s+(.*)$", re.I)
ITEM_NAME = re.compile(r"([A-Za-z]\w*)(\s*\((?:[^()]|\([^()]*\))*\))?")
DECL = re.compile(r"^(\s*)((?:integer|real|logical|character|complex|type|class)\b.*?)\s*::\s*(.*)$", re.I)


def split_top(s):
    """s split at its commas outside parentheses."""
    parts, depth, cur = [], 0, ""
    for ch in s:
        if ch in "([":
            depth += 1
        elif ch in ")]":
            depth -= 1
        if ch == "," and depth == 0:
            parts.append(cur.strip())
            cur = ""
        else:
            cur += ch
    parts.append(cur.strip())
    return parts


def argument_items(block, dummies):
    """The items of the argument sections of a preface, each (names,
    direction, type, description, section heading line), and the indices
    of their lines; None if one is not of the form "TYPE NAME, ...,
    description" naming dummy arguments, or names one twice."""
    items, used, seen = [], set(), set()
    k = 0
    while k < len(block):
        m = ARG_HEAD.match(block[k])
        if not m or m.group(1).startswith("Local"):
            k += 1
            continue
        head = m.group(1).lower()
        compact = k + 1 < len(block) and block[k + 1].strip() not in ("", "!")
        used.add(k)
        q = k + 1
        paras = []
        while q < len(block) and not HEADING.match(block[q].strip()):
            x = block[q].strip()
            if x in ("", "!"):
                used.add(q)
                q += 1
                continue
            body = x[1:]
            depth = len(body) - len(body.lstrip())
            if depth != 4 and not (depth > 4 and paras and not compact and q > 0 and
                                   block[q - 1].strip() not in ("", "!")):
                return None         # (A code block, or an item indented further.)
            if compact or block[q - 1].strip() in ("", "!") or HEADING.match(block[q - 1].strip()):
                paras.append([body.strip()])
            else:
                paras[-1].append(body.strip())
            used.add(q)
            q += 1
        for para in paras:
            text = " ".join(para)
            direction = {"input": "in", "output": "out", "input/output": "inout"}.get(head)
            pm = re.match(r"^(Input/output|Input/Output|Input|Output),\s+(.*)$", text)
            if pm:
                direction = {"input": "in", "output": "out"}.get(pm.group(1).lower(), "inout")
                text = pm.group(2)
            elif head == "parameters":
                return None
            tm = ITEM_TYPE.match(text)
            if not tm:
                return None
            rest = tm.group(3)
            names = []
            while True:
                # (A name is followed by its separator: "A, the ...", not
                # the article of "a sample".)
                nm = ITEM_NAME.match(rest)
                sep = nm and re.match(r"^\s*([,.:;])\s*", rest[nm.end():])
                if not nm or nm.group(1).lower() not in dummies or not sep:
                    if not names:
                        rest = None
                    break
                names.append(nm.group(1).lower())
                rest = rest[nm.end() + sep.end():]
                if sep.group(1) != ",":
                    break
            if not names or not rest:
                return None
            desc = re.sub(r"\s+", " ", rest).strip()
            desc = re.sub(r"^(the|The)\s+", "", desc).rstrip(".").strip()
            if not desc:
                return None
            word = tm.group(1).split()[0].lower()
            items.append((names, direction, TYPE_WORDS[word], desc))
        k = q
    # (An argument described both as input and as output: one item.)
    merged = []
    for it in items:
        same = [m for m in merged if m[0] == it[0]]
        if same and {same[0][1], it[1]} == {"in", "out"}:
            m = same[0]
            merged[merged.index(m)] = (m[0], "inout", m[2], "input: " + (m[3] if m[1] == "in" else it[3]) +
                                       "; output: " + (it[3] if m[1] == "in" else m[3]))
        elif any(set(m[0]) & set(it[0]) for m in merged):
            return None
        else:
            merged.append(it)
    items = merged
    return (items, used) if items else None


def argument_docs(block, head, lines, j):
    """The preface block and the declarations after it (from lines[j]) with
    the items of its argument sections (Input:, Output:, Parameters:) moved
    to the declarations of the arguments they describe, as !! comments
    (FORD's documentation of each argument), one declaration to a line or
    to an item: (block, declarations, the index after them), or None if an
    item cannot be placed, when the sections stay as they are."""
    m = re.search(r"\b(subroutine|function)\s+(\w+)\s*\(([^)]*)\)", head, re.I)
    if not m:
        return None
    dummies = [x.strip().lower() for x in m.group(3).replace("&", " ").split(",") if x.strip()]
    # (A function's result is described under the function's name.)
    alias = {}
    if m.group(1).lower() == "function":
        res = re.search(r"\bresult\s*\(\s*(\w+)\s*\)", head[m.end():], re.I)
        fname = m.group(2).lower()
        dummies.append(fname)
        if res:
            alias[fname] = res.group(1).lower()
            dummies.append(res.group(1).lower())
    found = argument_items(block, set(dummies))
    if not found:
        return None
    items, used = found
    items = [([alias.get(nm, nm) for nm in names], dr, ty, de) for names, dr, ty, de in items]
    dummies = [alias.get(nm, nm) for nm in dummies]
    # The declarations, each with its continuation lines joined.
    decls = []
    raw = []            # (each declaration's lines as written)
    e = j
    while e < len(lines):
        x = lines[e]
        e2 = e + 1
        while x.rstrip().endswith("&") and e2 < len(lines):
            x = x.rstrip()[:-1].rstrip() + " " + lines[e2].strip()
            e2 += 1
        if not DECL.match(x):
            break
        decls.append(x)
        raw.append(lines[e:e2])
        e = e2
    # Where each documented name is declared.
    where = {}
    for d, x in enumerate(decls):
        dm = DECL.match(x)
        for ent in split_top(dm.group(3)):
            where[re.match(r"\w+", ent).group(0).lower()] = (d, ent)
    by_decl = {}
    changed = set()     # (declarations no longer as written)

    def ent_names(d):
        # (None for a declaration emptied by moving its names to another.)
        if not decls[d]:
            return []
        return [re.match(r"\w+", en).group(0).lower() for en in split_top(DECL.match(decls[d]).group(3))]

    def spec_of(d):
        return re.sub(r"\s+", "", DECL.match(decls[d]).group(2).lower())

    for it, (names, direction, typ, desc) in enumerate(items):
        if any(nm not in where for nm in names):
            return None
        ds = sorted({where[nm][0] for nm in names})
        if len(ds) > 1:
            # (Names of one item declared apart, alike: together, at the
            # first, if what their bounds use is not declared in between.)
            d0 = ds[0]
            for d in ds[1:]:
                if spec_of(d) != spec_of(d0):
                    return None
                dm = DECL.match(decls[d])
                ents = split_top(dm.group(3))
                move = [en for en in ents if re.match(r"\w+", en).group(0).lower() in names]
                between = {nm for q in range(d0, d) for nm in ent_names(q)}
                for en in move:
                    used_words = set(re.findall(r"[a-z_]\w*", en.lower()[len(re.match(r"\w+", en).group(0)):]))
                    if used_words & between:
                        return None
                keep = [en for en in ents if en not in move]
                decls[d] = dm.group(1) + dm.group(2) + " :: " + ", ".join(keep) if keep else ""
                d0m = DECL.match(decls[d0])
                decls[d0] = d0m.group(1) + d0m.group(2) + " :: " + d0m.group(3) + ", " + ", ".join(move)
                changed.update((d, d0))
                for en in move:
                    where[re.match(r"\w+", en).group(0).lower()] = (d0, en)
            ds = [d0]
        d = ds[0]
        dm = DECL.match(decls[d])
        if not dm.group(2).lower().startswith(typ):
            return None
        intent = re.search(r"intent\s*\(\s*(\w+)\s*\)", dm.group(2), re.I)
        if not intent and direction and names[0] not in alias.values():
            desc = {"in": "input", "out": "output", "inout": "input and output"}[direction] + ": " + desc
        by_decl.setdefault(d, []).append((names, desc))
    out = []
    for d, x in enumerate(decls):
        if not x:
            continue
        dm = DECL.match(x)
        ind, spec, ents = dm.group(1), dm.group(2), split_top(dm.group(3))
        if d not in by_decl:
            out.extend(raw[d] if d not in changed else wrap_decl(ind, spec, ents))
            continue
        docs = sorted(by_decl[d], key=lambda nd: min(dummies.index(nm) for nm in nd[0]))
        named = {nm for nms, _ in docs for nm in nms}
        rest = [en for en in ents if re.match(r"\w+", en).group(0).lower() not in named]
        groups = [[en for nm in nms for en in ents if re.match(r"\w+", en).group(0).lower() == nm]
                  for nms, _ in docs]
        # (A bound declared before the array that uses it: else as written.)
        order = [g for g in groups]
        names_after = []
        flat = [en for g in order for en in g]
        for a, en in enumerate(flat):
            later = {re.match(r"\w+", f).group(0).lower() for f in flat[a + 1:]}
            if set(re.findall(r"[a-z_]\w*", en.lower()[len(re.match(r"\w+", en).group(0)):])) & later:
                return None
        if rest:
            out.extend(wrap_decl(ind, spec, rest))
        for g, (nms, desc) in zip(groups, docs):
            code = wrap_decl(ind, spec, g)
            if len(code) == 1 and len(code[0]) + len(desc) + 4 <= 120:
                out.append(code[0] + " !! " + desc)
            else:
                # (After the declaration, on lines of up to 100 columns.)
                out.extend(code)
                out.extend(textwrap.wrap(desc, 100, initial_indent=ind + "!! ",
                                         subsequent_indent=ind + "!! ", break_long_words=False,
                                         break_on_hyphens=False))
    if any(len(x) > 132 for x in out if not x.lstrip().startswith("!")):
        return None
    # The block without the sections moved.
    left = [x for q, x in enumerate(block) if q not in used]
    cleaned = []
    for x in left:
        if x.strip() in ("", "!") and (not cleaned or cleaned[-1].strip() in ("", "!")):
            continue
        cleaned.append(x)
    while cleaned and cleaned[-1].strip() in ("", "!"):
        cleaned.pop()
    return cleaned, out, e


def wrap_decl(ind, spec, ents):
    """A declaration of entities ents, continued at commas past 100 columns."""
    lines = [ind + spec + " :: " + ents[0]]
    for en in ents[1:]:
        if len(lines[-1]) + len(en) + 2 > 100:
            lines[-1] += ", &"
            lines.append(ind + "    " + en)
        else:
            lines[-1] += ", " + en
    return lines


def preface_markdown(block):
    """Preface lines (ford_docs) as FORD documentation in Markdown: a
    heading a Markdown heading (a list item in bold, if its value is on its
    line);
    in an argument section each item a list item, its other lines
    indented under it; elsewhere a paragraph with a line indented
    further than the text (a formula, a figure), and all of an Example
    section, a code block keeping its layout; the rest paragraphs of text."""
    ind = ""
    for x in block:
        if x.strip():
            ind = x[:len(x) - len(x.lstrip())]
            break
    # The comment text of each line, without its "!", or None if blank.
    body = []
    for x in block:
        s = x.strip()
        body.append(None if s in ("", "!") else s[1:] if not s.startswith("!!") else s)
    out = []

    def para_end(k):
        while k < len(body) and body[k] is not None and not HEADING.match("!" + body[k]):
            k += 1
        return k

    section = ""
    k = 0
    while k < len(body):
        x = body[k]
        if x is None:
            if out and out[-1] != ind + "!!":
                out.append(ind + "!!")
            k += 1
            continue
        if x.startswith("!!"):
            out.append(ind + x)
            k += 1
            continue
        m = HEADING.match("!" + x)
        if m:
            if m.group(2):
                # (A list item, so that adjacent ones stay apart.)
                out.append(ind + "!! - **" + m.group(1) + ":** " + m.group(2))
            else:
                # (A Markdown heading, which a list may follow directly.)
                out.append(ind + "!! #### " + m.group(1) + ":")
            section = m.group(1)
            compact = ARG_HEAD.match("!" + x) is not None and k + 1 < len(body) and body[k + 1] is not None
            if compact:
                # (Items that compact_lists joined: one line each.)
                k += 1
                while k < len(body) and body[k] is not None and not HEADING.match("!" + body[k]):
                    out.append(ind + "!! - " + body[k].strip())
                    k += 1
                continue
            k += 1
            continue
        e = para_end(k)
        para = body[k:e]
        depth = [len(y) - len(y.lstrip()) for y in para]
        if ARG_HEAD.match("!  " + section + ":"):
            if depth[0] > 4 and out and out[-1] == ind + "!!":
                # (A paragraph indented under the item before it.)
                out.extend(ind + "!!   " + y.strip() for y in para)
            else:
                out.append(ind + "!! - " + para[0].strip())
                out.extend(ind + "!!   " + y.strip() for y in para[1:])
        elif section == "Example" or max(depth) > 4:
            # (A code block, after a blank line, its layout kept.)
            if out and out[-1] != ind + "!!":
                out.append(ind + "!!")
            base = min(depth)
            if section == "Example":
                base = min(base, 4)
            out.extend(ind + "!!     " + " " * (dd - base) + y.strip() for y, dd in zip(para, depth))
        else:
            out.extend(ind + "!! " + y.strip() for y in para)
        k = e
    while out and out[-1] == ind + "!!":
        out.pop()
    return out


def drop_rules(lines):
    """Lines without Burkardt's rule lines (!*****...80) and the blank line
    after each."""
    out = []
    i = 0
    while i < len(lines):
        if RULE_LINE.match(lines[i]):
            i += 1
            if i < len(lines) and lines[i].strip() == "":
                i += 1
            continue
        out.append(lines[i])
        i += 1
    return out



def compact_lists(lines):
    """Lines with the blank lines of an argument section (Input:, Output:,
    Parameters:, ...) left out, after its heading and between its items,
    where each item is one line; one blank line kept before what follows
    the section, if it had one. A section with an item of several lines,
    or a line indented further, is kept as it is."""
    out = []
    i = 0
    while i < len(lines):
        out.append(lines[i])
        if not ARG_HEAD.match(lines[i]):
            i += 1
            continue
        j = i + 1
        items = []
        ok = True
        prev_blank = True
        while j < len(lines):
            x = lines[j]
            if x.strip() == "":
                prev_blank = True
            elif ARG_ITEM.match(x) and not ANY_HEAD.match(x):
                if not prev_blank:
                    ok = False          # (An item of two lines or more.)
                items.append(x)
                prev_blank = False
            elif ANY_HEAD.match(x) or not x.lstrip().startswith("!"):
                break
            else:
                ok = False              # (Indented further, or another form.)
                prev_blank = False
            j += 1
        if not ok or not items:
            i += 1
            continue
        out.extend(items)
        if j < len(lines) and lines[j - 1].strip() == "" and lines[j].lstrip().startswith("!"):
            out.append("")
        i = j
    return out



def compact_comments(text):
    """Text with the Licensing, Modified and Author sections of Burkardt's
    procedure prefaces shortened: a section of one line ("!  Modified:", a
    blank line, "!    25 August 2021") as "!  Modified: 25 August 2021",
    the joined ones on adjacent lines; and the value most procedures of a
    module have stated once, before the module, instead (a procedure with
    another value keeps its own); and the items of argument sections on
    adjacent lines (compact_lists); without the rule lines that start
    procedures (drop_rules); as FORD documentation, each argument's at its
    declaration (ford_docs, argument_docs). Comments only, but for
    declarations of several arguments split one to a line."""
    lines = text.split("\n")
    # The sections of one line: (heading line, value line, unit, name, value).
    sections = []
    unit = None
    units = []          # (line, indentation, name)
    for i, line in enumerate(lines):
        m = UNIT_HEAD.match(line)
        if m and not line.lstrip().lower().startswith("end"):
            unit = len(units)
            units.append((i, len(m.group(1)), m.group(2)))
            continue
        m = PREFACE_HEAD.match(line)
        if not m or unit is None:
            continue
        j = i + 1
        while j < len(lines) and lines[j].strip() == "":
            j += 1
        if j >= len(lines) or not PREFACE_VALUE.match(lines[j]):
            continue
        k = j + 1
        if k < len(lines) and PREFACE_VALUE.match(lines[k]):
            continue        # (More than one line: kept as it is.)
        value = PREFACE_VALUE.match(lines[j]).group(1)
        joined = m.group(1) + "!  " + m.group(2) + ": " + value
        if len(joined) > 100:
            continue
        sections.append((i, j, unit, m.group(2), value, joined))
    # The modules, their procedures (indented 4), and what all share.
    hoist = {}          # module line -> lines before it
    drop = set()        # sections stated at the module instead
    i = 0
    while i < len(lines):
        m = MODULE_HEAD.match(lines[i])
        if not m:
            i += 1
            continue
        end = i + 1
        while end < len(lines) and not re.match(r"^end\s+module\b", lines[end], re.I):
            end += 1
        procs = [u for u, (ln, ind, _) in enumerate(units) if i < ln < end and ind == 4]
        head = []
        for name in PREFACE_HEADS:
            got = {}
            for s, sec in enumerate(sections):
                if sec[2] in procs and sec[3] == name:
                    got.setdefault(sec[2], []).append((s, sec[4]))
            # (The value most of the procedures have, each once; those
            # with another keep theirs.)
            counts = {}
            for u in procs:
                if len(got.get(u, [])) == 1:
                    counts[got[u][0][1]] = counts.get(got[u][0][1], 0) + 1
            if counts:
                value = max(counts, key=counts.get)
                if 2 * counts[value] > len(procs):
                    head.append("! " + name + ": " + value)
                    drop.update(got[u][0][0] for u in procs
                                if len(got.get(u, [])) == 1 and got[u][0][1] == value)
        if head:
            hoist[i] = head
        i = end + 1
    # The text again.
    start = {sec[0]: s for s, sec in enumerate(sections)}
    out = []
    joined = set()      # the indices in out of joined lines
    last_joined = False
    i = 0
    while i < len(lines):
        if i in hoist:
            out.extend(hoist[i])
        if i in start:
            s = start[i]
            sec = sections[s]
            if s not in drop:
                # (No blank line between it and a joined one before it.)
                k = len(out)
                while k > 0 and out[k - 1].strip() == "":
                    k -= 1
                if k > 0 and k - 1 in joined:
                    del out[k:]
                joined.add(len(out))
                out.append(sec[5])
            last_joined = True
            i = sec[1] + 1
            continue
        if lines[i].strip() != "":
            # (No blank line left between a preface and the code after it.)
            if last_joined and not lines[i].lstrip().startswith("!"):
                while out and out[-1].strip() == "":
                    out.pop()
            last_joined = False
        elif out and out[-1].strip() == "" and (last_joined or i > 0 and lines[i - 1].strip() == ""):
            i += 1
            continue
        out.append(lines[i])
        i += 1
    return "\n".join(ford_docs(compact_lists(drop_rules(out))))


def write_library(out, name, lib, report_note):
    d = os.path.join(out, name)
    os.makedirs(d, exist_ok=True)
    open(os.path.join(d, name + ".f90"), "w", encoding="utf-8", newline="\n").write(compact_comments(lib["text"]))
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
name, or r8lib, i4lib, ...), so a program can use several modules at once;
elsewhere a copy is private, or left out where the library does not call
it. The test programs do not print the date and time when they start and
end, as the originals do (that is the only difference in their output).
The backend also writes a local array or scalar that is given a value and
never changed as a named constant, writes SAVE on locals that keep a value
between calls rather than leaving it implied by their initializer, and
declares once, as a private constant of the module, a constant that several
of its procedures define alike (such as the kind `rk`). A STOP in a
procedure becomes ERROR STOP with the message printed before it (on the
standard error, ending the program with status 1 under gfortran), so that
the procedure may be PURE; an IF chain testing one variable against
constants becomes SELECT CASE. In the comments before each procedure, a
Licensing, Modified or Author section of one line is written on one line,
and the value most procedures of a module have is written once, before the
module, instead (a procedure with another value keeps its own section);
the items of an Input, Output or Parameters section, where each is one
line, are written on adjacent lines; the rule line (`!*****...80`) that
starts each procedure is left out. The comments are documentation for
[FORD](https://github.com/Fortran-FOSS-Programmers/ford): each procedure's
are `!!` lines in Markdown (sections as headings, formulas and tables as
code blocks), and those before a module `!>` lines. Each argument's
description from the Input and Output sections is a `!!` comment on its
declaration (a declaration of several arguments split, one to a line),
where every item of the sections can be placed so; else the sections stay,
as lists.

{nt} test programs and {nl} libraries are here.

## Using a module with fpm

In your fpm.toml, with this repository at `../Burkardt-Fortran-Modules`:

```toml
[dependencies]
r8lib = {{ path = "../Burkardt-Fortran-Modules/r8lib" }}
```

and in your code `use r8lib_mod`.

## Documentation

`ford ford.md` writes HTML documentation of the libraries' public
procedures in `doc/`.

## Licenses

Each library's fpm.toml gives the license its source states: most are MIT,
some GNU LGPL or GPL. These need care:

{notes}
"""


# OUT/ford.md: the FORD project file for the libraries.
FORD_PROJECT = """---
project: Burkardt Fortran Modules
summary: John Burkardt's Fortran 90 libraries, each a module.
src_dir:
{dirs}
output_dir: ./doc
display: public
source: false
graph: false
search: true
---

John Burkardt's Fortran 90 codes with every procedure in a module; see
README.md.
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
    kept = sorted(n for n, v in report.items() if not n.endswith("_test") and v.startswith("kept"))
    with open(os.path.join(out, "ford.md"), "w", encoding="utf-8", newline="\n") as f:
        f.write(FORD_PROJECT.format(dirs="\n".join("    ./" + n for n in kept)))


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
    ap.add_argument("--sfort-option", action="append", default=[],
                    help="an option added to every sfort command, as --callback-shape=assumed (repeatable)")
    ap.add_argument("--gfortran", default="gfortran")
    ap.add_argument("--work", help="directory for temporary files (default the system's)")
    ap.add_argument("--timeout", type=int, default=TIMEOUT,
                    help="seconds a program may run (default {}); more on a busy machine".format(TIMEOUT))
    args = ap.parse_args()
    SFORT_OPTS.extend(args.sfort_option)
    # (A path, not a name on PATH: absolute, as the runs are elsewhere.)
    if os.sep in args.sfort or "/" in args.sfort:
        args.sfort = os.path.abspath(args.sfort)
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

    # (Each library's and test's directory deleted once done with: their
    # executables and outputs, kept to the end, filled the disk.)
    def do_lib(n):
        w = os.path.join(work, "lib_" + n)
        os.makedirs(w)
        try:
            return n, convert_library(n, ctx[n], corpus, w)
        finally:
            shutil.rmtree(w, ignore_errors=True)

    def do_test(code):
        w = os.path.join(work, "test_" + code)
        os.makedirs(w)
        try:
            return code, check_test(code, corpus, libs, w)
        finally:
            shutil.rmtree(w, ignore_errors=True)

    t0 = time.time()
    try:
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
    finally:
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
        open(os.path.join(d, r["name"]), "w", encoding="utf-8", newline="\n").write(compact_comments(r["text"]))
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
            gone = len(lib.get("dropped", ()))
            if gone:
                report[n] += "; {} procedures copied from other libraries left out, as unused".format(gone)
            if len(hidden[n]) > gone:
                report[n] += "; {} procedures copied from other libraries private".format(len(hidden[n]) - gone)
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
