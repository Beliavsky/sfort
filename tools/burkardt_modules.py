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
  OUT/sfort_kinds/             the module of the kind dp that the others use
  OUT/report.txt               what became of each code, and why
  OUT/README.md

A code with a corrected copy (the repository of corrections) is converted
from that. Each library is converted once, in the context of its own test
(the libraries before it in its manifest, burkardt_manifests.py's, may be
USEd). Each test is checked before it is kept: built with gfortran from
the files as written in OUT, it must print what the original program
prints (but for lines with the date and time; a program whose runs differ,
from RANDOM_NUMBER without a seed, is compared with its seed fixed), and
pass gfortran's run-time checks as fpm test builds code. A library is kept
when a test that uses it is kept.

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
SFORT_OPTS = ["--implicit-typing", "--procedure-interfaces=functions", "--emit-fortran"]
GF_OPT = ["-O2", "-ffp-contract=off"]
GF_CHECK = ["-g", "-fcheck=bounds,array-temps"]
TIMEOUT = 300


def run(cmd, cwd=None):
    """(exit status, stdout, stderr) of cmd; status None for a timeout or a
    program that could not be started. (A program just linked may not
    start at once on Windows, while a virus scanner reads it: one retry.)"""
    for attempt in range(2):
        try:
            p = subprocess.run(cmd, cwd=cwd, capture_output=True, timeout=TIMEOUT, stdin=subprocess.DEVNULL)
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
    rc, _, err = run([corpus.args.sfort] + SFORT_OPTS + ["--keep-unused", "--module-name", name + "_mod"]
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
    tdir = os.path.join(corpus.src, code + "_test")
    if os.path.dirname(os.path.abspath(manifest[-1])).lower() != os.path.abspath(tdir).lower():
        return "the test is not one file in " + code + "_test"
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
    if (o1[0], masked(o1[1])) != (o2[0], masked(o2[1])):
        why = seeded_check(test_src, lib_srcs, files[:-1], corpus, work, rund)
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
    if c[0] != o1[0]:
        return "fails gfortran's run-time checks: " + first_line(c[2], "runtime error")
    return {"text": text, "helpers": helpers, "data": data, "uses": order, "fixed": fixed,
            "source": test_src}


def seeded_check(test_src, lib_srcs, lib_files, corpus, work, rund):
    """For a test whose runs differ: the test with its seed fixed, as
    converted, must print what the original with its seed fixed does; ''
    if so, else why not."""
    sd = os.path.join(work, "seeded")
    os.makedirs(sd)
    lines = open(test_src, encoding="utf-8", errors="surrogateescape", newline="").read() \
        .replace("\r\n", "\n").split("\n")
    if cm.fix_seed_lines(lines, False) == 0:
        return "the original's runs differ, not from RANDOM_NUMBER"
    seeded = os.path.join(sd, os.path.basename(test_src))
    open(seeded, "w", encoding="utf-8", errors="surrogateescape", newline="\n").write("\n".join(lines))
    fix = os.path.join(sd, cm.FIXED_SEED_NAME + ".f90")
    open(fix, "w", encoding="utf-8", newline="\n").write(cm.FIXED_SEED_SOURCE)
    gen = os.path.join(sd, "seeded_test.f90")
    opts = []
    for s in lib_srcs:
        opts += ["--library-module", lib_name(s) + "_mod=" + s]
    rc, _, err = run([corpus.args.sfort] + SFORT_OPTS + opts + lib_srcs + [fix, seeded, "-o", gen])
    if rc != 0:
        return "test with a fixed seed: sfort: " + first_line(err)
    g = corpus.args.gfortran
    new_exe, old_exe = os.path.join(sd, "new.exe"), os.path.join(sd, "old.exe")
    gd = os.path.join(sd, "gen")
    os.makedirs(gd)
    text = HELPER.sub("", open(gen, encoding="utf-8").read())
    gen2 = os.path.join(gd, "seeded_test.f90")
    open(gen2, "w", encoding="utf-8", newline="\n").write(text)
    rc, _, err = run([g] + GF_OPT + ["-J", gd] + lib_files + [gen2, "-o", new_exe], gd)
    if rc != 0:
        return "gfortran, with a fixed seed: " + first_line(err, "Error")
    od = os.path.join(sd, "orig")
    os.makedirs(od)
    rc, _, err = run([g] + GF_OPT + ["-J", od] + lib_srcs + [fix, seeded, "-o", old_exe], od)
    if rc != 0:
        return "the original with a fixed seed does not build"
    o, n = run([old_exe], rund), run([new_exe], rund)
    if (o[0], masked(o[1])) != (n[0], masked(n[1])):
        return "the output with a fixed seed differs from the original's"
    return ""


LIB_TOML = """name = "{name}"
version = "0.1.0"
license = "{license}"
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
    lic = licenses([lib["source"]])
    open(os.path.join(d, "fpm.toml"), "w", newline="\n").write(
        LIB_TOML.format(name=name, license=" AND ".join(sorted(lic)) or "see the source",
                        fortran=fortran, deps=deps))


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
    args = ap.parse_args()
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

    # Write what passed: the tests, and the libraries a kept test uses.
    kept_libs, helpers = set(), {}
    for code, r in tests.items():
        if isinstance(r, str):
            report[code + "_test"] = r
            continue
        d = os.path.join(args.out, code + "_test")
        if os.path.isdir(d):
            shutil.rmtree(d)
        os.makedirs(d)
        open(os.path.join(d, code + "_test.f90"), "w", encoding="utf-8", newline="\n").write(r["text"])
        for f in r["data"]:
            shutil.copy(f, d)
        kept_libs.update(r["uses"])
        helpers.update(r["helpers"])
        report[code + "_test"] = "kept" + (" (corrected copy)" if r["fixed"] else "")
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
    for h, body in helpers.items():
        d = os.path.join(args.out, h)
        os.makedirs(d, exist_ok=True)
        open(os.path.join(d, h + ".f90"), "w", encoding="utf-8", newline="\n").write(
            "! Written by sfort's Fortran backend: a module the other modules use.\n" + body)
        open(os.path.join(d, "fpm.toml"), "w", newline="\n").write(KINDS_TOML.replace("sfort_kinds", h))
    with open(os.path.join(args.out, "report.txt"), "w", newline="\n") as f:
        for n in sorted(report):
            f.write("{}\t{}\n".format(n, report[n]))
    nt = sum(1 for k, v in report.items() if k.endswith("_test") and v.startswith("kept"))
    nl = sum(1 for k, v in report.items() if not k.endswith("_test") and v.startswith("kept"))
    print("{} of {} tests kept, {} libraries ({:.0f} s); report: {}".format(
        nt, len(codes), nl, time.time() - t0, os.path.join(args.out, "report.txt")))


if __name__ == "__main__":
    main()
