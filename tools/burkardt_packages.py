#!/usr/bin/env python3
"""fpm packages of John Burkardt's Fortran 90 codes, one per category.

The categories are the sections of a README listing the codes
([name](link) description, under "## Category"), as in
https://github.com/Beliavsky/Burkardt-Fortran-90. Each category becomes a
directory OUT/CATEGORY that is a complete fpm package: each code's library
NAME.f90, written by sfort's Fortran backend as module NAME_mod
(--emit-fortran --keep-unused --module-name), in src/; its test program,
written with --library-module so that it USEs the modules, in test/; the
libraries the test links (burkardt_manifests.py lists them) as modules in
src/ too; the test's data files in the package's directory. A code with a
corrected copy (the repository of corrections) is converted from that.

Each test is checked before it is kept: the modules and the test program,
built with gfortran, must print what the original program prints, and
pass gfortran's run-time checks as fpm test builds it (but
for lines with the date and time; and a program whose own runs differ, as
one using RANDOM_NUMBER without a seed, is reported as such). A code that
fails a step is left out of the package and listed in OUT/report.txt with
the reason.

Usage:
  python tools/burkardt_packages.py --out DIR --category "Root-finding" --category "Special Functions"
  python tools/burkardt_packages.py --out DIR            (every category)
then, in DIR/CATEGORY, fpm test.
"""

import argparse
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
DEFAULT_README = os.path.join(ROOT, "github", "Burkardt-Fortran-90", "README.md")
DEFAULT_SRC = os.path.join(ROOT, "github", "Burkardt-Fortran-90-codes")
DEFAULT_FIXES = os.path.join(ROOT, "github", "Burkardt-Fortran-90-codes-changes")
DEFAULT_MANIFESTS = os.path.join(ROOT, "burkardt_manifests")

# A line that is a date and time (TIMESTAMP's, in either of its forms).
TIMESTAMP = re.compile(
    r"^\s*(\d{1,2}\s+[A-Z][a-z]+\s+\d{4}|[A-Z][a-z]+\s+\d{1,2}\s+\d{4})\s+\d{1,2}:\d{2}:\d{2}\.\d{3}\s+[AP]M\s*$",
    re.M)
LICENSE_LINE = re.compile(r"distributed under the (MIT|GNU LGPL|GNU GPL) license", re.I)
# Another author's terms, such as Zhang and Jin's in special_functions
# ("This routine is copyrighted by ..."): such codes are left out.
OTHER_NOTICE = re.compile(r"\bcopyrighted by\b", re.I)
TIMEOUT = 300


def categories(readme):
    """The categories of the README, in order: (name, [(code, description)])."""
    cats, cur = [], None
    for line in open(readme, encoding="utf-8"):
        h = re.match(r"^## (.*?)\s*$", line)
        if h:
            cur = (h.group(1), [])
            cats.append(cur)
            continue
        m = re.match(r"^\[([A-Za-z0-9_]+)\]\([^)]*\):?\s*(.*?)\s*$", line)
        if m and cur is not None:
            cur[1].append((m.group(1), m.group(2)))
    return cats


def slug(name):
    """A package name from a category's name: Root-finding -> root_finding."""
    s = re.sub(r"[^a-z0-9]+", "_", name.lower()).strip("_")
    return s if s[:1].isalpha() else "c_" + s


def corrected(path, src, fixes):
    """path, or its corrected copy (the same place in the repository of
    corrections) where there is one; and whether it is."""
    rel = os.path.relpath(path, src)
    alt = os.path.join(fixes, rel)
    return (alt, True) if os.path.isfile(alt) else (path, False)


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


def first_line(err):
    for line in err.decode(errors="replace").splitlines():
        if line.strip():
            return line.strip()
    return ""


def masked(out):
    return TIMESTAMP.sub("<time>", out.decode(errors="replace").replace("\r\n", "\n"))


def license_of(paths):
    """The licenses the sources state."""
    found = set()
    for p in paths:
        for m in LICENSE_LINE.finditer(open(p, encoding="utf-8", errors="replace").read()):
            found.add(m.group(1).upper().replace("GNU ", ""))
    return found


def license_problem(paths):
    """Why the sources cannot go in a package under the licenses above, or
    an empty string."""
    for p in paths:
        text = open(p, encoding="utf-8", errors="replace").read()
        if OTHER_NOTICE.search(text):
            return "left out: " + os.path.basename(p) + " has another author's copyright notice"
        if not LICENSE_LINE.search(text):
            return "left out: " + os.path.basename(p) + " states no license"
    return ""


def convert_code(code, manifest, args, work):
    """Code's library and test as module sources and a test program, in
    work; checked against the original. Returns (libraries [(module,
    file)], test file, data files, corrected?) or a reason (str)."""
    files = [l.strip() for l in open(manifest, encoding="utf-8") if l.strip()]
    tdir = os.path.join(args.src, code + "_test")
    tests = [f for f in files if os.path.dirname(os.path.abspath(f)).lower() == os.path.abspath(tdir).lower()]
    libs = [f for f in files if f not in tests]
    if len(tests) != 1:
        return "the test is not one file"
    srcs, fixed = [], False
    for f in files:
        g, c = corrected(f, args.src, args.fixes)
        srcs.append(g)
        fixed = fixed or c
    lib_srcs, test_src = srcs[:len(libs)], srcs[len(libs)]
    # (Each library alone, with those before it, which it may call, as
    # library modules.)
    mods = []
    for i, lib in enumerate(lib_srcs):
        name = os.path.splitext(os.path.basename(lib))[0] + "_mod"
        out = os.path.join(work, name + ".f90")
        opts = []
        for mname, _, msrc in mods:
            opts += ["--library-module", mname + "=" + msrc]
        rc, _, err = run([args.sfort, "--implicit-typing", "--procedure-interfaces=functions", "--emit-fortran", "--keep-unused", "--module-name", name]
                         + opts + [m[2] for m in mods] + [lib, "-o", out])
        if rc != 0:
            return "library " + os.path.basename(lib) + ": " + first_line(err)
        mods.append((name, out, lib))
    test_out = os.path.join(work, os.path.basename(test_src))
    opts = []
    for mname, _, msrc in mods:
        opts += ["--library-module", mname + "=" + msrc]
    rc, _, err = run([args.sfort, "--implicit-typing", "--procedure-interfaces=functions", "--emit-fortran"] + opts + lib_srcs + [test_src, "-o", test_out])
    if rc != 0:
        return "test: " + first_line(err)
    # Build both, and run them in a directory with the test's data files.
    data = [os.path.join(tdir, f) for f in os.listdir(tdir)
            if not f.endswith((".f90", ".f", ".sh", ".html", ".o", ".exe")) and f != code + "_test.txt"
            and os.path.isfile(os.path.join(tdir, f))]
    rund = os.path.join(work, "run")
    os.makedirs(rund, exist_ok=True)
    for f in data:
        shutil.copy(f, rund)
    new_exe, old_exe = os.path.join(work, "new.exe"), os.path.join(work, "old.exe")
    fl = ["-O2", "-ffp-contract=off"]
    rc, _, err = run([args.gfortran] + fl + ["-J", work] + [m[1] for m in mods] + [test_out, "-o", new_exe], work)
    if rc != 0:
        return "gfortran: " + next((l for l in err.decode(errors="replace").splitlines() if "Error" in l), first_line(err))
    odir = os.path.join(work, "orig")
    os.makedirs(odir, exist_ok=True)
    rc, _, err = run([args.gfortran] + fl + ["-J", odir] + srcs + ["-o", old_exe], odir)
    if rc != 0:
        return "the original does not build"
    o1 = run([old_exe], rund)
    o2 = run([old_exe], rund)
    n1 = run([new_exe], rund)
    if (o1[0], masked(o1[1])) != (o2[0], masked(o2[1])):
        # (Random numbers without a seed: the test with a fixed seed,
        # compare_manifests.py's, converted and compared instead.)
        why = seeded_check(test_src, lib_srcs, srcs[:len(libs)], mods, args, work, rund)
        if why:
            return why
    elif (n1[0], masked(n1[1])) != (o1[0], masked(o1[1])):
        return "the output differs from the original's"
    # (fpm test builds with run-time checks, -fcheck=bounds and the like: a
    # test that fails them fails fpm test, even where the original prints
    # the same without them.)
    chk_exe = os.path.join(work, "chk.exe")
    rc, _, err = run([args.gfortran, "-g", "-fcheck=bounds,array-temps", "-J", work] + [m[1] for m in mods]
                     + [test_out, "-o", chk_exe], work)
    if rc != 0:
        return "gfortran with run-time checks: " + first_line(err)
    c = run([chk_exe], rund)
    if c[0] != o1[0]:
        msg = next((l.strip() for l in c[2].decode(errors="replace").splitlines() if "runtime error" in l), "")
        return "fails gfortran's run-time checks (as fpm test builds it): " + msg
    return [(m[0], m[1], m[2]) for m in mods], test_out, data, fixed


def seeded_check(test_src, lib_srcs, lib_orig, mods, args, work, rund):
    """For a test whose runs differ: the test with its seed fixed, as
    converted, must print what the original with its seed fixed does; ''
    if so, else why not."""
    sd = os.path.join(work, "seeded")
    os.makedirs(sd, exist_ok=True)
    text = open(test_src, encoding="utf-8", errors="surrogateescape", newline="").read()
    lines = text.replace("\r\n", "\n").split("\n")
    if cm.fix_seed_lines(lines, False) == 0:
        return "the original's runs differ, not from RANDOM_NUMBER"
    seeded = os.path.join(sd, os.path.basename(test_src))
    with open(seeded, "w", encoding="utf-8", errors="surrogateescape", newline="\n") as f:
        f.write("\n".join(lines))
    fix = os.path.join(sd, cm.FIXED_SEED_NAME + ".f90")
    with open(fix, "w", encoding="utf-8", newline="\n") as f:
        f.write(cm.FIXED_SEED_SOURCE)
    gen = os.path.join(sd, "seeded_test.f90")
    opts = []
    for mname, _, msrc in mods:
        opts += ["--library-module", mname + "=" + msrc]
    rc, _, err = run([args.sfort, "--implicit-typing", "--procedure-interfaces=functions", "--emit-fortran"] + opts + lib_srcs + [fix, seeded, "-o", gen])
    if rc != 0:
        return "test with a fixed seed: " + first_line(err)
    fl = ["-O2", "-ffp-contract=off"]
    new_exe, old_exe = os.path.join(sd, "new.exe"), os.path.join(sd, "old.exe")
    rc, _, err = run([args.gfortran] + fl + ["-J", sd] + [m[1] for m in mods] + [gen, "-o", new_exe], sd)
    if rc != 0:
        return "gfortran, with a fixed seed: " + first_line(err)
    od = os.path.join(sd, "orig")
    os.makedirs(od, exist_ok=True)
    rc, _, err = run([args.gfortran] + fl + ["-J", od] + lib_orig + [fix, seeded, "-o", old_exe], od)
    if rc != 0:
        return "the original with a fixed seed does not build"
    o, n = run([old_exe], rund), run([new_exe], rund)
    if (o[0], masked(o[1])) != (n[0], masked(n[1])):
        return "the output with a fixed seed differs from the original's"
    return ""


FPM_TOML = """name = "{name}"
version = "0.1.0"
license = "{license}"
author = "John Burkardt"
maintainer = ""
description = "{desc}"

[build]
auto-executables = false
auto-tests = true
{fortran}
[install]
library = true
"""

MIT = """MIT License

The codes of this package are by John Burkardt, who distributes them under
the MIT license, as each source file states; they were converted to modules
by sfort (https://github.com/Beliavsky/sfort), as each file's first line
says.

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
"""


EXTERNAL = re.compile(r"^\s*[^!\n]*\bexternal\s*::", re.I | re.M)
HELPER = re.compile(r"^module (sfort_\w+)\s*$.*?^end module \1\s*$\n?", re.M | re.S)


def local_paths(text, args):
    """Text with the collection's and the corrections' directories left
    out of the paths it names (the first line's "generated by sfort from
    ..."), which are this machine's."""
    for d, label in ((args.fixes, "corrected copy of "), (args.src, "")):
        for form in {d, d.replace("\\", "/"), d.replace("/", "\\")}:
            for sep in ("\\", "/"):
                text = text.replace(form + sep, label)
    return text


def place(text, dest, helpers):
    """Text written by the backend, put in file dest without the helper
    modules it defines (sfort_kinds, ...), which each output that needs
    them has: those go in helpers (name: text), once for the package. A
    helper whose text differs from one already there is an error."""
    for m in HELPER.finditer(text):
        name, body = m.group(1), m.group(0)
        if name in helpers and helpers[name] != body:
            raise ValueError("helper module " + name + " differs between outputs")
        helpers[name] = body
    with open(dest, "w", encoding="utf-8", newline="\n") as f:
        f.write(HELPER.sub("", text))


def make_package(cat, codes, args, report):
    """The package of category cat (codes: [(code, description)])."""
    pkg = slug(cat)
    pdir = os.path.join(args.out, pkg)
    if os.path.isdir(pdir):
        shutil.rmtree(pdir)
    os.makedirs(os.path.join(pdir, "src"))
    os.makedirs(os.path.join(pdir, "test"))
    kept, origins = [], []
    modules, helpers = {}, {}
    for code, desc in codes:
        manifest = os.path.join(args.manifests, code + "_test_files.txt")
        if not os.path.isfile(os.path.join(args.src, code, code + ".f90")):
            report.append((cat, code, "no source in the collection"))
            continue
        if not os.path.isfile(manifest):
            report.append((cat, code, "no test program that builds from the collection alone"))
            continue
        work = tempfile.mkdtemp(prefix="bfp_" + code + "_")
        try:
            r = convert_code(code, manifest, args, work)
            if isinstance(r, str):
                report.append((cat, code, r))
                continue
            mods, test_out, data, fixed = r
            why = license_problem([m[2] for m in mods if m[0] not in modules])
            if why:
                report.append((cat, code, why))
                continue
            trial = dict(helpers)
            try:
                for mname, mfile, msrc in mods:
                    if mname not in modules:
                        place(local_paths(open(mfile, encoding="utf-8").read(), args),
                              os.path.join(pdir, "src", mname + ".f90"), trial)
                place(local_paths(open(test_out, encoding="utf-8").read(), args),
                      os.path.join(pdir, "test", os.path.basename(test_out)), trial)
            except ValueError as e:
                report.append((cat, code, str(e)))
                continue
            helpers = trial
            for mname, _, msrc in mods:
                modules.setdefault(mname, msrc)
            for f in data:
                shutil.copy(f, pdir)
            kept.append((code, desc, fixed))
            origins += [m[2] for m in mods]
            report.append((cat, code, "kept" + (" (corrected copy)" if fixed else "")))
        finally:
            shutil.rmtree(work, ignore_errors=True)
    if not kept:
        shutil.rmtree(pdir)
        return None
    for name, body in helpers.items():
        with open(os.path.join(pdir, "src", name + ".f90"), "w", encoding="utf-8", newline="\n") as f:
            f.write("! Written by sfort's Fortran backend: a module the other modules use.\n" + body)
    lic = license_of(origins)
    # (A dummy subroutine stays EXTERNAL, called without an explicit
    # interface, which fpm's default -Werror=implicit-interface refuses; a
    # dummy function gets an interface, --procedure-interfaces=functions.)
    fortran = ""
    if any(EXTERNAL.search(open(os.path.join(pdir, d, f), encoding="utf-8").read())
           for d in ("src", "test") for f in os.listdir(os.path.join(pdir, d))):
        fortran = ("\n[fortran]\n# (Some dummy procedures are EXTERNAL, as in the original codes.)\n"
                   "implicit-external = true\n")
    with open(os.path.join(pdir, "fpm.toml"), "w", newline="\n") as f:
        f.write(FPM_TOML.format(name=pkg, license="MIT" if lic <= {"MIT"} else " AND ".join(sorted(lic)),
                                desc="John Burkardt's Fortran 90 codes: " + cat, fortran=fortran))
    if lic <= {"MIT"}:
        with open(os.path.join(pdir, "LICENSE"), "w", newline="\n") as f:
            f.write(MIT)
    with open(os.path.join(pdir, "README.md"), "w", newline="\n") as f:
        f.write("# " + cat + "\n\n")
        f.write("John Burkardt's Fortran 90 codes on " + cat.lower() + ", as an fpm package: each code's\n"
                "procedures are a module NAME_mod in `src/`, and its test program is in `test/`\n"
                "(`fpm test` runs them all). They were written from his codes "
                "([site](https://people.sc.fsu.edu/~jburkardt/f_src/f_src.html)) by\n"
                "[sfort](https://github.com/Beliavsky/sfort)'s Fortran backend; codes marked * from\n"
                "the [corrected copies](https://github.com/Beliavsky/Burkardt-Fortran-90-codes-changes).\n"
                "Each test prints what the original program does. This is not an official\n"
                "distribution of his codes.\n\n")
        for code, desc, fixed in kept:
            f.write("- **" + code + "**" + ("*" if fixed else "") + ": " + desc + "\n")
        others = sorted(set(modules) - {c + "_mod" for c, _, _ in kept})
        if others:
            f.write("\nLibraries the tests use, also modules here: " + ", ".join(others) + ".\n")
        f.write("\nLicense: " + ", ".join(sorted(lic)) + ", as the sources state.\n")
    return pdir


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--out", required=True, help="directory of the packages")
    ap.add_argument("--category", action="append", help="a category to make (default every one)")
    ap.add_argument("--readme", default=DEFAULT_README)
    ap.add_argument("--src", default=DEFAULT_SRC)
    ap.add_argument("--fixes", default=DEFAULT_FIXES)
    ap.add_argument("--manifests", default=DEFAULT_MANIFESTS)
    ap.add_argument("--sfort", default="sfort")
    ap.add_argument("--gfortran", default="gfortran")
    ap.add_argument("--fpm-test", action="store_true", help="run fpm test in each package made")
    args = ap.parse_args()
    os.makedirs(args.out, exist_ok=True)
    cats = categories(args.readme)
    if args.category:
        want = {c.lower() for c in args.category}
        cats = [c for c in cats if c[0].lower() in want]
        if len(cats) != len(want):
            sys.exit("unknown category among " + ", ".join(args.category))
    report = []
    for cat, codes in cats:
        pdir = make_package(cat, codes, args, report)
        if pdir and args.fpm_test:
            rc, out, err = run(["fpm", "test"], pdir)
            report.append((cat, "(fpm test)", "passed" if rc == 0 else "failed: " + first_line(err or out)))
        kept = sum(1 for r in report if r[0] == cat and r[2].startswith("kept"))
        print("{}: {} of {} codes".format(cat, kept, len(codes)))
    with open(os.path.join(args.out, "report.txt"), "w", newline="\n") as f:
        for cat, code, why in report:
            f.write("{}\t{}\t{}\n".format(cat, code, why))
    print("report: " + os.path.join(args.out, "report.txt"))


if __name__ == "__main__":
    main()
