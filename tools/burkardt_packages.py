#!/usr/bin/env python3
"""fpm packages of John Burkardt's Fortran 90 codes, one per category.

The categories are the sections of a README listing the codes
([name](link) description, under "## Category"), as in
https://github.com/Beliavsky/Burkardt-Fortran-90. The codes come already
converted and checked from burkardt_modules.py's directory (--modules):
each category becomes a directory OUT/CATEGORY that is a complete fpm
package, with each code's library (module NAME_mod) and the libraries its
test uses in src/, its test program in test/, and the tests' data files in
the package's directory. A code whose test burkardt_modules.py did not
keep is left out and listed in OUT/report.txt with the reason. A library
that states no license or has another author's copyright notice is kept,
with a note in the package's README and fpm.toml (and no LICENSE file).

Usage:
  python tools/burkardt_modules.py --out MODS
  python tools/burkardt_packages.py --modules MODS --out DIR --category "Root-finding" --category "Special Functions"
  python tools/burkardt_packages.py --modules MODS --out DIR            (every category)
then, in DIR/CATEGORY, fpm test.
"""

import argparse
import os
import re
import shutil
import subprocess
import sys

ROOT = r"c:\fortran\public_domain"
DEFAULT_README = os.path.join(ROOT, "github", "Burkardt-Fortran-90", "README.md")
LICENSE_LINE = re.compile(r"distributed under the (MIT|GNU LGPL|GNU GPL) license", re.I)
USES = re.compile(r"^\s*use\s+(\w+)\s*(,|$)", re.I | re.M)
EXTERNAL = re.compile(r"^\s*[^!\n]*\bexternal\s*::", re.I | re.M)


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


def modules_report(mods):
    """burkardt_modules.py's report: directory name: what became of it."""
    rep = {}
    for line in open(os.path.join(mods, "report.txt"), encoding="utf-8"):
        name, _, why = line.rstrip("\n").partition("\t")
        rep[name] = why
    return rep


def module_file(mods, name):
    """The file of module name (NAME_mod, or a helper such as sfort_kinds)
    in mods, or None."""
    d = name[:-4] if name.lower().endswith("_mod") else name
    f = os.path.join(mods, d, d + ".f90")
    return f if os.path.isfile(f) else None


def used_files(mods, text):
    """The module files that text uses, directly or through others, those
    used first."""
    order, seen = [], set()

    def visit(t):
        for m in USES.findall(t):
            n = m[0].lower()
            if n in seen:
                continue
            seen.add(n)
            f = module_file(mods, n)
            if f:
                visit(open(f, encoding="utf-8").read())
                order.append(f)
    visit(text)
    return order


def test_file(mods, code):
    """The converted test of code in mods: NAME_test/NAME_test.f90, or in
    another directory (sgmga_test/sgmga_size_test.f90); None if none."""
    f = os.path.join(mods, code + "_test", code + "_test.f90")
    if os.path.isfile(f):
        return f
    for d in sorted(os.listdir(mods)):
        f = os.path.join(mods, d, code + "_test.f90")
        if os.path.isfile(f):
            return f
    return None


def run(cmd, cwd=None):
    try:
        p = subprocess.run(cmd, cwd=cwd, capture_output=True, stdin=subprocess.DEVNULL)
    except OSError as e:
        return None, b"", str(e).encode()
    return p.returncode, p.stdout, p.stderr


def first_line(err):
    for line in err.decode(errors="replace").splitlines():
        if line.strip():
            return line.strip()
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


def make_package(cat, codes, args, rep, report):
    """The package of category cat (codes: [(code, description)])."""
    pkg = slug(cat)
    pdir = os.path.join(args.out, pkg)
    if os.path.isdir(pdir):
        shutil.rmtree(pdir)
    os.makedirs(os.path.join(pdir, "src"))
    os.makedirs(os.path.join(pdir, "test"))
    kept, files, lic = [], [], set()
    notes = {}  # library: its license note
    for code, desc in codes:
        t = rep.get(code + "_test")
        if t is None:
            report.append((cat, code, "not in the modules (no test that builds from the collection alone)"))
            continue
        if not t.startswith("kept"):
            report.append((cat, code, "test not converted: " + t))
            continue
        tfile = test_file(args.modules, code)
        if tfile is None:
            report.append((cat, code, "the test kept is not in " + args.modules))
            continue
        tdir = os.path.dirname(tfile)
        text = open(tfile, encoding="utf-8").read()
        used = used_files(args.modules, text)
        for f in used:
            n = os.path.basename(os.path.dirname(f))
            note = rep.get(n, "")
            if "copyright notice" in note:
                notes[n] = "some of its routines are copyrighted by Shanjie Zhang and Jianming Jin " \
                           "(*Computation of Special Functions*, 1996), who permit incorporating them " \
                           "into a user program provided the copyright is acknowledged"
            elif "no license" in note:
                notes[n] = "its source states no license; ask its author before using it beyond study"
        for f in used:
            if f not in files:
                files.append(f)
                shutil.copy(f, os.path.join(pdir, "src"))
                lic.update(m.group(1).upper().replace("GNU ", "")
                           for m in LICENSE_LINE.finditer(open(f, encoding="utf-8").read()))
        shutil.copy(tfile, os.path.join(pdir, "test"))
        for f in sorted(os.listdir(tdir)):
            if not f.endswith(".f90") and os.path.isfile(os.path.join(tdir, f)):
                shutil.copy(os.path.join(tdir, f), pdir)
        fixed = "corrected" in t or "corrected" in rep.get(code, "")
        unchecked = "Not run with gfortran's run-time checks" in t
        kept.append((code, desc, fixed, unchecked))
        report.append((cat, code, "kept" + (" (corrected copy)" if fixed else "") +
                       ("; not checked with gfortran's run-time checks (too slow with them)" if unchecked else "")))
    if not kept:
        shutil.rmtree(pdir)
        return None
    # (A dummy subroutine stays EXTERNAL, called without an explicit
    # interface, which fpm's default -Werror=implicit-interface refuses.)
    fortran = ""
    if any(EXTERNAL.search(open(os.path.join(pdir, d, f), encoding="utf-8").read())
           for d in ("src", "test") for f in os.listdir(os.path.join(pdir, d))):
        fortran = ("\n[fortran]\n# (Some dummy procedures are EXTERNAL, as in the original codes.)\n"
                   "implicit-external = true\n")
    lic.discard("")
    license = "MIT" if lic <= {"MIT"} else " AND ".join(sorted(lic))
    if notes:
        license += " AND LicenseRef-see-README"
    with open(os.path.join(pdir, "fpm.toml"), "w", newline="\n") as f:
        if notes:
            f.write("# Some libraries' licenses need care: see README.md.\n")
        f.write(FPM_TOML.format(name=pkg, license=license,
                                desc="John Burkardt's Fortran 90 codes: " + cat, fortran=fortran))
    if lic <= {"MIT"} and not notes:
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
        for code, desc, fixed, unchecked in kept:
            f.write("- **" + code + "**" + ("*" if fixed else "") + ": " + desc + "\n")
            if unchecked:
                f.write("  (Its test runs for minutes with gfortran's run-time checks, as `fpm test`\n"
                        "  builds it, so it was checked without them; `fpm test --profile release`\n"
                        "  runs it quickly.)\n")
        others = sorted({os.path.basename(os.path.dirname(x)) for x in files}
                        - {c[0] for c in kept} - {"sfort_kinds"})
        if others:
            f.write("\nLibraries the tests use, also modules here: " + ", ".join(others) + ".\n")
        f.write("\nLicense: " + (", ".join(sorted(lic)) or "MIT") + ", as the sources state" +
                (", but for these:\n\n" if notes else ".\n"))
        for n in sorted(notes):
            f.write("- **" + n + "**: " + notes[n] + ".\n")
    return pdir


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--modules", required=True, help="the directory burkardt_modules.py wrote")
    ap.add_argument("--out", required=True, help="directory of the packages")
    ap.add_argument("--category", action="append", help="a category to make (default every one)")
    ap.add_argument("--readme", default=DEFAULT_README)
    ap.add_argument("--fpm-test", action="store_true", help="run fpm test in each package made")
    args = ap.parse_args()
    os.makedirs(args.out, exist_ok=True)
    rep = modules_report(args.modules)
    cats = categories(args.readme)
    if args.category:
        want = {c.lower() for c in args.category}
        cats = [c for c in cats if c[0].lower() in want]
        if len(cats) != len(want):
            sys.exit("unknown category among " + ", ".join(args.category))
    report = []
    for cat, codes in cats:
        pdir = make_package(cat, codes, args, rep, report)
        if pdir and args.fpm_test:
            rc, out, err = run(["fpm", "test"], pdir)
            report.append((cat, "(fpm test)", "passed" if rc == 0 else "failed: " + first_line(err or out)))
        kept = sum(1 for r in report if r[0] == cat and r[2].startswith("kept"))
        print("{}: {} of {} codes".format(cat, kept, len(codes)), flush=True)
    with open(os.path.join(args.out, "report.txt"), "w", newline="\n") as f:
        for cat, code, why in report:
            f.write("{}\t{}\t{}\n".format(cat, code, why))
    print("report: " + os.path.join(args.out, "report.txt"))


if __name__ == "__main__":
    main()
