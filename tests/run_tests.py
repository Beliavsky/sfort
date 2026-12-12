#!/usr/bin/env python3
"""Run sfort's test suite.

tests/programs/*.f90  Valid programs. gfortran is the oracle: sfort's standard
                      output and exit status must match the gfortran-compiled
                      program exactly (line endings are normalized to LF).
                      Where older gfortran versions get a test wrong, or
                      gfortran cannot compile it (a feature it lacks, checked
                      with another compiler), name.out holds the correct
                      output, and sfort must print it and exit with status 0.
tests/errors/*.f90    Programs sfort must reject or stop with an error. Each file
                      states its expectations in comments:
                          ! EXPECT-EXIT: 2
                          ! EXPECT-STDERR: name.f90:5:9: error: INTEGER overflow
                      EXPECT-STDERR is compared with the first line sfort writes
                      to standard error. sfort runs with the test's directory as
                      its working directory, so messages name the bare file.
tests/multi/NAME/     Programs of several files: ORDER lists them in compilation
                      order. Without an EXPECT file the output must match
                      gfortran's; with one ("EXIT: n" and "STDERR: first line")
                      sfort must stop that way. sfort also runs with
                      "@ORDER" (ORDER as a list of files), which must give the
                      same result. An ARGS file replaces sfort's arguments; one with
                      a backslash in a path runs only on Windows. GFORTRAN_ARGS
                      holds options gfortran needs too (-D, -I, ...). PREBUILD
                      lists sources compiled by "gfortran -c" before sfort
                      runs (modules it reads from .mod files).
tests/repl/*.in       REPL sessions: the input is given to "sfort --nologo
                      --prompt ''"; its standard output and error must equal
                      name.out and name.err (an absent .err means none);
                      times printed by .time are not compared.

docs/feature-status.md  Every test it names must exist (tools/feature_status.py
                      --check), unless -k is given.
tools/stale_refs.py   No assignment to an element of a growing table whose
                      value may grow the table (--check), unless -k is given.

Usage: python tests/run_tests.py [--sfort PATH] [--gfortran PATH] [-k TEXT] [-v]
"""
import argparse
import glob
import os
import re
import subprocess
import sys
import tempfile
import time

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
TIMEOUT = 60


def find_sfort():
    names = ["sfort.exe", "sfort"]
    found = []
    for name in names:
        found += glob.glob(os.path.join(ROOT, "build", "*", "app", name))
    if not found:
        sys.exit("sfort executable not found under build/; run 'fpm build' or pass --sfort")
    return max(found, key=os.path.getmtime)


CR = chr(13)
LF = chr(10)


class Progress:
    """A progress line on standard error: rewritten in place on a terminal,
    otherwise a line every 50 tests (as in CI logs)."""

    def __init__(self):
        self.total = 0
        self.done = 0
        self.tty = sys.stderr.isatty()

    def step(self, name):
        self.done += 1
        if self.tty:
            width = 30
            filled = width * self.done // max(self.total, 1)
            line = "[{}{}] {}/{} {}".format("#" * filled, "." * (width - filled), self.done, self.total, name)
            sys.stderr.write(CR + line[:79].ljust(79))
            sys.stderr.flush()
        elif self.done % 50 == 0 or self.done == self.total:
            sys.stderr.write("{}/{} tests run".format(self.done, self.total) + LF)
            sys.stderr.flush()

    def finish(self):
        if self.tty and self.done:
            sys.stderr.write(CR + " " * 79 + CR)
            sys.stderr.flush()


PROGRESS = Progress()


def run(cmd, cwd, stdin_data=b""):
    try:
        p = subprocess.run(cmd, cwd=cwd, capture_output=True, timeout=TIMEOUT, input=stdin_data)
    except subprocess.TimeoutExpired:
        return None, b"", b"timeout"
    return p.returncode, p.stdout, p.stderr


def normalize(data):
    return data.replace(b"\r\n", b"\n")


def sfort_options(path):
    """Options from a "! SFORT-OPTIONS: ..." comment in the test."""
    text = open(path, encoding="utf-8").read()
    m = re.search(r"^! SFORT-OPTIONS: (.*?)\s*$", text, re.M)
    return m.group(1).split() if m else []


def gfortran_options(path):
    """The preprocessor, source-form and -fwrapv options among a test's
    SFORT-OPTIONS, which gfortran takes too (and for --complex-as-real,
    -fallow-argument-mismatch)."""
    opts = sfort_options(path)
    # (--complex-as-real: gfortran passes the arrays by address anyway.)
    extra = ["-fallow-argument-mismatch", "-w"] if "--complex-as-real" in opts else []
    return [o for o in opts if o == "-cpp" or o[:2] in ("-D", "-U", "-I") or
            o in ("-ffixed-form", "-ffree-form", "-fwrapv") or o.startswith("-ffixed-line-length-")] + extra


def program_tests(args, sfort, workdir):
    failures = []
    files = sorted(glob.glob(os.path.join(HERE, "programs", "*.f90")))
    for path in files:
        name = os.path.basename(path)
        if args.k and args.k not in name:
            continue
        PROGRESS.step(name)
        # A program that reads standard input gets name.in, if present.
        stdin_data = b""
        if os.path.exists(path[:-4] + ".in"):
            with open(path[:-4] + ".in", "rb") as f:
                stdin_data = f.read()
        if os.path.exists(path[:-4] + ".out"):
            # Output recorded from a gfortran without the bug that older
            # versions have here (the test's first comment says which).
            g_rc = 0
            g_out = open(path[:-4] + ".out", "rb").read()
        else:
            exe = os.path.join(workdir, name[:-4] + ".exe")
            rc, out, err = run([args.gfortran, "-fcoarray=single"] + gfortran_options(path) + ["-o", exe, path], workdir)
            if rc != 0:
                failures.append((name, "gfortran failed to compile it:\n" + err.decode(errors="replace")))
                continue
            g_rc, g_out, _ = run([exe], workdir, stdin_data)
        s_rc, s_out, s_err = run([sfort] + sfort_options(path) + [name], os.path.dirname(path), stdin_data)
        if s_rc != g_rc or normalize(s_out) != normalize(g_out):
            detail = "exit status: sfort {} gfortran {}\n".format(s_rc, g_rc)
            if normalize(s_out) != normalize(g_out):
                detail += first_difference(normalize(s_out), normalize(g_out))
            if s_err:
                detail += "sfort stderr: " + s_err.decode(errors="replace").strip() + "\n"
            failures.append((name, detail))
        elif args.v:
            print("PASS", name)
    return len(files) if not args.k else sum(args.k in os.path.basename(f) for f in files), failures


def backend_tests(args, sfort, workdir):
    """--backend fortran: each program test built with "sfort --compile" (the
    Fortran backend, then gfortran) must print what the gfortran-compiled
    original prints, or for a test with a .out file (gfortran cannot build
    the original, or gets it wrong) what that holds. Also counts the units the backend
    translated and those it copied as written. A test with a
    "! BACKEND-SKIP: reason" comment (a feature that neither gfortran nor
    the backend's translation has yet) is skipped, and listed."""
    failures = []
    skipped = []
    counts = {"translated": 0, "copied": 0}
    reasons = {}
    files = sorted(glob.glob(os.path.join(HERE, "programs", "*.f90")))
    n = 0
    for path in files:
        name = os.path.basename(path)
        if args.k and args.k not in name:
            continue
        PROGRESS.step(name)
        m = re.search(r"^! BACKEND-SKIP: (.*?)\s*$", open(path, encoding="utf-8").read(), re.M)
        if m:
            skipped.append((name, m.group(1)))
            continue
        n += 1
        stdin_data = b""
        if os.path.exists(path[:-4] + ".in"):
            with open(path[:-4] + ".in", "rb") as f:
                stdin_data = f.read()
        if os.path.exists(path[:-4] + ".out"):
            # gfortran cannot build the original (or gets it wrong): the
            # backend must translate it into Fortran that gfortran gets right.
            g_rc = 0
            g_out = open(path[:-4] + ".out", "rb").read()
        else:
            exe = os.path.join(workdir, name[:-4] + ".exe")
            rc, out, err = run([args.gfortran, "-fcoarray=single"] + gfortran_options(path) + ["-o", exe, path], workdir)
            if rc != 0:
                failures.append((name, "gfortran failed to compile it:\n" + err.decode(errors="replace")))
                continue
            g_rc, g_out, _ = run([exe], workdir, stdin_data)
        bexe = os.path.join(workdir, name[:-4] + "_sfort.exe")
        # (Built as the original is, without optimization: results of the
        # math library can differ in the last bit between -O0 and -O2.)
        os.environ["SFORT_FC_FLAGS"] = "-O0"
        rc, out, err = run([sfort] + sfort_options(path) + args.backend_flags.split() +
                           ["--compile", "--verbose", name, "-o", bexe],
                           os.path.dirname(path))
        for line in normalize(err).decode(errors="replace").splitlines():
            word = line.split(" ", 1)[0]
            if word in counts:
                counts[word] += 1
                if word == "copied":
                    why = line.split(": ", 1)[1] if ": " in line else line
                    why = re.sub(r" \(line \d+\)$", "", why)
                    if not why.startswith("intrinsic "):
                        why = re.sub(r'"[^"]*"', '"..."', why)
                    reasons[why] = reasons.get(why, 0) + 1
        if rc != 0:
            failures.append((name, "sfort --compile failed (exit {}):\n".format(rc) +
                             err.decode(errors="replace")[-2000:]))
            continue
        s_rc, s_out, s_err = run([bexe], os.path.dirname(path), stdin_data)
        # (Executables are removed as the run goes, to keep its disk use small.)
        for e in (bexe, os.path.join(workdir, name[:-4] + ".exe")):
            try:
                os.remove(e)
            except OSError:
                pass  # (still locked, by a virus scanner say: the directory goes at the end)
        if s_rc != g_rc or normalize(s_out) != normalize(g_out):
            detail = "exit status: compiled {} gfortran {}\n".format(s_rc, g_rc)
            if normalize(s_out) != normalize(g_out):
                detail += first_difference(normalize(s_out), normalize(g_out))
            failures.append((name, detail))
        elif args.v:
            print("PASS", name)
    return n, failures, counts, reasons, skipped


def first_difference(got, want):
    g = got.split(b"\n")
    w = want.split(b"\n")
    for i in range(max(len(g), len(w))):
        a = g[i] if i < len(g) else b"<missing>"
        b = w[i] if i < len(w) else b"<missing>"
        if a != b:
            return "line {}:\n  sfort:    {!r}\n  gfortran: {!r}\n".format(i + 1, a, b)
    return ""


def error_tests(args, sfort):
    failures = []
    files = sorted(glob.glob(os.path.join(HERE, "errors", "*.f90")))
    count = 0
    for path in files:
        name = os.path.basename(path)
        if args.k and args.k not in name:
            continue
        count += 1
        PROGRESS.step(name)
        text = open(path, encoding="utf-8").read()
        m_exit = re.search(r"^! EXPECT-EXIT: (\d+)\s*$", text, re.M)
        m_err = re.search(r"^! EXPECT-STDERR: (.*?)\s*$", text, re.M)
        if not m_exit or not m_err:
            failures.append((name, "missing EXPECT-EXIT or EXPECT-STDERR comment"))
            continue
        rc, out, err = run([sfort] + sfort_options(path) + [name], os.path.dirname(path))
        first = normalize(err).decode(errors="replace").split("\n")[0]
        if rc != int(m_exit.group(1)) or first != m_err.group(1):
            failures.append((name, "expected exit {} and\n  {}\ngot exit {} and\n  {}\n".format(
                m_exit.group(1), m_err.group(1), rc, first)))
        elif args.v:
            print("PASS", name)
    return count, failures


def multi_tests(args, sfort, workdir):
    failures = []
    dirs = sorted(d for d in glob.glob(os.path.join(HERE, "multi", "*")) if os.path.isdir(d))
    count = 0
    for d in dirs:
        name = "multi/" + os.path.basename(d)
        if args.k and args.k not in name:
            continue
        count += 1
        PROGRESS.step(name)
        order = os.path.join(d, "ORDER")
        files = open(order, encoding="utf-8").read().split() if os.path.exists(order) else []
        # PREBUILD: sources compiled by "gfortran -c" first (modules sfort
        # reads from their .mod files and links from their .o files); what
        # that makes is removed at the end.
        prebuild = os.path.join(d, "PREBUILD")
        made = []
        if os.path.exists(prebuild):
            before = set(os.listdir(d))
            for src in open(prebuild, encoding="utf-8").read().split():
                run([args.gfortran, "-c", src], d)
            made = [f for f in os.listdir(d) if f not in before]
        args_file = os.path.join(d, "ARGS")
        if os.path.exists(args_file):
            sargs = open(args_file, encoding="utf-8").read().split()
            # A path with a backslash is a Windows path: tested only there.
            if any("\\" in a for a in sargs) and os.name != "nt":
                count -= 1
                continue
            s_rc, s_out, s_err = run([sfort] + sargs, d)
        else:
            s_rc, s_out, s_err = run([sfort] + files, d)
            # The same files given as a list (@ORDER) must behave the same.
            m_rc, m_out, m_err = run([sfort, "@ORDER"], d)
            if (m_rc, normalize(m_out), normalize(m_err)) != (s_rc, normalize(s_out), normalize(s_err)):
                failures.append((name, "sfort @ORDER differs from sfort with the files:\n" +
                                 normalize(m_err).decode(errors="replace")))
                continue
        for f in made:
            try:
                os.remove(os.path.join(d, f))
            except OSError:
                pass
        expect = os.path.join(d, "EXPECT")
        if os.path.exists(expect):
            text = open(expect, encoding="utf-8").read()
            m_exit = re.search(r"^EXIT: (\d+)\s*$", text, re.M)
            m_err = re.search(r"^STDERR: (.*?)\s*$", text, re.M)
            first = normalize(s_err).decode(errors="replace").split("\n")[0]
            if s_rc != int(m_exit.group(1)) or first != m_err.group(1):
                failures.append((name, "expected exit {} and\n  {}\ngot exit {} and\n  {}\n".format(
                    m_exit.group(1), m_err.group(1), s_rc, first)))
            elif args.v:
                print("PASS", name)
            continue
        exe = os.path.join(workdir, os.path.basename(d) + ".exe")
        # (GFORTRAN_ARGS: options gfortran needs too, such as -D and -I.)
        gargs = os.path.join(d, "GFORTRAN_ARGS")
        extra = open(gargs, encoding="utf-8").read().split() if os.path.exists(gargs) else []
        rc, out, err = run([args.gfortran, "-fcoarray=single", "-J", workdir] + extra + ["-o", exe] + files, d)
        if rc != 0:
            failures.append((name, "gfortran failed to compile it:\n" + err.decode(errors="replace")))
            continue
        g_rc, g_out, _ = run([exe], workdir)
        if s_rc != g_rc or normalize(s_out) != normalize(g_out):
            detail = "exit status: sfort {} gfortran {}\n".format(s_rc, g_rc)
            detail += first_difference(normalize(s_out), normalize(g_out))
            if s_err:
                detail += "sfort stderr: " + s_err.decode(errors="replace").strip() + "\n"
            failures.append((name, detail))
        elif args.v:
            print("PASS", name)
    return count, failures


def repl_tests(args, sfort, workdir):
    failures = []
    files = sorted(glob.glob(os.path.join(HERE, "repl", "*.in")))
    count = 0
    for path in files:
        name = os.path.basename(path)
        if args.k and args.k not in name:
            continue
        count += 1
        PROGRESS.step(name)
        base = path[:-3]
        session = open(path, "rb").read()
        expected_out = normalize(open(base + ".out", "rb").read()) if os.path.exists(base + ".out") else b""
        expected_err = normalize(open(base + ".err", "rb").read()) if os.path.exists(base + ".err") else b""
        rc, out, err = run([sfort, "--nologo", "--prompt", ""] + sfort_options(path), workdir, session)
        # Times from .time vary: each is compared as "T s".
        out = re.sub(rb"\d+\.\d{6} s", b"T s", normalize(out))
        err = normalize(err)
        expected_out = re.sub(rb"\d+\.\d{6} s", b"T s", expected_out)
        if rc != 0 or out != expected_out or err != expected_err:
            detail = "exit status {}\n".format(rc)
            if out != expected_out:
                detail += "stdout:\n" + out.decode(errors="replace") + "expected:\n" + \
                    expected_out.decode(errors="replace")
            if err != expected_err:
                detail += "stderr:\n" + err.decode(errors="replace") + "expected:\n" + \
                    expected_err.decode(errors="replace")
            failures.append((name, detail))
        elif args.v:
            print("PASS", name)
    return count, failures


def count_tests(args):
    """The number of tests that will run, for the progress line."""
    names = [os.path.basename(p) for p in glob.glob(os.path.join(HERE, "programs", "*.f90"))]
    names += [os.path.basename(p) for p in glob.glob(os.path.join(HERE, "errors", "*.f90"))]
    names += [os.path.basename(p) for p in glob.glob(os.path.join(HERE, "repl", "*.in"))]
    names += ["multi/" + os.path.basename(d) for d in glob.glob(os.path.join(HERE, "multi", "*")) if os.path.isdir(d)]
    return sum(1 for n in names if not args.k or args.k in n)


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--sfort", help="sfort executable (default: newest under build/)")
    parser.add_argument("--gfortran", default="gfortran", help="gfortran command (default: gfortran)")
    parser.add_argument("-k", help="only run tests whose file name contains this text")
    parser.add_argument("-v", action="store_true", help="list passing tests too")
    parser.add_argument("--backend", choices=["fortran"],
                        help="build the program tests with this backend (sfort --compile) instead")
    parser.add_argument("--backend-flags", default="",
                        help='more sfort options for --backend, as one string (say "--specifics")')
    args = parser.parse_args()
    start = time.time()
    sfort = os.path.abspath(args.sfort) if args.sfort else find_sfort()
    if args.backend:
        PROGRESS.total = count_tests(args)
        with tempfile.TemporaryDirectory() as workdir:
            n, failures, counts, reasons, skipped = backend_tests(args, sfort, workdir)
        PROGRESS.finish()
        for name, detail in failures:
            print("FAIL", name)
            print("  " + detail.replace("\n", "\n  ").rstrip())
        print("Units: {} translated, {} copied as written".format(counts["translated"], counts["copied"]))
        for why, k in sorted(reasons.items(), key=lambda x: -x[1])[:25]:
            print("  {:4d}  {}".format(k, why))
        for name, why in skipped:
            print("SKIP {}: {}".format(name, why))
        print("{} passed, {} failed ({} program tests with the {} backend{})".format(
            n - len(failures), len(failures), n, args.backend,
            ", {} skipped".format(len(skipped)) if skipped else ""))
        sys.exit(1 if failures else 0)
    PROGRESS.total = count_tests(args)
    with tempfile.TemporaryDirectory() as workdir:
        n1, f1 = program_tests(args, sfort, workdir)
    n2, f2 = error_tests(args, sfort)
    with tempfile.TemporaryDirectory() as workdir:
        n3, f3 = repl_tests(args, sfort, workdir)
    with tempfile.TemporaryDirectory() as workdir:
        n4, f4 = multi_tests(args, sfort, workdir)
    PROGRESS.finish()
    for name, detail in f1 + f2 + f3 + f4:
        print("FAIL", name)
        print("  " + detail.replace("\n", "\n  ").rstrip())
    total = n1 + n2 + n3 + n4
    failed = len(f1) + len(f2) + len(f3) + len(f4)
    # The feature checklist must name tests that exist, and the list of
    # unsupported features generated from it must be up to date.
    if not args.k:
        rc, out, _ = run([sys.executable, os.path.join(ROOT, "tools", "feature_status.py"), "--check"], ROOT)
        total += 1
        if rc != 0:
            failed += 1
            print("FAIL docs/feature-status.md")
            print("  " + normalize(out).decode(errors="replace").strip().replace("\n", "\n  "))
        # No assignment to an element of a table whose value may grow the
        # table (the value would be stored into the freed array).
        rc, out, _ = run([sys.executable, os.path.join(ROOT, "tools", "stale_refs.py"), "--check"], ROOT)
        total += 1
        if rc != 0:
            failed += 1
            print("FAIL tools/stale_refs.py")
            print("  " + normalize(out).decode(errors="replace").strip().replace("\n", "\n  "))
    print("{} passed, {} failed ({} program tests, {} error tests, {} REPL sessions, {} multi-file programs{})".format(
        total - failed, failed, n1, n2, n3, n4, "" if args.k else ", the feature checklist and tools/stale_refs.py"))
    end = time.time()
    elapsed = end - start
    t0, t1 = time.localtime(start), time.localtime(end)
    # (The date once when the run starts and ends on the same day.)
    if t0[:3] == t1[:3]:
        when = "{} {} to {}".format(time.strftime("%Y-%m-%d", t0), time.strftime("%H:%M:%S", t0),
                                    time.strftime("%H:%M:%S", t1))
    else:
        when = "{} to {}".format(time.strftime("%Y-%m-%d %H:%M:%S", t0), time.strftime("%Y-%m-%d %H:%M:%S", t1))
    print("Ran {}; elapsed time {}:{:04.1f} ({:.1f} s)".format(when, int(elapsed // 60), elapsed % 60, elapsed))
    sys.exit(1 if failed else 0)


if __name__ == "__main__":
    main()
