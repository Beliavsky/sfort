#!/usr/bin/env python3
"""Run sfort's test suite.

tests/programs/*.f90  Valid programs. gfortran is the oracle: sfort's standard
                      output and exit status must match the gfortran-compiled
                      program exactly (line endings are normalized to LF).
                      Where older gfortran versions get a test wrong, or
                      gfortran cannot compile it (a feature it lacks, checked
                      with another compiler), name.out holds the correct
                      output, and sfort must print it and exit with status 0.
                      What the Fortran backend writes (sfort --emit-fortran)
                      is checked where a test says so: each
                          ! EMIT-CONTAINS: text
                          ! EMIT-LACKS: text
                      must be in it, or not, after leading blanks are taken
                      from each of its lines (and without those comments).
tests/errors/*.f90    Programs sfort must reject or stop with an error. Each file
                      states its expectations in comments:
                          ! EXPECT-EXIT: 2
                          ! EXPECT-STDERR: name.f90:5:9: error: INTEGER overflow
                      EXPECT-STDERR is compared with the first line sfort writes
                      to standard error. sfort runs with the test's directory as
                      its working directory, so messages name the bare file.
                      EMIT-CONTAINS and EMIT-LACKS lines are checked as for
                      program tests (with --partial, say, which writes Fortran
                      for what sfort can translate of a program it rejects).
tests/sfix/*.f90, *.f Tests of sfix, which rewrites source: the options come from
                      a "! SFIX-OPTIONS: ..." comment (or "C SFIX-OPTIONS:" in
                      fixed form), and sfix's output must be name.expected byte
                      for byte (line endings normalized). Where the file has a
                      main program, the original and the result, each built
                      with gfortran, must also print the same.
tests/multi/NAME/     Programs of several files: ORDER lists them in compilation
                      order. Without an EXPECT file the output must match
                      gfortran's; with one ("EXIT: n" and "STDERR: first line")
                      sfort must stop that way. sfort also runs with
                      "@ORDER" (ORDER as a list of files), which must give the
                      same result. An ARGS file replaces sfort's arguments; one with
                      a backslash in a path runs only on Windows. GFORTRAN_ARGS
                      holds options gfortran needs too (-D, -I, ...). PREBUILD
                      lists sources compiled by "gfortran -c" before sfort
                      runs (modules it reads from .mod files). A RUN file
                      names the executable that ARGS build (sfort --compile
                      ... -o NAME): its output is compared instead of
                      sfort's (as with C sources, file.c). An OUTPUT file
                      names a file that sfort's standard output (with
                      ARGS) must equal, as for --c-interfaces. A LIBRARY file
                      (lines "MODULE FILE") also tests the Fortran backend
                      writing each such FILE alone as module MODULE
                      (--emit-fortran --keep-unused --module-name), then the
                      program with --library-module MODULE=FILE: built with
                      gfortran, it must print what the original does
                      (LIBRARY_OPTIONS: backend options for both runs). EMIT
                      lines "LIBRARY|PROGRAM CONTAINS|LACKS: text" check the
                      text written for the libraries or the program.
tests/repl/*.in       REPL sessions: the input is given to "sfort --nologo
                      --prompt ''"; its standard output and error must equal
                      name.out and name.err (an absent .err means none);
                      times printed by .time are not compared.

docs/feature-status.md  Every test it names must exist (tools/feature_status.py
                      --check), unless -k is given.
tools/stale_refs.py   No assignment to an element of a growing table whose
                      value may grow the table (--check), unless -k is given.
tools/stamp_build.py  src/sf_build_info.f90 is as committed, with fpm.toml's
                      version and no stamp (--check), unless -k is given.
src/sf_ast.f90        Each node kind (N_...) has a number of its own, unless -k
                      is given.

Tests run in parallel (-j, by default one per processor), each with a work
directory of its own for what gfortran makes; a command counts as hung after
60 s (180 s when tests run in parallel). sfort runs in the test's own
directory, so the tests that open, inquire about or run files (OPEN, INQUIRE,
EXECUTE_COMMAND_LINE) run one at a time, in one lane beside the others.

--backend fortran --fc COMPILER builds with another compiler (sfort --compile
--fc): each program test's translation must then print what the original
built with that compiler prints. A test the compiler cannot build is
skipped, as is one listed in tests/backend_skip_FAMILY.txt (intel for ifx
and ifort, flang): a bug of that compiler.

Usage: python tests/run_tests.py [--sfort PATH] [--gfortran PATH] [-k TEXT] [-j N] [-v]
"""
import argparse
import concurrent.futures
import glob
import os
import re
import shutil
import subprocess
import sys
import tempfile
import threading
import time

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
# Seconds a command may run before it counts as hung: longer when tests run
# in parallel and compete for the processors (main sets it).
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
    otherwise a line every 50 tests (as in CI logs). Tests finish in any
    order, from several threads."""

    def __init__(self):
        self.total = 0
        self.done = 0
        self.tty = sys.stderr.isatty()
        self.lock = threading.Lock()

    def step(self, name):
        with self.lock:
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


def find_sfix(sfort):
    """sfix, next to sfort."""
    d = os.path.dirname(sfort)
    for name in ["sfix.exe", "sfix"]:
        if os.path.exists(os.path.join(d, name)):
            return os.path.join(d, name)
    return None


def sfix_test(args, sfort, workdir, path):
    """One sfix test: None if sfix writes name.expected (and the result
    runs as the original does), else what differs."""
    sfix = args.sfix or find_sfix(sfort)
    if not sfix:
        return "sfix executable not found next to sfort; pass --sfix"
    name = os.path.basename(path)
    text = open(path, encoding="utf-8").read()
    m = re.search(r"^[!cC*] SFIX-OPTIONS: (.*?)\s*$", text, re.M)
    opts = m.group(1).split() if m else []
    base = os.path.splitext(path)[0]
    if not os.path.exists(base + ".expected"):
        return "no " + os.path.basename(base) + ".expected"
    want = normalize(open(base + ".expected", "rb").read())
    rc, out, err = run([os.path.abspath(sfix)] + opts + [name], os.path.dirname(path))
    if rc != 0:
        return "sfix failed (exit {}):\n{}".format(rc, err.decode(errors="replace"))
    got = normalize(out)
    if got != want:
        return "sfix output differs from the expected:\n" + first_difference(got, want)
    if not re.search(r"^\s*program\b", text, re.M | re.I):
        return None
    # The original and the result, built and run.
    wdir = test_dir(workdir, "sfix_" + name)
    ext = os.path.splitext(name)[1]
    outs = []
    for which, src in (("orig", path), ("new", None)):
        f = os.path.join(wdir, which + ext)
        if src:
            shutil.copyfile(src, f)
        else:
            open(f, "wb").write(out)
        exe = os.path.join(wdir, which + ".exe")
        rc, _, err = run([args.gfortran, "-std=legacy", "-w", "-o", exe, f], wdir)
        if rc != 0:
            return "gfortran failed to compile the {}:\n{}".format(
                "original" if src else "result", err.decode(errors="replace"))
        rc, o, _ = run([exe], wdir)
        outs.append((rc, normalize(o)))
    if outs[0] != outs[1]:
        return "the result runs differently:\n" + first_difference(outs[1][1], outs[0][1])
    return None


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
    """The preprocessor, source-form, -fwrapv, -finit-... and -fno-automatic
    options among a test's SFORT-OPTIONS, which gfortran takes too (and for
    --complex-as-real, -fallow-argument-mismatch)."""
    opts = sfort_options(path)
    # (--complex-as-real: gfortran passes the arrays by address anyway.)
    extra = ["-fallow-argument-mismatch", "-w"] if "--complex-as-real" in opts else []
    return [o for o in opts if o == "-cpp" or o[:2] in ("-D", "-U", "-I") or
            o in ("-ffixed-form", "-ffree-form", "-fwrapv", "-std=legacy", "-fno-automatic") or
            o.startswith("-ffixed-line-length-") or o.startswith("-finit-")] + extra


def fc_family(fc):
    """The kind of Fortran compiler fc names, as sfort's driver tells it:
    gfortran, intel (ifx, ifort), flang or other."""
    b = os.path.basename(fc).lower()
    if b.endswith(".exe"):
        b = b[:-4]
    if "gfortran" in b:
        return "gfortran"
    if b.startswith(("ifx", "ifort")):
        return "intel"
    if b.startswith("flang"):
        return "flang"
    return "other"


def fc_options(family, path):
    """The options compiler family needs to build program test path as
    gfortran does with gfortran_options (and coarrays on one image,
    unoptimized), or None if one has no equivalent known here."""
    win = sys.platform == "win32"
    if family == "gfortran":
        return ["-fcoarray=single"] + gfortran_options(path)
    if family == "intel":
        out = ["/Od", "/Qcoarray:single"] if win else ["-O0", "-coarray=single"]
    else:
        out = ["-O0"]
    for o in gfortran_options(path):
        if o[:2] in ("-D", "-U", "-I"):
            out.append(o)
        elif o in ("-fwrapv", "-std=legacy", "-fallow-argument-mismatch", "-w"):
            pass  # (no effect on the tests' results, or wrapping already)
        elif family == "intel" and o in ("-cpp", "-ffixed-form", "-ffree-form", "-fno-automatic",
                                         "-finit-local-zero"):
            out += {"-cpp": ["/fpp" if win else "-fpp"],
                    "-ffixed-form": ["/fixed" if win else "-fixed"],
                    "-ffree-form": ["/free" if win else "-free"],
                    "-fno-automatic": ["/Qsave" if win else "-save"],
                    "-finit-local-zero": ["/Qinit:zero", "/Qinit:arrays"] if win else ["-init=zero,arrays"]}[o]
        elif family == "intel" and o == "-ffixed-line-length-132":
            out.append("/extend-source:132" if win else "-extend-source=132")
        elif family == "flang" and o in ("-cpp", "-ffixed-form", "-ffree-form", "-fno-automatic"):
            out.append(o)
        else:
            return None
    return out


# The start of backend_test's result for a test the --fc compiler cannot
# build: skipped, not failed.
SKIP_MARK = "\0skip: "


def fc_skips(family):
    """{test: reason} from tests/backend_skip_FAMILY.txt ("name.f90: reason"
    lines, # comments): tests the compiler builds wrongly, for --fc."""
    path = os.path.join(os.path.dirname(os.path.abspath(__file__)), "backend_skip_" + family + ".txt")
    skips = {}
    if os.path.exists(path):
        for line in open(path, encoding="utf-8"):
            line = line.strip()
            if line and not line.startswith("#") and ":" in line:
                name, why = line.split(":", 1)
                skips[name.strip()] = why.strip()
    return skips


FILE_USE = re.compile(r"^[^!\n]*\b(open|inquire|execute_command_line)\s*\(", re.I | re.M)


def uses_files(paths):
    """Whether the sources open, inquire about or run files: such a test
    runs in the serial lane, since its files are in a shared directory."""
    for p in paths:
        try:
            if FILE_USE.search(open(p, encoding="utf-8", errors="replace").read()):
                return True
        except OSError:
            pass
    return False


def test_dir(workdir, name):
    """A work directory of the test's own, for gfortran's executable and
    module files and the files the executable makes."""
    d = os.path.join(workdir, re.sub(r"[^\w.-]", "_", name))
    os.makedirs(d, exist_ok=True)
    return d


def reference_output(args, path, name, wdir, stdin_data):
    """The expected exit status and output of program test path: name.out,
    or the gfortran-built program's (with --fc, the program built with that
    compiler). None, message if the compiler fails."""
    if args.fc:
        opts = fc_options(fc_family(args.fc), path)
        exe = os.path.join(wdir, name[:-4] + ".exe")
        rc, out, err = run([args.fc] + opts + ["-o", exe, path], wdir)
        if rc != 0:
            return None, args.fc + " failed to compile it:\n" + (out + err).decode(errors="replace")[-2000:]
        f_rc, f_out, _ = run([exe], wdir, stdin_data)
        return (f_rc, f_out), None
    if os.path.exists(path[:-4] + ".out"):
        # Output recorded from a gfortran without the bug that older
        # versions have here (the test's first comment says which).
        return (0, open(path[:-4] + ".out", "rb").read()), None
    exe = os.path.join(wdir, name[:-4] + ".exe")
    rc, out, err = run([args.gfortran, "-fcoarray=single"] + gfortran_options(path) + ["-o", exe, path], wdir)
    if rc != 0:
        return None, "gfortran failed to compile it:\n" + err.decode(errors="replace")
    g_rc, g_out, _ = run([exe], wdir, stdin_data)
    return (g_rc, g_out), None


def read_stdin(path):
    """name.in, the standard input of a program that reads it, or nothing."""
    if os.path.exists(path[:-4] + ".in"):
        with open(path[:-4] + ".in", "rb") as f:
            return f.read()
    return b""


def program_test(args, sfort, workdir, path):
    """One program test: None if it passes, else what differs."""
    name = os.path.basename(path)
    wdir = test_dir(workdir, name)
    stdin_data = read_stdin(path)
    ref, why = reference_output(args, path, name, wdir, stdin_data)
    if ref is None:
        return why
    g_rc, g_out = ref
    s_rc, s_out, s_err = run([sfort] + sfort_options(path) + [name], os.path.dirname(path), stdin_data)
    if s_rc != g_rc or normalize(s_out) != normalize(g_out):
        detail = "exit status: sfort {} gfortran {}\n".format(s_rc, g_rc)
        if normalize(s_out) != normalize(g_out):
            detail += first_difference(normalize(s_out), normalize(g_out))
        if s_err:
            detail += "sfort stderr: " + s_err.decode(errors="replace").strip() + "\n"
        return detail
    return emit_check(sfort, path)


def emit_check(sfort, path):
    """The test's EMIT-CONTAINS and EMIT-LACKS comments, checked against
    sfort --emit-fortran: None if they hold, else what does not."""
    text = open(path, encoding="utf-8").read()
    wants = re.findall(r"^! EMIT-(CONTAINS|LACKS): (.*?)\s*$", text, re.M)
    if not wants:
        return None
    name = os.path.basename(path)
    rc, out, err = run([sfort] + sfort_options(path) + ["--emit-fortran", name], os.path.dirname(path))
    if rc != 0:
        return "sfort --emit-fortran failed (exit {}):\n".format(rc) + err.decode(errors="replace")[-2000:]
    # (Without the comments that say what to check, which it keeps.)
    emitted = "\n".join(line.lstrip() for line in normalize(out).decode(errors="replace").splitlines()
                        if not line.lstrip().startswith("! EMIT-"))
    for kind, want in wants:
        if (want in emitted) != (kind == "CONTAINS"):
            return "--emit-fortran {} \"{}\":\n{}".format(
                "lacks" if kind == "CONTAINS" else "has", want, emitted)
    return None


def backend_test(args, sfort, workdir, path):
    """One program test with --backend fortran: built with "sfort --compile"
    (the Fortran backend, then gfortran), it must print what the
    gfortran-compiled original prints, or for a test with a .out file
    (gfortran cannot build the original, or gets it wrong) what that holds.
    Returns the failure (or None) and the lines of sfort's --verbose report
    that count the units the backend translated and copied as written."""
    name = os.path.basename(path)
    wdir = test_dir(workdir, name)
    stdin_data = read_stdin(path)
    ref, why = reference_output(args, path, name, wdir, stdin_data)
    if ref is None:
        # (With --fc: a compiler that cannot build the original is skipped.)
        if args.fc:
            lines = [ln.strip() for ln in why.splitlines()[1:] if ln.strip()]
            first = next((ln for ln in lines if "error" in ln.lower()), lines[0] if lines else "")
            return SKIP_MARK + why.splitlines()[0] + " " + first, []
        return why, []
    g_rc, g_out = ref
    bexe = os.path.join(wdir, name[:-4] + "_sfort.exe")
    rc, out, err = run([sfort] + sfort_options(path) + args.backend_flags.split() +
                       (["--fc", args.fc] if args.fc else []) +
                       ["--compile", "--verbose", name, "-o", bexe],
                       os.path.dirname(path))
    report = [line for line in normalize(err).decode(errors="replace").splitlines()
              if line.split(" ", 1)[0] in ("translated", "copied")]
    if rc != 0:
        return "sfort --compile failed (exit {}):\n".format(rc) + err.decode(errors="replace")[-2000:], report
    s_rc, s_out, s_err = run([bexe], os.path.dirname(path), stdin_data)
    # (Executables are removed as the run goes, to keep its disk use small.)
    for e in (bexe, os.path.join(wdir, name[:-4] + ".exe")):
        try:
            os.remove(e)
        except OSError:
            pass  # (still locked, by a virus scanner say: the directory goes at the end)
    if s_rc != g_rc or normalize(s_out) != normalize(g_out):
        detail = "exit status: compiled {} {} {}\n".format(s_rc, args.fc or "gfortran", g_rc)
        if normalize(s_out) != normalize(g_out):
            detail += first_difference(normalize(s_out), normalize(g_out))
        return detail, report
    return None, report


def first_difference(got, want):
    g = got.split(b"\n")
    w = want.split(b"\n")
    for i in range(max(len(g), len(w))):
        a = g[i] if i < len(g) else b"<missing>"
        b = w[i] if i < len(w) else b"<missing>"
        if a != b:
            return "line {}:\n  sfort:    {!r}\n  gfortran: {!r}\n".format(i + 1, a, b)
    return ""


def error_test(args, sfort, workdir, path):
    """One error test: None if sfort stops as the test expects."""
    name = os.path.basename(path)
    text = open(path, encoding="utf-8").read()
    m_exit = re.search(r"^! EXPECT-EXIT: (\d+)\s*$", text, re.M)
    m_err = re.search(r"^! EXPECT-STDERR: (.*?)\s*$", text, re.M)
    if not m_exit or not m_err:
        return "missing EXPECT-EXIT or EXPECT-STDERR comment"
    rc, out, err = run([sfort] + sfort_options(path) + [name], os.path.dirname(path))
    first = normalize(err).decode(errors="replace").split("\n")[0]
    if rc != int(m_exit.group(1)) or first != m_err.group(1):
        return "expected exit {} and\n  {}\ngot exit {} and\n  {}\n".format(
            m_exit.group(1), m_err.group(1), rc, first)
    return emit_check(sfort, path)


def node_kinds_shared():
    """The node kinds of src/sf_ast.f90 (N_NAME = 5, ...) that share a
    number, as "50: N_ATTR N_FILE; ...", or "" if none do."""
    text = open(os.path.join(ROOT, "src", "sf_ast.f90"), encoding="utf-8").read()
    kinds = {}
    for m in re.finditer(r"\b(N_[A-Z0-9_]+)\s*=\s*(\d+)", text):
        kinds.setdefault(int(m.group(2)), set()).add(m.group(1))
    return "; ".join("{}: {}".format(v, " ".join(sorted(n))) for v, n in sorted(kinds.items()) if len(n) > 1)


def multi_test(args, sfort, workdir, d):
    """One multi-file program: None if it passes, "skip" if it runs only on
    another system, else what differs."""
    order = os.path.join(d, "ORDER")
    files = open(order, encoding="utf-8").read().split() if os.path.exists(order) else []
    wdir = test_dir(workdir, "multi_" + os.path.basename(d))
    args_file = os.path.join(d, "ARGS")
    sargs = None
    if os.path.exists(args_file):
        sargs = open(args_file, encoding="utf-8").read().split()
        # A path with a backslash is a Windows path: tested only there.
        if any("\\" in a for a in sargs) and os.name != "nt":
            return "skip"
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
    if sargs is not None:
        s_rc, s_out, s_err = run([sfort] + sargs, d)
        # OUTPUT: the file sfort's standard output must equal.
        output_file = os.path.join(d, "OUTPUT")
        if os.path.exists(output_file):
            want_path = os.path.join(d, open(output_file, encoding="utf-8").read().strip())
            want = open(want_path, "rb").read()
            remove_files(d, made)
            if s_rc != 0 or normalize(s_out) != normalize(want):
                return "exit status {}, and the output differs from {}:\n".format(
                    s_rc, os.path.basename(want_path)) + first_difference(normalize(s_out), normalize(want)) + \
                    s_err.decode(errors="replace")
            return None
        # RUN: the executable ARGS build with --compile, run in its place.
        run_file = os.path.join(d, "RUN")
        if os.path.exists(run_file):
            built = os.path.join(d, open(run_file, encoding="utf-8").read().strip())
            if s_rc != 0:
                remove_files(d, made)
                return "sfort --compile failed (exit {}):\n".format(s_rc) + s_err.decode(errors="replace")[-2000:]
            s_rc, s_out, s_err = run([built], wdir)
            remove_files(d, made + [os.path.basename(built)])
    else:
        s_rc, s_out, s_err = run([sfort] + files, d)
        # The same files given as a list (@ORDER) must behave the same.
        m_rc, m_out, m_err = run([sfort, "@ORDER"], d)
        if (m_rc, normalize(m_out), normalize(m_err)) != (s_rc, normalize(s_out), normalize(s_err)):
            remove_files(d, made)
            return "sfort @ORDER differs from sfort with the files:\n" + normalize(m_err).decode(errors="replace")
    remove_files(d, made)
    expect = os.path.join(d, "EXPECT")
    if os.path.exists(expect):
        text = open(expect, encoding="utf-8").read()
        m_exit = re.search(r"^EXIT: (\d+)\s*$", text, re.M)
        m_err = re.search(r"^STDERR: (.*?)\s*$", text, re.M)
        first = normalize(s_err).decode(errors="replace").split("\n")[0]
        if s_rc != int(m_exit.group(1)) or first != m_err.group(1):
            return "expected exit {} and\n  {}\ngot exit {} and\n  {}\n".format(
                m_exit.group(1), m_err.group(1), s_rc, first)
        return None
    exe = os.path.join(wdir, os.path.basename(d) + ".exe")
    # (GFORTRAN_ARGS: options gfortran needs too, such as -D and -I.)
    gargs = os.path.join(d, "GFORTRAN_ARGS")
    extra = open(gargs, encoding="utf-8").read().split() if os.path.exists(gargs) else []
    rc, out, err = run([args.gfortran, "-fcoarray=single", "-J", wdir] + extra + ["-o", exe] + files, d)
    if rc != 0:
        return "gfortran failed to compile it:\n" + err.decode(errors="replace")
    g_rc, g_out, _ = run([exe], wdir)
    if s_rc != g_rc or normalize(s_out) != normalize(g_out):
        detail = "exit status: sfort {} gfortran {}\n".format(s_rc, g_rc)
        detail += first_difference(normalize(s_out), normalize(g_out))
        if s_err:
            detail += "sfort stderr: " + s_err.decode(errors="replace").strip() + "\n"
        return detail
    if os.path.exists(os.path.join(d, "LIBRARY")):
        return library_test(args, sfort, wdir, d, files, g_rc, g_out)
    return None


def library_test(args, sfort, wdir, d, files, g_rc, g_out):
    """The backend's library modules (LIBRARY): each library file written
    alone as its module, then the program using them; None if, built with
    gfortran, it prints what the original (g_rc, g_out) does."""
    libs = [line.split() for line in open(os.path.join(d, "LIBRARY"), encoding="utf-8") if line.strip()]
    lopts_file = os.path.join(d, "LIBRARY_OPTIONS")
    lopts = open(lopts_file, encoding="utf-8").read().split() if os.path.exists(lopts_file) else []
    texts = {"LIBRARY": "", "PROGRAM": ""}
    gens = []
    for name, src in libs:
        gen = os.path.join(wdir, name + ".f90")
        rc, _, err = run([sfort, "--emit-fortran", "--keep-unused", "--module-name", name] + lopts + [src, "-o", gen], d)
        if rc != 0:
            return "sfort --emit-fortran of library " + src + " failed:\n" + err.decode(errors="replace")
        gens.append(gen)
        texts["LIBRARY"] += open(gen, encoding="utf-8").read()
    gen = os.path.join(wdir, "program_lib.f90")
    opts = []
    for name, src in libs:
        opts += ["--library-module", name + "=" + src]
    rc, _, err = run([sfort, "--emit-fortran"] + lopts + opts + files + ["-o", gen], d)
    if rc != 0:
        return "sfort --emit-fortran --library-module failed:\n" + err.decode(errors="replace")
    texts["PROGRAM"] = open(gen, encoding="utf-8").read()
    emit = os.path.join(d, "EMIT")
    if os.path.exists(emit):
        for line in open(emit, encoding="utf-8").read().splitlines():
            m = re.match(r"^(LIBRARY|PROGRAM) (CONTAINS|LACKS): (.*?)\s*$", line)
            if not m:
                continue
            lines = [x.lstrip() for x in texts[m.group(1)].splitlines()]
            has = any(m.group(3) in x for x in lines)
            if has != (m.group(2) == "CONTAINS"):
                return "the {} text {} {!r}".format(m.group(1).lower(), "lacks" if not has else "has", m.group(3))
    exe = os.path.join(wdir, "library_test.exe")
    rc, _, err = run([args.gfortran, "-J", wdir, "-o", exe] + gens + [gen], wdir)
    if rc != 0:
        return "gfortran could not compile the library modules and program:\n" + err.decode(errors="replace")
    l_rc, l_out, _ = run([exe], wdir)
    if l_rc != g_rc or normalize(l_out) != normalize(g_out):
        return "with library modules: exit status {} (gfortran {})\n".format(l_rc, g_rc) + \
            first_difference(normalize(l_out), normalize(g_out))
    return None


def remove_files(d, made):
    for f in made:
        try:
            os.remove(os.path.join(d, f))
        except OSError:
            pass


def repl_test(args, sfort, workdir, path):
    """One REPL session: None if its output is as recorded."""
    name = os.path.basename(path)
    base = path[:-3]
    session = open(path, "rb").read()
    expected_out = normalize(open(base + ".out", "rb").read()) if os.path.exists(base + ".out") else b""
    expected_err = normalize(open(base + ".err", "rb").read()) if os.path.exists(base + ".err") else b""
    rc, out, err = run([sfort, "--nologo", "--prompt", ""] + sfort_options(path), test_dir(workdir, name), session)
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
        return detail
    return None


class Test:
    """A test to run: its kind (programs, errors, repl, multi), the name it
    is reported by, its file or directory, and whether it uses files."""

    def __init__(self, kind, name, path, serial):
        self.kind, self.name, self.path, self.serial = kind, name, path, serial


def collect(args):
    """The tests to run, in the order they are reported."""
    tests = []
    for path in sorted(glob.glob(os.path.join(HERE, "programs", "*.f90"))):
        tests.append(Test("programs", os.path.basename(path), path, uses_files([path])))
    if not args.backend:
        for path in sorted(glob.glob(os.path.join(HERE, "errors", "*.f90"))):
            tests.append(Test("errors", os.path.basename(path), path, uses_files([path])))
        for path in sorted(glob.glob(os.path.join(HERE, "repl", "*.in"))):
            tests.append(Test("repl", os.path.basename(path), path, uses_files([path])))
        for d in sorted(d for d in glob.glob(os.path.join(HERE, "multi", "*")) if os.path.isdir(d)):
            tests.append(Test("multi", "multi/" + os.path.basename(d), d,
                              uses_files(glob.glob(os.path.join(d, "*.[fF]*")))))
        for path in sorted(glob.glob(os.path.join(HERE, "sfix", "*.f90")) + glob.glob(os.path.join(HERE, "sfix", "*.f"))):
            tests.append(Test("sfix", "sfix/" + os.path.basename(path), path, False))
    return [t for t in tests if not args.k or args.k in t.name]


def run_all(args, tests, one):
    """Results of one(test) for each test, in the order of tests: the
    serial tests one after another in a lane of their own, the others
    across the remaining workers."""
    results = {}

    def do(t):
        r = one(t)
        PROGRESS.step(t.name)
        return r

    def lane(ts):
        return [(t, do(t)) for t in ts]

    serial = [t for t in tests if t.serial]
    # (REPL sessions and multi-file programs first: some take long, such as
    # native_procedures, which builds through gfortran, and started last
    # one would run on alone.)
    rest = sorted((t for t in tests if not t.serial), key=lambda t: t.kind not in ("repl", "multi"))
    if args.jobs <= 1:
        for t in tests:
            results[id(t)] = do(t)
        return [results[id(t)] for t in tests]
    with concurrent.futures.ThreadPoolExecutor(max_workers=args.jobs) as pool:
        lane_future = pool.submit(lane, serial)
        futures = {id(t): pool.submit(do, t) for t in rest}
        for t, r in lane_future.result():
            results[id(t)] = r
        for key, f in futures.items():
            results[key] = f.result()
    return [results[id(t)] for t in tests]


def elapsed_text(elapsed):
    """Elapsed seconds as minutes:seconds.tenths, rounded once (so 839.96 s
    is 14:00.0, not 13:60.0)."""
    tenths = int(round(elapsed * 10))
    return "{}:{:02d}.{}".format(tenths // 600, tenths % 600 // 10, tenths % 10)


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--sfort", help="sfort executable (default: newest under build/)")
    parser.add_argument("--gfortran", default="gfortran", help="gfortran command (default: gfortran)")
    parser.add_argument("--sfix", help="sfix executable (default: the one next to sfort)")
    parser.add_argument("-k", help="only run tests whose file name contains this text")
    parser.add_argument("-j", "--jobs", type=int, default=os.cpu_count() or 1,
                        help="tests run at once (default: one per processor; 1 runs them one at a time)")
    parser.add_argument("-v", action="store_true", help="list passing tests too")
    parser.add_argument("--backend", choices=["fortran"],
                        help="build the program tests with this backend (sfort --compile) instead")
    parser.add_argument("--fc", help="with --backend, build with this compiler (sfort --compile --fc) and "
                        "compare with the original built with it, not gfortran")
    parser.add_argument("--backend-flags", default="",
                        help='more sfort options for --backend, as one string (say "--specifics")')
    args = parser.parse_args()
    global TIMEOUT
    if args.jobs > 1:
        TIMEOUT = 180
    start = time.time()
    sfort = os.path.abspath(args.sfort) if args.sfort else find_sfort()
    tests = collect(args)
    PROGRESS.total = len(tests)
    if args.backend:
        # A test with a "! BACKEND-SKIP: reason" comment (a feature that
        # neither gfortran nor the backend's translation has yet) is
        # skipped, and listed.
        skipped = []
        todo = []
        family = fc_family(args.fc) if args.fc else "gfortran"
        fskips = fc_skips(family) if args.fc else {}
        for t in tests:
            m = re.search(r"^! BACKEND-SKIP: (.*?)\s*$", open(t.path, encoding="utf-8").read(), re.M)
            why = m.group(1) if m else fskips.get(t.name)
            if why is None and args.fc and fc_options(family, t.path) is None:
                why = "an option of the test that " + args.fc + " has no equivalent of here"
            if why is not None:
                skipped.append((t.name, why))
                PROGRESS.step(t.name)
            else:
                todo.append(t)
        # (Built as the original is, without optimization: results of the
        # math library can differ in the last bit between -O0 and -O2.)
        os.environ["SFORT_FC_FLAGS"] = {"intel": "/Od" if sys.platform == "win32" else "-O0"}.get(family, "-O0")
        with tempfile.TemporaryDirectory() as workdir:
            results = run_all(args, todo, lambda t: backend_test(args, sfort, workdir, t.path))
        PROGRESS.finish()
        counts = {"translated": 0, "copied": 0}
        reasons = {}
        failures = []
        for t, (failure, report) in zip(todo, results):
            if failure is not None and failure.startswith(SKIP_MARK):
                skipped.append((t.name, failure[len(SKIP_MARK):]))
            elif failure is not None:
                failures.append((t.name, failure))
            elif args.v:
                print("PASS", t.name)
            for line in report:
                word = line.split(" ", 1)[0]
                counts[word] += 1
                if word == "copied":
                    why = line.split(": ", 1)[1] if ": " in line else line
                    why = re.sub(r" \(line \d+\)$", "", why)
                    if not why.startswith("intrinsic "):
                        why = re.sub(r'"[^"]*"', '"..."', why)
                    reasons[why] = reasons.get(why, 0) + 1
        for name, detail in failures:
            print("FAIL", name)
            print("  " + detail.replace("\n", "\n  ").rstrip())
        print("Units: {} translated, {} copied as written".format(counts["translated"], counts["copied"]))
        for why, k in sorted(reasons.items(), key=lambda x: -x[1])[:25]:
            print("  {:4d}  {}".format(k, why))
        for name, why in skipped:
            print("SKIP {}: {}".format(name, why))
        n = len(todo) - sum(1 for _, (f, _) in zip(todo, results) if f is not None and f.startswith(SKIP_MARK))
        print("{} passed, {} failed ({} program tests with the {} backend{}{})".format(
            n - len(failures), len(failures), n, args.backend, " and " + args.fc if args.fc else "",
            ", {} skipped".format(len(skipped)) if skipped else ""))
        print_times(start, args.jobs)
        sys.exit(1 if failures else 0)
    kinds = {"programs": program_test, "errors": error_test, "repl": repl_test, "multi": multi_test,
             "sfix": sfix_test}
    with tempfile.TemporaryDirectory() as workdir:
        results = run_all(args, tests, lambda t: kinds[t.kind](args, sfort, workdir, t.path))
    PROGRESS.finish()
    counts = {kind: 0 for kind in kinds}
    failures = []
    for t, r in zip(tests, results):
        if r == "skip":
            continue
        counts[t.kind] += 1
        if r is not None:
            failures.append((t.name, r))
        elif args.v:
            print("PASS", t.name)
    for name, detail in failures:
        print("FAIL", name)
        print("  " + detail.replace("\n", "\n  ").rstrip())
    total = sum(counts.values())
    failed = len(failures)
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
        # The build-info module as committed: fpm.toml's version, no stamp.
        rc, out, _ = run([sys.executable, os.path.join(ROOT, "tools", "stamp_build.py"), "--check"], ROOT)
        total += 1
        if rc != 0:
            failed += 1
            print("FAIL tools/stamp_build.py")
            print("  " + normalize(out).decode(errors="replace").strip().replace("\n", "\n  "))
        # Node kinds with distinct numbers: code that tests one kind must not
        # also match another.
        total += 1
        shared = node_kinds_shared()
        if shared:
            failed += 1
            print("FAIL src/sf_ast.f90: node kinds with the same number: " + shared)
    print("{} passed, {} failed ({} program tests, {} error tests, {} REPL sessions, {} multi-file programs, "
          "{} sfix tests{})".format(
        total - failed, failed, counts["programs"], counts["errors"], counts["repl"], counts["multi"], counts["sfix"],
        "" if args.k else ", the feature checklist, tools/stale_refs.py, tools/stamp_build.py and the node kinds"))
    print_times(start, args.jobs)
    sys.exit(1 if failed else 0)


def print_times(start, jobs):
    """The line saying when the run started and ended, and how long it took."""
    end = time.time()
    elapsed = end - start
    t0, t1 = time.localtime(start), time.localtime(end)
    # (The date once when the run starts and ends on the same day.)
    if t0[:3] == t1[:3]:
        when = "{} {} to {}".format(time.strftime("%Y-%m-%d", t0), time.strftime("%H:%M:%S", t0),
                                    time.strftime("%H:%M:%S", t1))
    else:
        when = "{} to {}".format(time.strftime("%Y-%m-%d %H:%M:%S", t0), time.strftime("%Y-%m-%d %H:%M:%S", t1))
    print("Ran {}; elapsed time {} ({:.1f} s); {} at once".format(when, elapsed_text(elapsed), elapsed, jobs))


if __name__ == "__main__":
    main()
