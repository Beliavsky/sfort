#!/usr/bin/env python3
"""Which sfort warnings point at fortran-bug-checks' planted bugs.

fortran-bug-checks (https://github.com/danielpuri1901/fortran-bug-checks)
plants 390 bugs, as patches (bugs/*.patch), in a modern Fortran rewrite of
ten SLATEC routines, and records for each (results/bugs.csv) whether it does
not compile with gfortran -std=f2008, changes no output its searches find,
or gives a proven wrong output. This tool applies each patch to a copy of
modern/ and runs sfort --check with every warning on (-Wextra) on the
program the repository's boundary check builds (the modern code, its shim,
the SLATEC library), compiling only: no run.

A hit is a warning the clean code does not have (compared without line
numbers) in the procedure the patch changed (anywhere in its file for a
change at module level), or one on a changed line; other new warnings are
"elsewhere". The report counts, per warning name, the bugs it hits among
those with a wrong output and those with none: a warning that fires as
often on harmless changes as on harmful ones finds lines, not bugs.

  python tools/bug_checks_warnings.py run REPO [--sfort EXE] [-j N] [--work DIR]
  python tools/bug_checks_warnings.py report [--work DIR]

The results go to DIR/warn_hits.csv (DIR defaults to build/bug_checks);
"run" resumes where an earlier run stopped. Your copy of the repository is
not written to.
"""
import argparse, collections, csv, glob, os, pathlib, re, shutil, subprocess, sys
from concurrent.futures import ThreadPoolExecutor

MODERN = ["error_state", "extended_range", "bsplines", "log_gamma", "f77_adapters"]
WARN = re.compile(r"^(?:.*[/\\])?([\w.]+):(\d+):\d+: warning: (.*) \[-W([\w-]+)\]\s*$")
COLS = ["id", "kind", "effect", "compile", "hits", "elsewhere", "hit_text"]
GROUPS = ["wrong output", "no difference", "gfortran rejects"]


def newest_sfort():
    exes = glob.glob("build/**/app/sfort.exe", recursive=True) + glob.glob("build/**/app/sfort", recursive=True)
    if not exes:
        sys.exit("no sfort under build/: give --sfort")
    return max(exes, key=os.path.getmtime)


class Checker:
    def __init__(self, repo, sfort, work):
        self.repo, self.sfort, self.work = repo, sfort, work
        self.slatec = sorted(str(p) for p in (repo / "third_party/slatec/src").glob("*.f")) + sorted(
            str(p) for p in (repo / "third_party/slatec/chk").glob("*.f") if not p.stem.startswith("test"))

    def check(self, mod_dir):
        """sfort's exit status, its first error, and its warnings (file, line, message, name)."""
        r = self.repo
        files = [str(r / "support/machine.f90"), *[str(mod_dir / f"{n}.f90") for n in MODERN],
                 str(r / "checks/shim.f90"), *self.slatec, str(r / "checks/boundary.f90")]
        p = subprocess.run([self.sfort, "--check", "--implicit-typing", "-Wextra", *files], capture_output=True,
                           cwd=self.work, stdin=subprocess.DEVNULL, timeout=600)
        err = p.stderr.decode(errors="replace")
        warns = []
        for line in err.splitlines():
            m = WARN.match(line)
            if m:
                warns.append((m[1], int(m[2]), re.sub(r"line \d+", "line N", m[3]), m[4]))
        error = next((l for l in err.splitlines() if "error:" in l), "")
        return p.returncode, error, warns

    def copy_modern(self, d):
        if d.exists():
            shutil.rmtree(d)
        d.mkdir(parents=True)
        for n in MODERN:
            shutil.copy(self.repo / "modern" / f"{n}.f90", d)


def changed_lines(patch_text):
    """{file: set of line numbers in the patched file} the patch touches (for a
    deleted line, the line now at its place and the one before)."""
    out = collections.defaultdict(set)
    name, new = None, 0
    for line in patch_text.splitlines():
        if line.startswith("+++ "):
            name = line[4:].split("/", 1)[-1].strip()
            continue
        if line.startswith("--- "):
            continue
        m = re.match(r"@@ -\d+(?:,\d+)? \+(\d+)(?:,\d+)? @@", line)
        if m:
            new = int(m[1])
            continue
        if name is None:
            continue
        if not line or line[0] == " ":
            new += 1
        elif line[0] == "+":
            out[name].add(new)
            new += 1
        elif line[0] == "-":
            out[name].update({new, new - 1})
    return out


def procedure_spans(path):
    """(first, last) lines of each procedure of a source file."""
    spans, stack = [], []
    for i, line in enumerate(path.read_text().splitlines(), 1):
        s = line.split("!")[0].strip().lower()
        if re.match(r"end\s*(subroutine|function)\b", s):
            if stack:
                spans.append((stack.pop(), i))
        elif re.match(r"^(\w+(\(\w+\))?\s+)*(subroutine|function)\s+\w+", s):
            stack.append(i)
    return spans


def scopes_of(lines, mod_dir):
    """{file: [(first, last)]}: the innermost procedure holding each changed
    line, or the whole file for a line outside every procedure."""
    out = {}
    for f, ls in lines.items():
        spans = procedure_spans(mod_dir / f)
        found = []
        for ln in ls:
            inner = [s for s in spans if s[0] <= ln <= s[1]]
            found.append(min(inner, key=lambda s: s[1] - s[0]) if inner else (1, 10**9))
        out[f] = found
    return out


def effects(repo):
    """The repository's verdict on each bug."""
    with (repo / "results/bugs.csv").open(newline="", encoding="utf-8") as f:
        rows = {r["id"]: r["witness"] for r in csv.DictReader(f)}
    names = {"search": "wrong output", "check only": "wrong output", "no difference found": "no difference",
             "does not compile": "gfortran rejects"}
    return {k: names.get(v, v) for k, v in rows.items()}


def one_bug(ck, patch, clean_warns, effect):
    bug_id = patch.name.split("-")[0]
    text = patch.read_text()
    head = dict(l.split(": ", 1) for l in text.splitlines()[:3] if ": " in l)
    row = {"id": bug_id, "kind": head.get("kind", "?"), "effect": effect.get(bug_id, "?")}
    d = ck.work / "bugs" / bug_id
    ck.copy_modern(d)
    if subprocess.run(["patch", "-s", "-p1", "-d", str(d), "-i", str(patch)], capture_output=True).returncode:
        row["compile"] = "patch failed"
        shutil.rmtree(d)
        return row
    rc, error, warns = ck.check(d)
    lines = changed_lines(text)
    scopes = scopes_of(lines, d)
    shutil.rmtree(d)
    row["compile"] = "error" if rc and error else "ok"
    left = collections.Counter((f, msg, nm) for f, _, msg, nm in clean_warns)
    hits, elsewhere, hit_text = [], [], []
    for f, ln, msg, nm in warns:
        if ln in lines.get(f, ()):
            hits.append(nm)
            hit_text.append(f"{f}:{ln}: {msg}")
            left[(f, msg, nm)] -= 1
        elif left[(f, msg, nm)] > 0:
            left[(f, msg, nm)] -= 1
        elif any(a <= ln <= b for a, b in scopes.get(f, ())):
            hits.append(nm)
            hit_text.append(f"{f}:{ln}: {msg}")
        else:
            elsewhere.append(nm)
    row["hits"] = " ".join(sorted(set(hits)))
    row["elsewhere"] = " ".join(sorted(set(elsewhere)))
    row["hit_text"] = " || ".join(hit_text)
    return row


def run(args):
    repo = pathlib.Path(args.repo).resolve()
    work = pathlib.Path(args.work).resolve()
    work.mkdir(parents=True, exist_ok=True)
    if not shutil.which("patch"):
        sys.exit("needs the patch program on PATH")
    ck = Checker(repo, str(pathlib.Path(args.sfort or newest_sfort()).resolve()), work)
    clean = work / "clean"
    ck.copy_modern(clean)
    rc, error, clean_warns = ck.check(clean)
    if rc and error:
        sys.exit(f"the clean code does not compile: {error}")
    out = work / "warn_hits.csv"
    done = set()
    if out.exists():
        with out.open(newline="") as f:
            done = {r["id"] for r in csv.DictReader(f)}
    else:
        with out.open("w", newline="") as f:
            csv.DictWriter(f, COLS).writeheader()
    effect = effects(repo)
    todo = [p for p in sorted((repo / "bugs").glob("*.patch")) if p.name.split("-")[0] not in done]
    print(f"{len(clean_warns)} warnings on the clean code; {len(done)} bugs done, {len(todo)} to do", flush=True)
    with ThreadPoolExecutor(args.jobs) as pool:
        for k, row in enumerate(pool.map(lambda p: one_bug(ck, p, clean_warns, effect), todo), 1):
            with out.open("a", newline="") as f:
                csv.DictWriter(f, COLS).writerow(row)
            if k % 25 == 0:
                print(f"{len(done) + k} done", flush=True)
    report(args)


def report(args):
    out = pathlib.Path(args.work).resolve() / "warn_hits.csv"
    with out.open(newline="") as f:
        rows = [r for r in csv.DictReader(f) if r["compile"] == "ok"]
    total = collections.Counter(r["effect"] for r in rows)
    print(f"{len(rows)} bugs that sfort compiles: " + ", ".join(f"{g} {total[g]}" for g in GROUPS))
    for label, own in (("in the changed procedure", True), ("anywhere new", False)):
        per = collections.defaultdict(collections.Counter)
        some = collections.Counter()
        for r in rows:
            names = set(r["hits"].split()) | (set() if own else set(r["elsewhere"].split()))
            for nm in names:
                per[nm][r["effect"]] += 1
            if names:
                some[r["effect"]] += 1
        print(f"\nWarnings {label}; bugs with at least one: " +
              ", ".join(f"{g} {some[g]}/{total[g]}" for g in GROUPS))
        for nm, c in sorted(per.items(), key=lambda x: -sum(x[1].values())):
            print(f"  {nm:24}" + "".join(f"  {g} {c[g]:3}" for g in GROUPS))
    print("\nBy kind of bug, bugs with a warning in the changed procedure:")
    for kind in sorted({r["kind"] for r in rows}):
        line = f"  {kind:17}"
        for g in GROUPS[:2]:
            ks = [r for r in rows if r["kind"] == kind and r["effect"] == g]
            line += f"  {g} {sum(bool(r['hits']) for r in ks):3}/{len(ks):3}"
        print(line)


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = ap.add_subparsers(dest="cmd", required=True)
    r = sub.add_parser("run", help="check each planted bug, then report")
    r.add_argument("repo", help="the fortran-bug-checks directory")
    r.add_argument("--sfort", help="sfort executable (default: the newest under build/)")
    r.add_argument("-j", "--jobs", type=int, default=2, help="bugs checked at once (default 2)")
    r.add_argument("--work", default="build/bug_checks", help="scratch and results directory")
    p = sub.add_parser("report", help="print the counts of an earlier run")
    p.add_argument("--work", default="build/bug_checks", help="scratch and results directory")
    args = ap.parse_args()
    run(args) if args.cmd == "run" else report(args)


if __name__ == "__main__":
    main()
