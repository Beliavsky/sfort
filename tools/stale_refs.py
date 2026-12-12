"""Find assignments to an element of a growing table whose value may grow it.

sfort's tables (nodes, syms, procs, prog%arrays, ...) are allocatable arrays
that grow by reallocation (move_alloc). In

    nodes(n)%a = new_node(N_NAME, line, col)

gfortran may take the address of nodes(n)%a before calling new_node; if the
call grows nodes, the value is stored into the freed array and lost (and the
heap is corrupted). The value must be computed first:

    call set_a(n, new_node(N_NAME, line, col))     ! (sf_ast's setters)

    k = base_type(...)
    procs(pid)%rty = k

This script builds a rough call graph of src/*.f90, finds the procedures that
may (directly or through calls) grow each table, and lists the assignments
TABLE(...)%... = EXPR where EXPR calls one of them. The call graph goes by
names only, so it may list a harmless assignment: rewrite it all the same.

    python tools/stale_refs.py [--check]

--check: exit status 1 if any is found (the test suite runs this).
"""
import argparse
import glob
import os
import re
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
TABLES = ["nodes", "syms", "procs", "dtypes", "generics", "scopes", "prog%arrays", "mods", "enums", "labels"]

START = re.compile(r"^\s*(?:(?:module|recursive|pure|elemental|impure|integer|logical|real|character"
                   r"|type\([^)]*\)|\w+\([^)]*\))\s+)*(function|subroutine)\s+(\w+)", re.I)
END = re.compile(r"^\s*end\s+(function|subroutine)\b", re.I)


def procedures():
    """Each procedure's statements: name -> [(file, line, text without comment)]."""
    procs, stack = {}, []
    for f in sorted(glob.glob(os.path.join(ROOT, "src", "*.f90"))):
        with open(f, encoding="utf-8", errors="replace") as fh:
            for i, line in enumerate(fh, 1):
                s = line.split("!")[0].rstrip()
                if END.match(s):
                    if stack:
                        stack.pop()
                    continue
                m = START.match(s)
                if m and not re.match(r"^\s*end", s, re.I):
                    stack.append(m.group(2).lower())
                    procs.setdefault(stack[-1], [])
                elif stack:
                    procs[stack[-1]].append((os.path.relpath(f, ROOT), i, s))
    return procs


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("--check", action="store_true", help="exit status 1 if any is found")
    args = ap.parse_args()
    procs = procedures()
    calls = {p: set() for p in procs}
    for p, body in procs.items():
        for _, _, s in body:
            for w in re.findall(r"\b([a-z_]\w*)\s*\(", s, re.I) + re.findall(r"\bcall\s+(\w+)", s, re.I):
                if w.lower() in procs:
                    calls[p].add(w.lower())
    growers = {}
    for p, body in procs.items():
        for _, _, s in body:
            m = re.search(r"move_alloc\(\s*\w+\s*,\s*([\w%]+)\s*\)", s)
            if m:
                growers.setdefault(m.group(1).lower(), set()).add(p)
    found = 0
    for table in TABLES:
        if table not in growers:
            continue
        grows = set(growers[table])
        changed = True
        while changed:
            changed = False
            for p in procs:
                if p not in grows and calls[p] & grows:
                    grows.add(p)
                    changed = True
        target = re.compile(r"^\s*(?:if \(.*\)\s*)?" + re.escape(table) + r"\(([^=]*?)\)(%[\w%()., :+-]*)?\s*=(?![=>])\s*(.*)$",
                            re.I)
        for p, body in procs.items():
            for f, i, s in body:
                m = target.match(s)
                if not m:
                    continue
                bad = sorted({w for w in re.findall(r"\b([a-z_]\w*)\s*\(", m.group(3), re.I) if w.lower() in grows})
                if bad:
                    found += 1
                    print("{}:{}: {} may grow {} before the assignment: {}".format(
                        f, i, ", ".join(bad), table, s.strip()))
    if args.check and found:
        sys.exit(1)


if __name__ == "__main__":
    main()
