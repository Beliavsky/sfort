#!/usr/bin/env python3
"""Check docs/feature-status.md and write docs/unsupported-features.md from it.

Checks that every row has a known mark, that every test it names exists
(tests/programs/NAME.f90, tests/errors/NAME.f90, tests/multi/NAME or
tests/repl/NAME.in), and that every row marked unsupported or partly
supported names a test. Then writes the list of rows marked unsupported or
partly supported to docs/unsupported-features.md.

Usage: python tools/feature_status.py [--check]
  --check  only check, and fail if docs/unsupported-features.md is out of date
"""
import os
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
STATUS = os.path.join(ROOT, "docs", "feature-status.md")
UNSUPPORTED = os.path.join(ROOT, "docs", "unsupported-features.md")
MARKS = {"✅": "supported", "🟡": "partly", "❌": "no", "➖": "n/a"}


def read_rows():
    """(section, cells) for each table row of the checklist."""
    rows, section = [], None
    for line in open(STATUS, encoding="utf-8"):
        if line.startswith("## "):
            section = line[3:].strip()
        elif line.startswith("| ") and section and not line.startswith("| Feature") \
                and not line.startswith("| Mark"):
            cells = [c.strip() for c in line.strip().strip("|").split("|")]
            rows.append((section, cells))
    return rows


def test_exists(name):
    t = os.path.join(ROOT, "tests")
    return any(os.path.exists(p) for p in (
        os.path.join(t, "programs", name + ".f90"), os.path.join(t, "errors", name + ".f90"),
        os.path.join(t, "multi", name), os.path.join(t, "repl", name + ".in")))


def check(rows):
    problems = []
    for section, cells in rows:
        if len(cells) != 5:
            problems.append("{}: a row needs 5 cells: {}".format(section, cells[0]))
            continue
        feature, _, mark, _, tests = cells
        if mark not in MARKS:
            problems.append("{}: unknown mark {!r} for {}".format(section, mark, feature))
        names = [n.strip() for n in tests.split(",") if n.strip()]
        for n in names:
            if not test_exists(n):
                problems.append("{}: test {} of {} does not exist".format(section, n, feature))
        if mark in ("🟡", "❌") and not names and "gfortran does not support it" not in cells[3]:
            problems.append("{}: {} is marked {} but names no test".format(section, feature, mark))
    return problems


def unsupported_page(rows):
    out = ["# Unsupported features", "",
           "Generated from [feature-status.md](feature-status.md) by `python tools/feature_status.py`;",
           "do not edit. These are the rows marked ❌ (not supported) or 🟡 (partly",
           "supported); the notes say what is missing.", ""]
    section = None
    for sec, cells in rows:
        if len(cells) != 5 or cells[2] not in ("❌", "🟡"):
            continue
        if sec != section:
            section = sec
            out += ["", "## " + sec, "", "| Feature | Introduced | Status | Notes |", "|---|---|---|---|"]
        out.append("| {} | {} | {} | {} |".format(*cells[:4]))
    return "\n".join(out) + "\n"


def main():
    rows = read_rows()
    problems = check(rows)
    page = unsupported_page(rows)
    if "--check" in sys.argv:
        old = open(UNSUPPORTED, encoding="utf-8").read() if os.path.exists(UNSUPPORTED) else ""
        if old != page:
            problems.append("docs/unsupported-features.md is out of date; run python tools/feature_status.py")
    else:
        open(UNSUPPORTED, "w", encoding="utf-8", newline="\n").write(page)
    for p in problems:
        print(p)
    sys.exit(1 if problems else 0)


if __name__ == "__main__":
    main()
