"""Mark sfort's descriptive comments as FORD documentation.

FORD (https://github.com/Fortran-FOSS-Programmers/ford) documents an entity
from comments marked "!>" just before it, or "!!" after it. sfort's sources
describe each module, procedure, derived type, interface and module-level
declaration with a block of plain "!" comments just before it. This script
marks such a block "!>", and a trailing comment on a declaration of a module
or derived type "!!":

    ! The length of s.            ->   !> The length of s.
    integer function slen(s)           integer function slen(s)

    integer :: n = 0  ! entries   ->   integer :: n = 0  !! entries

A block counts only if it ends on the line before the statement (no blank
line between). Divider lines ("! ----- ...") and SPDX lines stay plain, with
any comments above them. Comments inside procedure bodies, other than those
before internal procedures and local types, are left alone. Lines already
marked are kept, so running it again changes nothing. FORD reads a first
line "key: value" as metadata, so such a key is put in backticks.

    python tools/ford_comments.py [--check] [FILE ...]

With no files: src/*.f90, src/*.F90 and app/*.f90. --check changes nothing
and lists the files that would change (exit status 1 if any).
"""
import argparse
import glob
import os
import re
import sys

TYPE_SPEC = (r"(?:integer|real|logical|complex|character|double\s*precision|double\s*complex"
             r"|type\s*\([^)]*\)|class\s*\([^)]*\))(?:\s*\((?:[^()]|\([^()]*\))*\))?(?:\s*\*\s*\d+)?")
PREFIX = r"(?:(?:pure|impure|elemental|recursive|non_recursive|module)\s+)*"
PROC_START = re.compile(r"^" + PREFIX + r"(?:" + TYPE_SPEC + r"\s+)?" + PREFIX + r"(subroutine|function)\s+\w")
UNIT_START = re.compile(r"^(program|module|submodule\s*\([^)]*\)|block\s*data)\s+\w+\s*$")
TYPE_START = re.compile(r"^type\s*(?:,[^:]*)?::\s*\w+|^type\s+(?!is\b)\w+\s*(?:\(.*\))?\s*$")
INTERFACE_START = re.compile(r"^(?:abstract\s+)?interface\b")
ENUM_START = re.compile(r"^enum\b")
END = re.compile(r"^end(?:\s*(?:subroutine|function|program|module|submodule|procedure|type|interface|enum|block\s*data)\b(?:\s*\w+)?)?\s*$")
DECL = re.compile(r"^(?:" + TYPE_SPEC + r"|procedure\s*(?:\([^)]*\))?|generic|final)\b[^!]*::")
META = re.compile(r"(![>!][ ]{0,4})([A-Za-z0-9_-]+):")
DIVIDER = re.compile(r"^!\s*(?:[-=*#~]{4,}|SPDX-)")


def code_part(line):
    """The line without its trailing comment, and the column of that "!"
    (-1 when none), skipping "!" in strings."""
    quote = None
    for i, ch in enumerate(line):
        if quote:
            if ch == quote:
                quote = None
        elif ch in "'\"":
            quote = ch
        elif ch == "!":
            return line[:i], i
    return line, -1


def is_comment(stripped):
    return stripped.startswith("!") and not stripped.startswith("!$")


def convert(lines):
    """Lines of one file (without line ends), converted."""
    out = list(lines)
    stack = []          # 'unit', 'proc', 'type', 'interface', 'enum'
    cont = False        # in a continued statement
    for n, line in enumerate(lines):
        stripped = line.strip()
        if not stripped or is_comment(stripped):
            continue
        code, bang = code_part(line)
        code_s = code.strip()
        was_cont = cont
        cont = code_s.endswith("&")
        if was_cont:
            continue
        s = code_s.rstrip("&").strip().lower()
        s = re.sub(r"^\d+\s+", "", s)
        top = stack[-1] if stack else None
        header = None
        if END.match(s):
            if stack:
                stack.pop()
            continue
        if UNIT_START.match(s) and not s.startswith(("module procedure", "module subroutine", "module function")):
            header = "unit"
        elif s.startswith("module procedure") and top == "unit":
            header = "proc"           # a separate module procedure's body
        elif PROC_START.match(s):
            header = "proc"
        elif TYPE_START.match(s):
            header = "type"
        elif INTERFACE_START.match(s):
            header = "interface"
        elif ENUM_START.match(s):
            header = "enum"
        decl = header is None and top in ("unit", "type") and DECL.match(s) is not None
        if header is None and not decl:
            continue
        if header is not None:
            stack.append(header)
        # The comment block just above.
        k = n
        while k > 0 and is_comment(lines[k - 1].strip()):
            k -= 1
        block = range(k, n)
        start = k
        for j in block:
            if DIVIDER.match(lines[j].strip()):
                start = j + 1
        for j in range(start, n):
            out[j] = mark(lines[j], ">")
        # A trailing comment on a declaration of a module or type.
        if decl and bang >= 0 and not cont:
            text = line[bang:]
            if not text.startswith(("!!", "!>", "!$")):
                out[n] = line[:bang] + "!!" + text[1:]
    # FORD reads a doc comment whose first line is "key: value" as metadata
    # and drops it: put such a key in backticks.
    for j, line in enumerate(out):
        st = line.lstrip()
        first = st.startswith("!!") or (st.startswith("!>") and not (j > 0 and out[j - 1].lstrip().startswith("!>")))
        if first:
            out[j] = META.sub(r"\1`\2`:", line, count=1)
    return out


def mark(line, ch):
    i = line.index("!")
    rest = line[i + 1:]
    if rest.startswith((">", "!", "$")):
        return line
    return line[:i] + "!" + ch + rest


def process(path, check):
    with open(path, newline="") as f:
        text = f.read()
    nl = "\r\n" if "\r\n" in text else "\n"
    lines = text.split(nl)
    new = nl.join(convert(lines))
    if new == text:
        return False
    if not check:
        with open(path, "w", newline="") as f:
            f.write(new)
    return True


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("files", nargs="*")
    ap.add_argument("--check", action="store_true", help="change nothing; list files that would change")
    args = ap.parse_args()
    root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    files = args.files or sorted(glob.glob(os.path.join(root, "src", "*.f90")) +
                                 glob.glob(os.path.join(root, "src", "*.F90")) +
                                 glob.glob(os.path.join(root, "app", "*.f90")))
    # (On Windows *.f90 and *.F90 match the same files.)
    seen = set()
    files = [p for p in files if not (os.path.normcase(p) in seen or seen.add(os.path.normcase(p)))]
    changed = [p for p in files if process(p, args.check)]
    for p in changed:
        print(os.path.relpath(p, root))
    if args.check and changed:
        sys.exit(1)


if __name__ == "__main__":
    main()
