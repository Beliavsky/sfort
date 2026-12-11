"""Set up Numerical Recipes in Fortran 77 for tools/compare_manifests.py:
copy recipes, examples and data into one directory and write a manifest
per example driver, xname_files.txt, listing the recipes it needs
(transitively, by the names of the procedures they define) and the driver."""
import os
import re
import shutil
import sys

SRC = sys.argv[1]   # c:/fortran/numerical_recipes/f77
DST = sys.argv[2]   # scratch directory

if os.path.isdir(DST):
    shutil.rmtree(DST)
os.makedirs(DST)
for sub in ("recipes", "examples", "data"):
    for f in os.listdir(os.path.join(SRC, sub)):
        shutil.copy2(os.path.join(SRC, sub, f), os.path.join(DST, f))

IDENT = re.compile(r"[A-Za-z_][A-Za-z0-9_]*")
DEF = re.compile(r"^      (?:[ \t]*)(?:(?:recursive|integer|real|double\s*precision|complex|logical|character(?:\*\d+)?)\s*(?:\*\d+)?\s+)?"
                 r"(?:subroutine|function)\s+(\w+)", re.I | re.M)


def code_of(path):
    out = []
    for line in open(path, encoding="latin-1"):
        if line[:1] in "cC*!":
            continue
        out.append(line[:72].split("!")[0])
    return "\n".join(out)


recipes = sorted(f[:-4] for f in os.listdir(os.path.join(SRC, "recipes")) if f.lower().endswith(".for"))
defines = {}
called = set()
CALL = re.compile(r"call\s+(\w+)", re.I)
info = {}
for r in recipes:
    t = code_of(os.path.join(DST, r + ".for"))
    if re.search(r"^\s*program\b", t, re.I | re.M):
        continue  # (A fragment or example program, not a recipe.)
    names = [n.lower() for n in DEF.findall(t)]
    info[r] = (names, set(i.lower() for i in IDENT.findall(t)))
    called.update(c.lower() for c in CALL.findall(t))
    for n in names:
        defines.setdefault(n, []).append(r)


def provider(name, avoid):
    files = [f for f in defines.get(name, []) if f not in avoid]
    if not files:
        return None
    # (Several files define funcv, derivs and the like: prefer the one named
    # for the procedure.)
    for f in files:
        if f.lower() == name:
            return f
    # (Otherwise, as h in quad3d against a variable h, only a subroutine
    # called by name.)
    if name not in called:
        return None
    return files[0]


n = 0
for ex in sorted(os.listdir(os.path.join(SRC, "examples"))):
    if not ex.lower().endswith(".for"):
        continue
    t = code_of(os.path.join(SRC, "examples", ex))
    own = set(nm.lower() for nm in DEF.findall(t))
    called.update(c.lower() for c in CALL.findall(t))
    need, todo = [], [i.lower() for i in set(IDENT.findall(t))]
    have_names = set(own)
    while todo:
        i = todo.pop()
        if i in have_names or i not in defines:
            continue
        f = provider(i, need)
        if f is None or f in need:
            continue
        need.append(f)
        have_names.update(info[f][0])
        todo.extend(info[f][1] - have_names)
    name = ex[:-4].lower()
    with open(os.path.join(DST, name + "_files.txt"), "w") as fh:
        fh.write("\n".join([x + ".for" for x in sorted(need)] + [ex]) + "\n")
    n += 1
print(n, "manifests in", DST)
