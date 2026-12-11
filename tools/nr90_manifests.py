"""Set up Numerical Recipes in Fortran 90 for tools/compare_manifests.py:
copy recipes, examples, the support modules and data into one directory
and write a manifest per example driver, xname_files.txt, listing nrtype,
nrutil, nr, the recipes it needs (transitively, modules before their
users) and the driver."""
import os
import re
import shutil
import sys

SRC = sys.argv[1]   # c:/fortran/numerical_recipes/f90
DST = sys.argv[2]   # scratch directory

if os.path.isdir(DST):
    shutil.rmtree(DST)
os.makedirs(DST)
for sub in ("recipes", "examples", "data"):
    for f in os.listdir(os.path.join(SRC, sub)):
        shutil.copy2(os.path.join(SRC, sub, f), os.path.join(DST, f))

recipes = sorted(f[:-4].lower() for f in os.listdir(os.path.join(SRC, "recipes")) if f.lower().endswith(".f90"))
recipe_set = set(recipes)
BASE = ["nrtype", "nrutil", "nr"]

IDENT = re.compile(r"[A-Za-z_][A-Za-z0-9_]*")
USE = re.compile(r"^\s*use\s*(?:,\s*intrinsic\s*::\s*)?(\w+)", re.I | re.M)
MODDEF = re.compile(r"^\s*module\s+(?!procedure\b)(\w+)", re.I | re.M)


def text_of(name):
    return open(os.path.join(DST, name + ".f90"), encoding="latin-1").read()


def strip_comments(t):
    out = []
    for line in t.split("\n"):
        # (Comments only: "!" in strings is rare in these sources.)
        out.append(line.split("!")[0])
    return "\n".join(out)


info = {}
module_file = {}
for r in recipes:
    t = strip_comments(text_of(r))
    mods = [m.lower() for m in MODDEF.findall(t)]
    uses = [u.lower() for u in USE.findall(t)]
    idents = set(i.lower() for i in IDENT.findall(t))
    info[r] = (mods, uses, idents)
    for m in mods:
        module_file[m] = r


def deps_of(name, t=None):
    if t is None:
        mods, uses, idents = info[name]
    else:
        t = strip_comments(t)
        uses = [u.lower() for u in USE.findall(t)]
        idents = set(i.lower() for i in IDENT.findall(t))
    d = set()
    for u in uses:
        if u in module_file:
            d.add(module_file[u])
    for i in idents:
        if i in recipe_set and i != name:
            d.add(i)
    return d - set(BASE)


def closure(start_text):
    need = set()
    todo = list(deps_of(None, start_text))
    while todo:
        r = todo.pop()
        if r in need:
            continue
        need.add(r)
        todo.extend(deps_of(r) - need)
    return need


def order(files):
    # Files defining modules first, each after the files whose modules it uses.
    done, out = set(BASE), []

    def visit(f, stack):
        if f in done or f in stack:
            return
        stack.add(f)
        for u in info[f][1]:
            mf = module_file.get(u)
            if mf and mf in files:
                visit(mf, stack)
        stack.discard(f)
        done.add(f)
        out.append(f)

    for f in sorted(files, key=lambda f: (0 if info[f][0] else 1, f)):
        visit(f, set())
    return out


n = 0
for ex in sorted(os.listdir(os.path.join(SRC, "examples"))):
    if not ex.lower().endswith(".f90"):
        continue
    t = open(os.path.join(SRC, "examples", ex), encoding="latin-1").read()
    need = closure(t)
    files = BASE + order(need) + [ex[:-4]]
    name = ex[:-4].lower()
    with open(os.path.join(DST, name + "_files.txt"), "w") as f:
        f.write("\n".join(x + ".f90" for x in files) + "\n")
    n += 1
print(n, "manifests in", DST)
