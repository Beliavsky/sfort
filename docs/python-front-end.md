# A Python front end for sfort?

Notes from a discussion (2026-12-15) about whether sfort could accept Python
with NumPy and translate it to Fortran that gfortran compiles, as
`--compile` does for Fortran, and how that relates to
[python-to-fortran](https://github.com/beliavsky/python-to-fortran)
(`xp2f.py`) and [pyccel](https://github.com/pyccel/pyccel).

## What the backend reuses, and what it does not

`--compile` parses the Fortran source again. `sf_typing` reads the declared
types, kinds and ranks into its own symbol tables. Then `sf_emit_fortran`
writes the tree back out as Fortran, lowering a few features gfortran lacks
(enumerations, VALUE arrays, parameterized derived types). See DESIGN.md,
"The Fortran backend". That is about 6,000 lines, and all of it assumes that
types are already declared. That's fine for Fortran, which declares them.

The hard part of Python to Fortran comes before that: inferring the types,
ranks and shapes, and mapping NumPy's rules. That is what `xp2f.py` does,
and sfort has nothing for it.

## A Python front end inside sfort

It would need:

- **A Python parser written in Fortran.** Indentation-based blocks, a
  manageable subset, roughly 2,000 to 3,000 lines. This duplicates Python's
  own `ast` module.
- **Type, rank and shape inference.** New work, and the core of the problem.
- **A lowering into sfort's syntax tree** for zero-based indexing and
  negative indices, half-open slices, views versus copies, broadcasting,
  floor division for `//` and `%`, tuple returns, lists and dicts.
- **Then the existing typing pass and emitter**, nearly unchanged.

That would mostly be rewriting `xp2f.py` in Fortran, and the semantic gaps
would still be there.

## Requiring type annotations (as pyccel does)

Annotations remove the hardest part, inferring types across the whole
program:

- **Signatures are given.** `def f(x: 'float[:,:]', n: int) -> float` maps
  straight onto Fortran dummy declarations: an assumed-shape array `x(:,:)`,
  an INTEGER `n`, a REAL result.
- **Local variables become easy.** With typed arguments, each local's type
  follows from its first assignment, read top to bottom through one
  procedure. That's simple forward typing. A variable whose type changes is
  rejected, as pyccel does.
- **The translation becomes mostly syntax-directed.** Each Python construct
  maps onto a node of sfort's syntax tree, much as the Fortran parser builds
  it. After that, sfort's compiler, VM and backend need no changes.

What stays hard:

- **The parser.** In Fortran it is moderate work (indentation, the
  expression grammar, slices, keyword arguments). In Python it comes free
  from `ast`.
- **NumPy's rules, with or without annotations:**
  - indexing: zero-based indices, half-open slices, and negative indices,
    which need `size(x)+i` at run time unless they are constants;
  - arithmetic: floor `//` and `%` where Fortran truncates; broadcasting;
  - aliasing: slices are views, so `b = a[1:3]; b[0] = 5` changes `a` and
    needs a pointer;
  - Python features: arbitrary-precision ints, `print` formatting (float
    repr, NumPy array layout), lists that grow, tuples;
  - library coverage: a table mapping `np.*` functions onto Fortran
    intrinsics or helpers.

  Pyccel limits these by restricting the subset, and a front end in sfort
  would have to do the same.

## Where the work is best done

Fortran source is already the interchange format: sfort takes it as input,
runs it with checks, and translates it with `--compile`. So a front end
written in Python, using `ast` plus annotations, that emits Fortran gets
almost everything a front end inside sfort would:

- sfort runs the output in its VM with run-time checks;
- it compares the output with gfortran's;
- it builds the output through the backend.

All for a fraction of the work. Building the front end into sfort only pays
for a single self-contained Fortran tool, for example a REPL that accepts
typed Python directly.

Pyccel already translates annotated Python to Fortran. A new front end would
mostly add what sfort brings: a checked interpreter for the same code, and
comparison with gfortran.

## Cheaper ways sfort can help now

1. **Use sfort to check what `xp2f.py` generates.** This works today: run
   the generated `.f90` with sfort, as well as building it with gfortran.
   sfort's run-time checks find translation bugs that a gfortran build
   without `-fcheck` misses:
   - a variable used before it is defined;
   - an out-of-bounds index, such as an off-by-one from the `i+1` mapping;
   - INTEGER overflow (Python ints don't overflow, Fortran's do);
   - unallocated arrays.

   `--run-diff` could add sfort as a third runner. It also gives a REPL on
   the translated code.
2. **Add small features to sfort** that the generated code needs, if it hits
   sfort's unsupported list. That is ordinary sfort work, tested against
   gfortran.
3. **Zero-based arrays.** Fortran lets an array start at 0
   (`real :: x(0:n-1)`, and a dummy can be declared `x(0:)`). That could
   replace the `i+1` rewriting in many places, though negative indices
   still need `size(x)+i`.

## Recommendation

Add an annotated mode to `xp2f.py`, so that inference is replaced by
declared types where they are given. Then use sfort as the checker and
runner for its output.

If a front end inside sfort is still wanted, start with a small subset
(scalars, 1-D and 2-D float arrays, loops, functions), lowered onto the
existing syntax tree. That would show the real cost before going further.
