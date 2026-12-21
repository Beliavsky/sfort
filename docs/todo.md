# To do

Work decided on but not started.

## Copies carry "not yet set" instead of failing

sfort stops a program at the first reference to an undefined variable or
element. An assignment that copies an array whole, of which only some
elements were set, is such a reference, though the elements not set are
never used afterwards. Four of John Burkardt's programs stop there:
`linpack_bench` (`ALU(1:lda,1:n) = A(1:lda,1:n)`, row `lda` = n + 1 never
set), `hankel_cholesky`, `codepack` and `hypergeometric` (see
[code-bugs.md](code-bugs.md)). The standard forbids the reference (F2018
19.6.6), but gfortran and ifx do not check it, and the copies are harmless.

The idea: a plain copy (an assignment whose expression is only a variable,
element or section, and argument passing) copies each element's undefined
state along with its value, as valgrind does, and the error is reported
only when an undefined value is used in an operation, printed, or tested.
Points to settle first:
- how the VM records undefined elements, and what the copy ops (`OP_AMOVE`,
  section copies, `OP_MOVX`) would cost to carry it;
- whether this is the default or an option (`--lenient-undefined`), since
  it reports some bugs later, further from their cause;
- the same for scalars (`k = i` with `i` undefined, as in asa205's swap).

Proposed 2026-12-19, after the Burkardt comparison of that date.

## Backend: OPTIONAL arguments the whole program decides

For a complete program, the backend could specialize OPTIONAL dummies by
how the calls use them, as it already infers INTENT and PURE from the
calls: where every call passes `x`, drop OPTIONAL and write `present(x)`
as `.true.`; where no call does, remove the dummy (and the code that only
`present(x)` reaches) and write `present(x)` as `.false.`, then fold the
IFs that become constant. Interfaces get simpler, default-value branches
(`if (present(tol)) ... else ...`) collapse, and INTENT and PURE get more
precise; the speed gained is small. An option (`--fold-optional`), as the
result fits only this program.

First version:
- only procedures whose every call is seen: not in a generic interface
  (dropping a dummy can make specifics ambiguous or change resolution),
  not an actual argument, procedure-pointer target, type-bound procedure
  or BIND(C), not called from a unit copied as written;
- remove a never-passed dummy only when each reference to it is inside an
  `if (present(x))` block or is `present(x)` (and `merge(x, d,
  present(x))`); rewrite the calls that name it by keyword.

Then: presence passed on, `call g(x)` with `x` optional in the caller
making `g`'s dummy present exactly when the caller's is, by a fixed point
over the call graph (most of the gain in layered library code). Before
starting, count how often optional dummies in the published codes tested
are always or never passed.

Proposed 2026-12-20.

## Backend: simpler ALLOCATE statements

The backend writes ALLOCATE as given. Three rewrites, each exact only
under conditions to check:

- `allocate (x(n))` followed by `x = scalar` becomes
  `allocate (x(n), source=scalar)` (a scalar SOURCE= for an array is
  F2008). Exact, so it could be the default.
- `allocate (x(size(y,1), ..., size(y,r)))` (or `size(y)` for rank 1)
  becomes `allocate (x, mold=y)` when x and y have the same rank, type and
  kind (not CHARACTER; MOLD= needs type compatibility, and copying the
  shape of an INTEGER array into a REAL one is common), y's lower bounds
  are 1 (explicit shape with default bounds, or an assumed-shape dummy
  without declared bounds; an ALLOCATABLE or POINTER y can seldom be
  proved), and the statement has no STAT=, ERRMSG= or other object.
  Exact, so it could be the default.
- `allocate (x(n))` followed at once by an intrinsic assignment to the
  whole of x (`x = expr`, not `x(:) = ...`; unlabeled, nothing between)
  drops the ALLOCATE, allocation on assignment giving x the shape and
  lower bounds of expr: when the ALLOCATE has lower bounds 1, no STAT=,
  ERRMSG=, SOURCE= or type-spec, x is not deferred-length CHARACTER,
  polymorphic or a coarray, and expr's lower bounds are 1 (any expression
  but a whole array that may have other bounds). The shapes need not
  match: the original reallocates then too. An option
  (`--allocate-on-assignment`), as code built with `-fno-realloc-lhs`
  would break.

Proposed 2026-12-20.

## Backend: loops written as array operations

An option (`--array-ops`) to write DO loops as array operations, as
`c:\python\fortran\xarray.py` does on the text (its rules, and its examples
in `xarray_examples/` and `xarray*.f90`, are a list to start from; they
could become test programs). The backend can do it more surely than a
script: it knows each expression's type and rank, which names are arrays,
which functions are intrinsic, elemental or pure, and what a statement may
define. Tested as `--named-constants` is, by the whole backend suite with
the option.

What a rewrite must check:
- dependence: an array assignment evaluates its whole right side first, a
  loop does not (`a(i) = a(i-1) + 1` is a recurrence); each element read
  must be the one written or one the loop never writes; care with names
  that may alias (dummies, POINTER, TARGET, EQUIVALENCE);
- the DO variable after the loop (n+1, or where EXIT left it): assign it
  if anything reads it, or leave the loop;
- the body: no CALL, I/O (but see below), EXIT, CYCLE or branch out, and
  only elemental or pure intrinsic functions;
- reductions: a min/max loop that keeps its starting value when it runs
  no times differs from MINVAL (HUGE); `if (x(i) > best)` keeps the first
  of equal values as MAXLOC does, `>=` the last; NaN comparisons;
- order of operations: gfortran's SUM and DOT_PRODUCT add in order, as a
  loop does; MATMUL is blocked, its last digits differ.

Tiers:
1. exact: element-wise loops with no dependence, nested too (to whole
   arrays or sections); fills and constructors; I/O loops as implied DOs
   (one record per iteration only where the format allows it); COUNT,
   ANY, ALL, FINDLOC;
2. exact under the conditions above: SUM, PRODUCT, masked sums,
   MINVAL/MAXVAL, MINLOC/MAXLOC; RANDOM_NUMBER of an array (check that
   gfortran takes the stream in element order, as the scalar calls do);
3. changes digits: MATMUL, nested SUM, SPREAD and TRANSPOSE patterns; a
   further option or not at all.

A first version: tier 1 and the simpler tier 2 reductions on loops of
rank 1. Most of the work is the dependence check (perhaps 800 to 1500
lines with tests).

Proposed 2026-12-20.

## Backend: array operations written as loops

The reverse of the item above, as `c:\python\fortran\xto_loop.py` does on
the text: an option (`--loops`) to write array operations as DO loops, to
see whether it makes the generated code faster.

First measure, without changing sfort: run `xto_loop.py` (and `xarray.py`
for the other direction) on benchmark programs, build the original and the
rewritten source with `gfortran -O2` and `-O3`, check the outputs agree
(`--run-diff`) and time both. Worth doing in the backend only if that
shows a gain. Expected: little difference for simple element-wise code,
which gfortran already compiles to loops; gains where a loop avoids a
temporary (overlapping assignments such as `a(2:n) = a(1:n-1)`, SPREAD and
other array-valued intrinsics or functions in an expression, SUM with a
complicated MASK), from fusing statements into one pass, and from no
shape check of allocation on assignment in a hot loop over small arrays;
losses on MATMUL of large matrices, where gfortran's library routine is
blocked (for small ones it inlines MATMUL already,
`-finline-matmul-limit`).

In the backend the rewrite is always possible, but must keep the meaning:
the right side evaluated before any element is stored (a temporary where
the sides may overlap), zero-size arrays, MINLOC/MAXLOC ties, SUM adding
in order. Tested by the backend suite with the option, as the others.

Proposed 2026-12-20.
