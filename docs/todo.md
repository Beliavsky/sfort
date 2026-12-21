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

## Backend: pointer and ASSOCIATE abbreviations

Programs often name an array section or a component with a pointer
(`p => a(i,:)`) or an ASSOCIATE (`associate (p => x%grid%u)`) to shorten
the code. A pointer needs TARGET on what it points to, and a variable with
TARGET may be aliased by any compatible pointer, which can keep the
compiler from holding values in registers, hoisting loads or vectorizing;
a pointer to a section is also not known to be contiguous. An associate
name needs no TARGET and is known to be its selector, so it costs less, if
anything (compilers build a descriptor for a section selector, and gfortran
has had occasional bugs there).

Proposed option (`--pointer-aliases=associate`): a pointer used only as an
abbreviation becomes an ASSOCIATE of its target, and TARGET goes from a
variable no other pointer (nor C_LOC) refers to. As readable as before,
without the aliasing. Writing the selector out at each use instead (more
verbose) only if timings show ASSOCIATE itself costs something.

Safe only where the alias always means what was written when it was made:
- The bounds are fixed at association: after `p => a(i,:)` a change of
  `i` does not move `p`, so nothing in the target's subscripts (nor an
  allocation of it) may change while the alias is in use.
- The pointer is associated once and never reassociated, nullified,
  passed where it may change, returned, saved or stored, and every use is
  in that region.
- Not for an expression selector (`associate (s => f(x) + 1)`): written at
  each use it would be computed again.
- Lower bounds: `p => a` keeps those of `a`, a section's start at 1; whole
  arrays, whole sections and components are exact, `p => a(2:5)` would
  need its indices shifted and is left alone.

First timing tests, without changing sfort: kernels using a pointer alias,
an ASSOCIATE alias and the section written out, built with gfortran and
ifx at `-O2` and `-O3`.

Proposed 2026-12-21.

## Backend: POINTER arrays that could be ALLOCATABLE

Code written before Fortran 2003 (and TR 15581) used POINTER where
ALLOCATABLE was not allowed: dummy arguments, function results, derived-type
components; Numerical Recipes in Fortran 90's `reallocate` is an example.
An ALLOCATABLE is freed at the end of its scope (no leaks), is known not to
alias anything and to be contiguous (faster code), and its errors are
easier to check. Proposed option: such pointers written as ALLOCATABLE,
where the whole program shows it keeps the meaning.

Pointers that exchange values (by argument association or pointer
assignment) form a group, converted together or not at all. A group
qualifies when its pointers are only allocated and deallocated: never
`p => x` or `q => p`, no C_LOC, no `associated(p, q)`; NULLIFY and
`=> null()` only where the pointer is known unallocated (they go);
`associated(p)` becomes `allocated(p)`. An assignment `p = expr` already
needs matching shapes, so it means the same for an ALLOCATABLE.

In order, each with tests:
1. Local variables and function results (`p => f(x)` in the callers
   becomes `a = f(x)`, where leaks are commonest).
2. Dummy arguments, when every actual argument is converted too.
3. Derived-type components, the risky case: assigning a type copies a
   POINTER component's address (the copies share the memory) but an
   ALLOCATABLE component's data. Only for a type never assigned whole nor
   copied by a structure constructor or a call that may copy it.

First: count the cases in the codes sfort is tested on (`compare_manifests.py`
manifests, NR90), and time a few conversions.

Proposed 2026-12-21.

## Backend: assumed-size dummies as explicit-shape

`x(*)` written as `x(E)`, E an expression of dummies and constants (for a
dummy of several dimensions, the last: `a(lda,*)` as `a(lda,n)`). Explicit
shape and assumed size are both passed by sequence association, so callers
do not change (an element `a(k)` is still a valid actual argument). The
gain: `-fcheck=bounds` checks the last dimension, whole-array operations
are allowed (`x = 0`, `sum(x)`, `print *, x`), and the declaration says how
big the array is; the code compiled is the same.

Correct when both hold:
1. The procedure references only elements 1 to E, also through the
   procedures it passes `x` to.
2. Every call passes at least E elements, from the actual element to the
   end of the actual array (F2018 15.5.2.11); otherwise the program is no
   longer conforming (the "dummy longer than the actual" bugs of
   Burkardt's codes).

E from analysis, not from the documentation: the subscripts of `x` and
the bounds of the loops around them as linear expressions of the dummies
(`do i = 1, n` with `x(i)` gives `n`; a BLAS stride, `1 + (n-1)*abs(incx)`;
LAPACK's workspace query writes `work(1)` with `lwork = -1`, so
`max(1, lwork)`), giving up on anything not linear (an index read from
data, indirect addressing, a bound computed in the procedure). Condition
2 proved where it can be (the caller declares `a(n)` and passes that `n`);
otherwise a level of the option that relies on sfort's run-time check
over the test runs (each call passes at least E elements, each access is
within E), which is evidence for those inputs, not proof.

Assumed shape (`x(:)`) is the more modern target, the procedures being in
modules already, but it changes the callers (`a(k)` becomes `a(k:)`, a
2-D actual for a 1-D dummy is reshaped, a non-contiguous actual may be
copied): a later step, on the same analysis.

Proposed 2026-12-21.

## Backend: assumed-shape wrappers of explicit-shape procedures

For a library (`--library-module`, or the module of a file's procedures):
beside a procedure whose dummies include array extents, a wrapper taking
the arrays assumed-shape and passing the extents from SIZE, so that
`call r8vec_print(n, x, title)` can be `call r8vec_print(x, title)`. The
original is unchanged and the wrapper only calls it, so the risk is low.

    subroutine r8vec_print_a(x, title)
      real(dp), intent(in) :: x(:)
      character(*), intent(in) :: title
      call r8vec_print(size(x), x, title)
    end subroutine

An extent dummy (`n`) is one that appears in array bounds, is INTENT(IN)
and is never assigned (a loop bound is fine). No wrapper where it is
changed or returned, or where the arrays are assumed-size. Leading
dimensions: `a(lda,n)` with a separate `m` (the m-by-n block of an
lda-by-n array) passes `lda = size(a,1)` and keeps `m`, or drops `m` where
the analysis shows `m` and `lda` play those roles (which subscripts each
one bounds, as in the assumed-size item above).

The wrapper checks that the dimensions are correct and consistent before
the call, and stops with ERROR STOP (allowed in PURE procedures since
F2018, so a wrapper of a PURE procedure is PURE) and a message naming the
procedure, the argument and the sizes, as
`r8vec_dot: size(y) = 5, expected 4 = size(x)`:
- Arrays sharing an extent: `x(n), y(n)` takes `n = size(x)` and checks
  `size(y) == n`.
- Expressions: `z(n+m)` checks `size(z) == size(x) + size(y)`; `w(2*n)`
  solves for `n` from one array and checks the others.
- Dimensions of one array: `a(n,n)` checks `size(a,1) == size(a,2)`;
  `a(lda,n)` with `m` kept checks `m <= size(a,1)`.
- Extents still passed: each array they bound is checked against them,
  and a negative one rejected where the arrays need it non-negative.
- Exact sizes: the original accepts any actual with enough elements, but
  a wrong size given to a wrapper is almost always the caller's error, so
  it requires equality (at least, where the original documents a minimum,
  as for a workspace).

A non-contiguous section passed to the wrapper is copied in and out for
the explicit-shape call: correct, slower; the wrapper's comment says so
(no CONTIGUOUS, which would move the copy to the caller).

Function results: `r(n)` becomes `r(size(x))`. Names: a generic interface
of the original name with both specifics, so that the old and the new call
both work, where the two are distinguishable (F2018 15.4.3.4.5: the extent
the only INTEGER scalar dropped, or the arguments differing in type or
rank); otherwise the wrapper gets a suffix. Later: workspace arrays
(`work(lwork)`) allocated in the wrapper and dropped from its arguments,
which needs telling workspace from output.

Tests: programs calling both forms with the same output, wrong sizes
stopping with the message (error tests), `EMIT-CONTAINS` for the checks.

Proposed 2026-12-21.

## Backend: OPEN(NEWUNIT=) for free-unit searches

Older code finds a free unit with a procedure that tries units in a loop,
`inquire ( unit = i, opened = lopen, iostat = ios )` for i = 1 to 99
(Burkardt's `get_unit`, in some 460 of his files; others call it `lun`,
`free_unit`, ...), then opens the file on it. Proposed option
(`--newunit`):

    call get_unit ( iunit )
    open ( unit = iunit, file = filename, status = 'old', iostat = ios )

becomes `open ( newunit = iunit, file = filename, status = 'old', iostat =
ios )` (F2008), where:
- the call and the OPEN pair up: the same variable, nothing between them
  using or changing it;
- the procedure called is a free-unit search, known from its body (it only
  sets its argument from an INQUIRE (UNIT=, OPENED=) loop), not its name;
- nothing depends on the unit's value: NEWUNIT gives a negative number, so
  a test such as `iunit < 1`, or printing the unit, keeps the code as it
  is; `if ( iunit == 0 )` (no free unit) becomes dead and goes.

A procedure no call then needs is left out, or, in a library module,
kept PRIVATE.

A second level (`--newunit=all`): units given as a literal or a named
constant. Units are global to the program, so every reference to the unit
(OPEN, READ, WRITE, CLOSE, INQUIRE, REWIND, BACKSPACE, ENDFILE, FLUSH,
WAIT) is rewritten together, or none:
- A literal confined to one procedure (its OPEN, its I/O and its CLOSE
  there, no other reference to that number in the program): a local
  variable takes it, `open ( newunit = u10, ... )`.
- A named constant (`integer, parameter :: data_unit = 10`) referenced
  only by its name becomes a variable set by the OPEN (a module variable
  where the constant is a module's), the most natural case; references by
  the name and by the literal together are rewritten together or not at
  all.
- Never: the preconnected units (5, 6, 0) and units used without an OPEN
  (gfortran's `fort.10`); computed units (`10 + i`) or ones passed in
  variables the analysis cannot follow; a unit opened again without a
  CLOSE before on every path (OPEN on an open unit reconnects it or changes
  its specifiers; NEWUNIT would make a new one); a unit whose value is used
  (printed, compared).
The gain is mostly in libraries, where a hard-coded unit 10 collides with
the user's unit 10; in a library written alone (users' code unseen) only
the case confined to one procedure applies.

Priority: before the Burkardt modules are published (see the next item):
each of those libraries now exports its own `get_unit`, so a program using
two of them has an ambiguous name.

Proposed 2026-12-21.

## Burkardt modules: before publication

`tools/burkardt_modules.py` converts 522 of the 647 test programs
(2026-12-21). Before publishing the result as Burkardt-Fortran-Modules:
1. The failures that are likely the tool's: tests whose output differs
   with a fixed seed (19), COMMON blocks a library and its test share,
   written as a module by both runs (5), tests of several files (21).
2. `--newunit` (above).
3. Helpers copied into many libraries (`timestamp`, `r8vec_print`,
   `i4_uniform_ab`, ...) PRIVATE where a module does not document them as
   its own, so that programs using several modules do not get ambiguous
   names.
4. One clean full run, then a permanent directory for the output and its
   README (license notes: codes that state none or carry another author's
   copyright notice are listed).

Proposed 2026-12-21.

## A branch allowing other languages

sfort stays in Fortran; a branch could use C where Fortran cannot do the
job (calls of compiled libraries through libffi, threaded VM dispatch, the
REPL's line editing, signals), later a JIT, and TypeScript for an editor
client. See [other-languages.md](other-languages.md).

Proposed 2026-12-21.
