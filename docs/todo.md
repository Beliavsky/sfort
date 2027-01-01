# To do

Work decided on but not started.

## Copies carry "not yet set" instead of failing

Done (2026-12-27), as the default: an assignment whose expression only
names a variable, or a section of an array, of the variable's type copies
each value with whether it is defined (DESIGN.md, Storage), so
`linpack_bench`, `hankel_cholesky` and `hypergeometric` run as with
gfortran; `codepack_test` now stops at a real bug of its own
(code-bugs.md). CHARACTER scalars and copies with a conversion of type or
kind followed (2026-12-29), though none of the 33 Burkardt programs stopped
by an undefined value then (results_manifests_20261219_2215.jsonl) is helped:
they stop at bugs of their own, or at copies of single elements (`ufull(i,j)
= u(k)`, `r = r_stack(istack)`), whose values are printed later anyway. Not
covered: deferred-length CHARACTER (scalars and arrays), elements, and
components of derived types (structure assignment already copies the
defined flags of ALLOCATABLE components).

## -finit-local-zero and -fno-automatic

Done (2026-12-29), as gfortran's options. Left: the run-time error for an
undefined local could mention them; gfortran's `-finit-derived` (components
of derived types) is not taken. With both options, 25 of the 31 comparable
Burkardt programs stopped by unset variables match gfortran; of the rest,
kmeans, walker_sample and pyramid_felippa_rule read memory from ALLOCATE
never set, polynomial, polyominoes and r8lib stop at index errors already in
code-bugs.md (polyominoes' unset `mq` made 0 empties `q`, and gfortran
`-fcheck=all` stops there too), and test_zero and qr_solve differ in
rounding (problem 18 is `(x-1)**7` written term by term near 1).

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

Done in part (2027-01-01) as `--assumed-shape-wrappers`: the wrappers go
in a module of their own, `<module>_as`, after the module of procedures (a
library's too), which uses it and makes its public entities its own, with
a generic interface of the original name and its wrapper (`total_as`), so
the original module is unchanged; bounds that are dummies, constants or
named constants, constant lower bounds, `a(lda, n)` with `lda =
size(a, 1)`, arrays sharing a bound checked (ERROR STOP naming the
wrapper), functions with scalar non-CHARACTER results; those not wrapped
listed in the module's header with the reason (test
backend_shape_wrappers; r8lib 348 wrapped, 34 not). Left, from the plan
below: messages giving the sizes, bounds that are expressions (`w(2*n)`)
solved and checked, `a(n,n)` checked square, `m <= size(a,1)` for a kept
`m`, PURE wrappers of PURE procedures, array results `r(size(x))`, and
workspace arrays.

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

## Backend: explicit-shape dummies instead of assumed-shape

An option (`--explicit-shape`) writing each assumed-shape dummy `a(:,:)`
as explicit-shape, `a(n1_a, n2_a)`, its extents new INTENT(IN) INTEGER
dummies after the others (so positional and keyword calls still line up),
and each call of the program passing `size(x,1), size(x,2)`. The reverse
of the wrappers above. Assumed shape is generally better Fortran, but
explicit shape is easier for everything outside it: a BIND(C) procedure
then takes a pointer and extents rather than a C descriptor
(`CFI_cdesc_t`); f2py, Fortran 77 callers and wrapper generators handle
`n, a` best; and C code translated from it (see "scalar Fortran" below)
maps the dummy to a pointer one to one.

- A declared lower bound stays: `a(0:)` becomes `a(0:n1_a-1)`; in the body
  `size(a)`, `shape(a)` and `ubound(a)` become the extents.
- A non-contiguous actual (a section with a stride) is copied in and out
  by the compiler for the explicit-shape call: correct, slower. sfort sees
  which actuals are sections, so `--verbose` lists where a copy appears.
- Not rewritten: procedures whose interface others fix (passed as an
  argument, the target of a procedure pointer, type-bound, separate module
  procedures: the `fixed_interfaces` of sf_unused), ALLOCATABLE and
  POINTER dummies (deferred shape) and assumed-rank ones.
- An OPTIONAL array absent: its extents passed as 0 (an absent
  explicit-shape dummy is fine while not referenced).
- Generics: the specifics stay distinguishable (type and rank unchanged).
- A library (no main program; `--library-module`), whose callers the
  backend cannot change: the explicit-shape procedure as a worker, and
  under the original name an assumed-shape wrapper passing the extents
  from SIZE, as in the item above (whose checks it can share).

Tests: the backend suite with the option (outputs unchanged), and
`EMIT-CONTAINS` lines for the extents passed and declared.

Proposed 2026-12-26.

## Backend: scalar Fortran, a step towards C

An option (`--emit-fortran=scalar`, say) lowering the program to a subset
of modern Fortran with no array operations, assumed-shape dummies or
internal procedures, but with simple modules (variables, named constants,
procedures; PUBLIC and PRIVATE), simple derived types (below), free form,
END DO, DO WHILE and IMPLICIT NONE, and perhaps ALLOCATE of arrays of
intrinsic type (C has malloc). No feature obsolescent or deleted in
Fortran 2018: no COMMON, fixed form, ENTRY, statement functions, computed
GO TO or assumed-length CHARACTER functions. Such code is close to C, and
a C emitter of our own would map nearly every construct one to one: a
module variable a global (`mod_x`, declared `extern` in the module's
header, or `static` where PRIVATE), a module procedure a function with the
module's prefix, USE an `#include` of the header, a named constant a
`static const`.

Simple derived types are those whose components are scalars of intrinsic
type, arrays of constant shape, and simple types: in effect the types that
may be BIND(C), Fortran 2003's interoperable subset, whose C struct the
standard defines, with CHARACTER(n) components too (`char[n]`, blank
padded, no NUL). COMPLEX becomes C99 `_Complex` (or a struct of two),
LOGICAL an integer of its size; an array component `a(3,4)` becomes
`a[4][3]` (or flat, with an index macro); default initialization a
designated initializer or an init function. Assignment is struct
assignment (with no allocatable or pointer components, no deep copy), a
structure constructor a compound literal, a dummy a pointer to the struct,
an array of them an array of structs, and the output of a whole object
its components. The lowering can write BIND(C) on them (CHARACTER(n)
components as arrays of CHARACTER(1), the same layout), so that gfortran
checks each is interoperable; and later a gfortran main program calling
procedures of the C emitter through BIND(C) tests the struct layouts.
Not EXTENDS (later, perhaps, the parent as the first member), type-bound
procedures, finalizers, allocatable or pointer components, parameterized
or polymorphic types.
(f2c, which takes only Fortran 77, is not an option with modules; modules
are also easier to translate than COMMON, whose blocks each unit may lay
out differently.)

The value is mostly in the lowering passes, which gfortran can check as it
checks the backend now (the output compiled and run, compared byte for
byte, over the backend suite); a C backend written directly would lack
that oracle while each pass is built. Roughly from easiest to hardest:

1. array expressions and array intrinsics (SUM, MATMUL, MINLOC, ...) as
   loops, with a temporary where the sides may overlap (see "array
   operations written as loops" above);
2. assumed-shape dummies as explicit-shape with extent arguments
   (`--explicit-shape`, above), and sections passed as arguments (copy in
   and out, or a stride argument);
3. generics resolved to specifics (the backend knows them), and defined
   operators and assignment to calls of their procedures, so that modules
   hold only variables, named constants, simple types and procedures;
4. internal procedures lifted out to their host's module, the host
   variables they use passed as arguments; OPTIONAL as a present flag per
   argument;
5. derived types other than simple ones (above) flattened into their
   leaves where their components allow (as sfort stores them, `x%comp`),
   arrays of them too;
6. ALLOCATABLE arrays: kept as the ALLOCATE extension, or refused.

Refused, as the backend refuses units it cannot translate: polymorphism,
most POINTER use, deferred-length CHARACTER, parameterized derived types,
coarrays.

Caveats: the C emitter and a small run-time library (formatted I/O,
COMPLEX, CHARACTER assignment and comparison with blank padding) are ours
to write. Modern code leans on allocatables and derived types, so the
measure is how much published code lowers completely.

First experiment, a few days: only items 1 and 2, refusing anything else
outside the subset. Measure the fraction of the backend suite that
lowers, and whether the output still matches gfortran. Go on to the C emitter,
with simple derived types as structs, only if that looks promising.

Proposed 2026-12-25; modules instead of COMMON, and simple derived types
as C structs, 2026-12-26.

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

Done 2026-12-21 (`--newunit`): the call and the OPEN pair where the next
statement of the block mentioning the variable is the OPEN; a test of the
unit's value before it (`if ( iunit == 0 )`) keeps the code as written for
now. Left: the PRIVATE search in a library module, and the level below.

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

## Backend: precision-generic code (single-precision check, --real-kind, several kinds)

Decided 2027-01-01, in this order:

1. Single-precision check of the Burkardt modules regenerated with the
   `_rk` literals (`1.0d+00` as `1.0_rk` where `rk = kind(1.0d+00)` is
   visible): each `kind(<d literal>)` made single, each test built, run
   and its numbers compared with the double-precision output to about
   1e-3; sorted into same, agrees, differs, times out, and fails to build
   (with the line): `tools/burkardt_single_precision.py MODULES WORK`. The
   regeneration it needs was stopped for low memory and is to be run from
   cmd. Report in `docs/burkardt-single-precision.md`, with code bugs in
   `docs/code-bugs.md`.
2. Backend fixes for the hard-coded double precision the check finds
   commonest, such as `dble(x)` as `real(x, kind=rk)` where `rk` is the
   kind of double precision.
3. `--real-kind=NAME=KIND` (wp=real64): a kinds module defining the name;
   default REAL and COMPLEX, implicitly typed ones too, declared with it;
   REAL literals without a kind given it (`0.1_wp`); `real(i)`,
   `float(i)`, `cmplx(x, y)` given `kind=wp`; DOUBLE PRECISION made `wp`
   too unless asked to keep it (gfortran's `-fdefault-real-8` alone makes
   it 16 bytes). Reported, not converted: EQUIVALENCE and COMMON mixing
   REAL with INTEGER or LOGICAL; calls of procedures the files do not
   define (BLAS `sgemm`; a mapping to `dgemm` later); generic interfaces
   whose single and double specifics would coincide; TRANSFER and C
   interoperability on REAL values; a warning for unformatted I/O. A
   -Wextra warning for code that only works with `-fdefault-real-8` (a
   REAL actual for a DOUBLE PRECISION dummy).
4. Several precisions sharing an interface, as stdlib does with fypp
   (`--kinds=sp,dp`, `qp` opt-in): for a library the check shows
   precision-generic, one module per kind from the same text, differing
   only in the kind name's definition (`rk8 = real32`, `real64`,
   `real128`), so that calls between its procedures stay in their kind,
   and a module of generic interfaces renaming the specifics
   (`r8vec_sum_sp`, `r8vec_sum_dp`). Procedures with no REAL in a shared
   module, not copied; those whose kinds cannot be told apart by their
   arguments (`r8_pi()`) given only the suffixed names, listed in the
   header. Procedures only at first; derived types with REAL components,
   one type per kind, later.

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

Proposed 2026-12-21. Steps 2 and 3 done 2026-12-21: `--newunit`, and a
copied procedure public only in its home library (the library of its name,
or r8lib, i4lib, ...) and where something imports it; a test imports a copy
identical to the home's from the home. Copies that differ from the home's
(most `timestamp`s write the day as `i2`, the timestamp library's as `i2.2`)
stay public where tests import them. Step 4: `c:\fortran\Burkardt-Fortran-Modules`.
Codes that state no license (hyper_2f1) or have routines copyrighted by
Zhang and Jin (special_functions and 10 more) are kept, with a note in the
README the tool writes and in their fpm.toml (decided 2026-12-29; so does
burkardt_packages.py).

## A branch allowing other languages

sfort stays in Fortran; a branch could use C where Fortran cannot do the
job (calls of compiled libraries through libffi, threaded VM dispatch, the
REPL's line editing, signals), later a JIT, and TypeScript for an editor
client. See [other-languages.md](other-languages.md).

Proposed 2026-12-21.

## sfix: name the values whose parts are taken, as Python allows

`(a + b)%x`, `f(x)%comp`, `(s // t)(2:3)` and `[...](i)` are not Fortran
(sfort reports them, with the standard form), but code written by LLMs has
them, by analogy with Python. sfix could rewrite them with ASSOCIATE, which
needs no declaration and so no type:

```fortran
print *, (a + b)%x
```
becomes
```fortran
associate (ab => a + b)
    print *, ab%x
end associate
```

- For statements evaluated once: assignment, CALL, PRINT/WRITE, an IF
  statement, and the condition of an IF construct (the ASSOCIATE around
  the whole construct).
- Not a DO WHILE condition (evaluated on each pass) or an ELSE IF one
  (evaluated only when the branches before are not taken): moving the
  expression before them changes the program; report the line instead.
- The associate name from the expression where short (`ab`), otherwise
  `tmp`, not one of the names in scope.
- Tests in `tests/sfix/`.

Proposed 2026-12-21.

## Backend: names in the case they are written

The backend writes every name in lowercase (`totalSum` declared, `TOTALSUM`
used: `totalsum` throughout). An option (`--name-case=declared`) would write
each name as it is spelled where it is declared, or for a name without a
declaration (implicitly typed, a dummy typed implicitly, the dummy of a
statement function) where it first occurs:

- every reference in its scope the same: `totalSum`, `MeanVal`, a component
  `Xc` as in its type, a module procedure as in its module, the names the
  backend makes from it (`MeanVal_res`);
- intrinsic procedures and keywords in lowercase, as now;
- code written all in capitals (a file or unit with no lowercase letters
  outside comments and strings, as in most FORTRAN 77) in lowercase, as now;
  otherwise the option would keep `TOTAL` and `X(I)` in modern code.

Proposed 2026-12-21.

## -Wunreachable: warn about code that cannot run

Done (2026-12-26): `-Wunreachable` (the first statement without a label
after a RETURN, STOP, GO TO, EXIT or CYCLE) and, under gfortran's name,
`-Wzerotrip` (a DO loop whose constant limits give no iteration). Left:

- statements after an IF or SELECT CASE every branch of which leaves;
- an ELSE IF or CASE arm that an earlier arm already covers, as a second
  `else if (x > 0)` after `if (x > 0)`.

`-Wconversion` does not yet check the values of DATA statements, which
gfortran's does (`data x /0.45d-4/` for a default REAL `x`).

Not `if (.false.)` and conditions on named constants: those are written on
purpose (debug output switched off, configuration flags). The backend's
removal of `if (.false.)` code lists what it removes under `--verbose`.

Proposed 2026-12-21.

## -Wunused: warn about entities declared and never used

Done (2026-12-24 and 25): `-Wunused` (local variables), `-Wunused-parameter`
(named constants), `-Wunused-but-set-variable`, `-Wunused-dummy-argument`,
`-Wunused-private`, `-Wunused-label` and `-Wunused-only`; the backend leaves out unused local variables and
named constants, and variables named only by DATA. Left:

- a variable named only in a NAMELIST group nothing uses (gfortran reports
  it as unused; sfort reports the group under `-Wunused-private`);
- removing variables only set (the backend would have to remove their
  assignments too, whose right-hand sides may have side effects);
- running the removal after that of `if (.false.)` code, once there is
  one, which can leave more unused.

## -Wdead-store: warn about values assigned and never read

An opt-in warning for a dead store: an assignment whose value no path
reads, because the variable is assigned again, or the procedure ends,
before any reference to it.

```fortran
x = 0.0        ! dead: assigned again before a read
x = f(y)
```

gfortran reports only variables never read at all
(`-Wunused-but-set-variable`); GCC has no dead-store warning, Clang's
static analyzer has. One usually means a mistake: a result assigned to the
wrong variable, a misspelled name, an update overwritten before it is used.

- Liveness over each procedure: branches, loops (a value read on the next
  pass is read), GO TOs, early RETURN and STOP. The backend's analysis of
  the dummies a call changes on some paths has part of it.
- Not variables whose value is seen elsewhere: dummies with INTENT(OUT) or
  INOUT (or none), function results, module and COMMON variables, SAVE
  variables (read on the next call), TARGET and POINTER variables,
  EQUIVALENCE members, the host's variables that internal procedures use,
  VOLATILE and ASYNCHRONOUS ones.
- By default only stores of computed values; a dead store of a constant,
  often a deliberate initialization (`x = 0` before branches that all set
  x), only with `-Wdead-store=all`.

Proposed 2026-12-21.

## -Wunguarded-optional: OPTIONAL dummies used without present()

Done (2026-12-28), in -Wextra (not -Wall): a reference to an OPTIONAL
dummy where no enclosing test has found it present (feature-status.md,
Warnings). The two forms wrong whenever the dummy is absent were already
reported by -Wshort-circuit (`present(b) .and. b > 0`) and -Wmerge-guard
(`merge(b, 0, present(b))`). On M_strings and M_io (as copied into
M_matrix's dependencies) it reported seven references: six real (an
absent argument passed to `merge_str`, whose first dummy is not OPTIONAL;
`iostat = 0` with no test; `len(outstr)`; SELECT TYPE of an absent
dummy) and one through a variable (`fmt_local /= ''` implying
`present(format)`).

Still to do: follow a test through a LOGICAL variable assigned once
(`have_b = present(b)`), which would allow it in -Wall.

## Warnings: more -W options

The framework (`-W<name>`, `-Wno-<name>`, `-Wall`, `-Wextra`, `-Werror`,
`-Werror=<name>`; `sf_base`, `sf_warnings`) and the high-priority warnings
are done (2026-12-23): `-Wimplicit-save`, `-Winteger-division`,
`-Wprecision-loss`, `-Wcharacter-truncation`, `-Wshort-circuit`,
`-Wmerge-guard`, `-Wformat-reversion`, `-Wformat-unused`,
`-Wmaybe-uninitialized`, `-Wintent-out-unset`, and of style
`-Wunnamed-optional` (see "Optional arguments by keyword" below) and
`-Wattribute-statement` (feature-status.md); then (2026-12-25)
`-Wmissing-intent`, `-Wcould-be-intent-in`, `-Wcould-be-intent-out`,
`-Wconversion` and `-Wimplicit-open`. The
entries above for `-Wunreachable`, `-Wunused`, `-Wdead-store` and
`-Wunguarded-optional` would use it. Still to do for those done: the flow
analysis skips units with GO TO, and treats derived-type variables and the
arguments of procedures outside the file as set; `-Wcharacter-truncation`
and `-Wformat-*` know only constant lengths and sizes.

Medium priority: cheap, since the backend has the analysis already; the
warning reports what it would change.

- `-Wcould-be-parameter` (`--named-constants`);
- `-Wuse-without-only` (the ONLY lists the backend writes; `-Wunused-only`
  is done);
- `-Wintrinsic-shadow`, `-Wkeyword-name` (names hiding intrinsics, which
  `--rename-intrinsic-names` reports);
- `-Wduplicate-constant` (`--share-constants`);
- `-Wname-case` (with the name-case entry above);
- `-Wcould-be-allocatable`, `-Wcould-be-associate` (with the
  POINTER-to-ALLOCATABLE and pointer-abbreviation entries above);
- `-Wloop-runs-once`, `-Winfinite-loop`;

Left out: layout and style warnings (tabs, trailing blanks, semicolons,
quotes, keyword case, line length, indentation, `::`, bare END, `.lt.`,
`(/ /)`, labelled DO), which the backend rewrites anyway; and leaks,
allocation state, ACTION mismatches and recursive I/O, which sfort stops
on at run time.

Proposed 2026-12-21.

## Optional arguments by keyword

Positional optional arguments hide which are present (`call s(a, b, c)`),
and adding a dummy to `s` silently shifts their meaning; keywords document
the call and do not depend on the order.

Done (2026-12-23), for procedures with an explicit interface (module and
internal procedures, interface bodies, the specific a generic call
resolves to): `-Wunnamed-optional` (in `-Wextra`, not `-Wall`; with
`-Werror=unnamed-optional`, an error) reports an argument given to an
OPTIONAL dummy by position, and the backend writes it and every later
argument (a required dummy after an optional one too) with its keyword.

Still to do:
- Type-bound calls (not the passed object), procedure pointers and dummy
  procedures with an interface.
- sfix: a rewrite adding the keywords to the user's source, so the warning
  finds the calls and sfix fixes them.
- Intrinsics. `real(x, dp)`, `int(n, 8)`, `sum(a, 1)` and
  `index(s, t, .true.)` give optional arguments by position, the first two
  everywhere. Proposed: an option (`-Wunnamed-optional=all`) includes
  them; the backend names those whose meaning is not clear from the
  position (DIM, MASK, BACK, ...) but not KIND.

Proposed 2026-12-22.

## and, or, not as .and., .or., .not.

An extension, as the period component selector: in free form, the name
`and` or `or` between two operands (after a name, a literal or `)`, before
a name, a literal, `(` or a unary operator) is the operator, since two
operands side by side are never valid Fortran; so variables, arrays and
procedures named `and` or `or` keep their meaning (`and = 1`, `or(3)`,
`x = and + 1`). `not` before a name or literal is `.not.`; `not(...)` is
the program's own `not` if it declares one, else `.not.` of a LOGICAL
argument and gfortran's bitwise NOT of an INTEGER one (sf_gnu.f90), which
leaves every valid program as it is. Same precedence as the dotted forms
(`not a == b` is `.not. (a == b)`). Not in fixed form, where blanks do
not count. An error with `-std=`; the backend writes `.and.`, `.or.`,
`.not.`. Mostly in the lexer (as `component_dot`), with the typing
choosing for `not(...)`. Tests: names `and`, `or`, `not` as variables,
arrays and functions; GNU `NOT(i)`; `a and not b`.

Proposed 2026-12-30.
