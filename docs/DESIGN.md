# sfort design

## Pipeline

```text
source ─► lexer ─► parser ─► syntax tree ─► compiler ─► bytecode ─► VM
          sf_lexer  sf_parser  sf_ast        sf_compiler  sf_bytecode  sf_vm
                                                           output: sf_listfmt
```

| Module | Role |
|---|---|
| `sf_base` | Kinds, `file:line:col` diagnostics, process exit |
| `sf_lexer` | Free-form tokens: continuation, comments, strings, dotted operators, kind suffixes |
| `sf_ast` | Syntax tree: one node array, children by index (the array grows while the compiler adds nodes, so procedures take node indices as `integer, value`: a reference to an element such as `nodes(n)%a` would dangle after it grows) |
| `sf_parser` | Recursive descent over statements and expressions |
| `sf_compiler` | Symbols and scopes, type checking, constant evaluation, code generation: the types, state and procedure interfaces, with the procedures in submodules `sf_compiler_*` |
| `sf_bytecode` | Instruction and slot layout |
| `sf_vm` | Dispatch loop and runtime checks |
| `sf_listfmt` | List-directed output fields matching gfortran |
| `sf_driver` | Command line and source reading |
| `sf_native` | Native modules: finding the directives, building and calling the libraries (`sf_dl.c` loads them) |
| `sf_repl` | The interactive REPL |
| `sf_typing` | Backends: the type, kind and rank of each expression of the parsed tree, and which units can be translated |
| `sf_emit_fortran` | The Fortran backend: Fortran source from the typed tree, for gfortran to build an executable |

The compiler is one module split into submodules:
- The parent, `sf_compiler.f90`, holds the types, the compiler's state and an
  interface for every procedure.
- Ten submodules hold the procedures, by topic: units, procedures, symbols,
  statements, blocks and types, finalization, references, expressions,
  arrays and intrinsics.

Editing a submodule recompiles only that file (a few seconds) instead of the
whole compiler and everything that uses it. Adding a procedure, or changing
its arguments, means editing its interface in the parent too.

Compiling must cost in proportion to the program, since whole libraries
(NSWC's 1062 procedures, 106,000 lines) are given as one program. So:
- Symbols (`syms`, and the backend's in `sf_typing`) are found through a
  hash index by scope and name (`find_symbol`, `find_in`), not by scanning
  the table, which holds every symbol of the program. Symbols are indexed
  when first looked for after `add_symbol`; one renamed afterwards is
  indexed again (`index_symbol`), and an entry under the old name is
  skipped as its symbol's name no longer matches.
- A walk of one procedure's statements marks the nodes it has seen in
  reusable marks (`walk_begin`, `walk_seen`, `walk_end`), cleared through
  the list of what it marked, rather than in an array the size of the
  whole tree.
- A constant that needs no code (a literal or named constant) is taken from
  its slot's initial value (`const_int`, `const_value`); running the VM
  sets up storage for the whole program compiled so far.
- The backend keeps the text of finished units apart (`flush_out`), so
  appending a line copies only the unit being written.

A program may be given as several source files, in compilation order. The
driver joins them into one text and records the line where each file
starts. Compiling the joined text is the same as compiling the files in
that order, as gfortran does: modules must come before the files that use
them. `die` in `sf_base` maps a line of the joined text back to its file
and line, so every message, at compile time or run time, names the right
file. INCLUDE lines are expanded at the same time: the included file's text
replaces the line, and the table gets a run for it and another for the rest
of the including file, each recording the line of its file where it
starts. A file that is preprocessed (`.F90` and the like, or `-cpp`) goes
through `sf_preproc` a line at a time: a directive, or a line in a branch
not taken, becomes an empty line and a #include is read in its place like
an INCLUDE, so line numbers need no further mapping. Macros (from
`#define` and `-D`) are replaced as cpp's traditional mode replaces them:
outside strings, also in comments; function-like ones only when `(`
follows on the same line, the arguments as written. `#if` expressions are
evaluated in INTEGER(8) after `defined` is resolved and macros replaced,
names left over being 0. Each file given to sfort starts with only the
predefined and `-D` macros, as gfortran compiles each file by itself.
`--dep` chooses the files before they are read: `resolve_deps` scans the
given files and the source files of the search directories (the program's,
then `-I`) for MODULE, SUBMODULE, PROGRAM and USE statements, with a light
line scanner rather than the parser, then places the given files depth
first, each after the providers of what it needs (a module by the first
search group that defines it; a file with a main program never provides
one) and before the submodules of what it defines. `--fpm` sets up `--dep`
from fpm manifests (`sf_fpm` reads the TOML that fpm.toml uses into
table/key/value entries): the program's file, then search groups for its
source directory, the package's library and each dependency's library,
each with its subdirectories, and -I for their include directories. `--test`
without a name runs each test in a child sfort. An
argument `@list` is replaced by the files the list names, with
relative paths taken relative to the list's directory, so messages name
files by those joined paths.

The lexer and the expression parser cover the full free-form syntax and all
operators, even though milestone 1 executes only part of the language. They
are cheap to do completely and expensive to redo.

## Storage: typed banks, not value records

All values live in plain arrays, one per bank:

| Bank | Holds | Element type |
|---|---|---|
| integer | INTEGER of kinds 1, 2, 4 and 8 | `integer(int64)` |
| real | REAL(4) and REAL(8) | `real(real64)` |
| complex | COMPLEX, and REAL(16) (its bits) | `complex(real64)` |
| logical | LOGICAL | `logical` |
| character | CHARACTER, and COMPLEX(16) (its 32 bytes) | a string per slot |

Each variable, constant and temporary is a slot index in one bank, and
instructions name slots directly. The type and kind of every slot are known at
compile time, so nothing is tagged at run time. REAL(4) values are stored
exactly (rounded to REAL(4) after every operation), so comparisons and
conversions work on the REAL(8) bank unchanged. In the same way an INTEGER
of kind 1, 2 or 4 is held as its value: the instructions' kind gives the range
an operation checks (or wraps to, with -fwrapv) and the bits the bit functions
work on.

This replaces ffort's design, where every value was a derived-type record with
allocatable components, which made each evaluation allocate and copy.

Each slot also has a "defined" flag. Reading an undefined slot is an error,
which is how use of uninitialized variables is caught. An assignment that
only copies a variable, or a section of an array, of the same type (`y = x`,
`b = a`, `alu(1:lda,1:n) = a(1:lda,1:n)`) is not such a read: it copies each
value with its flag (`OP_MOVX`; for arrays `OP_SEC_GETX` and `OP_SEC_SET` with
k = 1, see `copy_source`), so that the error comes only where an undefined
value is used, as valgrind reports a copy of uninitialized memory only where
it matters. A copy converted to another type or kind (`d = r`, `da = ra`),
or of a CHARACTER scalar (fitted to another length), goes through
`OP_SKIP_UNDEF`: an undefined source makes the destination undefined and
skips the conversion; arrays are converted element by element with
`OP_ALOADX` and `OP_ASTOREX` into a tracked temporary (`convert_keeping`). The standard forbids the copy (F2018 19.6.6), but gfortran and
ifx don't check it, and programs copy partly filled arrays whose elements
not set are never used.

A local of a procedure becomes undefined on each entry by `OP_UNDEF` (an
automatic array starts undefined when allocated). gfortran's
`-finit-local-zero` and `-finit-integer=`, `-finit-real=`, `-finit-logical=`,
`-finit-character=` (settings `finit_*` in `sf_bytecode`) give locals a value
instead: `OP_UNDEF` with c = 1 and `OP_AUNDEF` with c = 1 (emitted for
automatic arrays when an option is given) set the value where the bank has
one; static locals (of the main program, SAVE) get it in the program's
initial values (`finit_static`), and static arrays at the start of the run
(`array_meta_t%finit`). Implicitly typed locals are made by their first use,
in the middle of the body, so a jump at the end of the declarations goes to
code after the body that sets them and jumps back (`implicit_entry_init`);
not under `-fno-automatic` or a SAVE naming nothing (`FN_SAVE_ALL`), where
they keep their values. `-fno-automatic` (`no_automatic`) makes `declare`
treat the locals of a procedure that is neither RECURSIVE nor PURE as SAVE
(static), when their size is constant.

Arrays are separate from the banks; see below.

COMPLEX values have a bank of their own (`zb`, complex(8) storage, with
defined flags), and COMPLEX arrays store `zv` elements. As for REAL(4), a
COMPLEX(4) value is held at double precision but rounded to single after
every operation; the VM does each COMPLEX(4) operation in single precision
with the host's own complex arithmetic and library, so products, quotients,
`**` and the elemental functions give gfortran's results exactly.

### REAL(16)

REAL(16), quadruple precision, is TY_R16. Its values are held in the
COMPLEX bank, bit for bit: a `complex(8)` slot or `zv` element has 16
bytes, as `real(real128)` has, and `transfer` moves between the two. So
moves, arrays, sections, pointers, the heaps of derived types and CLASS(*)
objects, TRANSFER and unformatted I/O all work on REAL(16) values with the
COMPLEX bank's code unchanged; an array's kind (16) tells them apart where
it matters (list-directed and formatted I/O, the reductions).

Only the operations on the values read the bits as `real(real128)`. They
are one op, OP_QUAD, whose `k` is the REAL operation it does (OP_RADD,
OP_RFUNC, OP_RLT, OP_CVT_R_R, ...): `emit` makes OP_QUAD of a REAL operation
whose kind is 16, so the compiler emits REAL(16) arithmetic as it emits
REAL(8), with the kind; the conversions to INTEGER and to REAL(4) or (8),
whose `k` is the result's kind, are emitted as OP_QUAD directly. The host
computes each in its own real(16) (gfortran's arithmetic and libquadmath),
so results are gfortran's bit for bit. Where gfortran's library has a
real(16) intrinsic, the VM calls it: SIND and the other degree functions,
SUM, NORM2 and MATMUL (with DIM= too), and list-directed and formatted
output, which the host writes. gfortran has no real(16) SINPI ...
ATAN2PI (they do not link), so those are computed as sfort folds constants.
The numeric inquiries (HUGE, EPSILON, PRECISION, ...) are the host's.
The dynamic type of a CLASS(*) array is bank*32 + kind, so that kind 16
fits.

### COMPLEX(16)

COMPLEX(16) is TY_C16. Its values are held in the CHARACTER bank as the 32
bytes of a gfortran `complex(16)`: a scalar is a slot of length 32, an array
a CHARACTER array of kind 16 with `clen` 32 (a CHARACTER array of kind 16
always means COMPLEX(16), since sfort has only CHARACTER kind 1). The
complex bank was not used because its elements are `complex(real64)`, which
holds one REAL(16) but not two. Assignment copies the bytes (OP_CMOV, which
also sets the length); structure leaves, CLASS(*) objects, TRANSFER,
namelists and unformatted I/O work on the bytes as they do for CHARACTER.

As for REAL(16), `emit` rewrites the COMPLEX ops OP_ZADD ... OP_ZFUNC of
kind 16 into OP_CQUAD, with the original op in `k`, so the compiler emits
COMPLEX(16) arithmetic as it emits COMPLEX(8). `cquad_op` in the VM computes
each in gfortran's complex(16). The parts (REAL, AIMAG, ABS) and CMPLX's
arguments are REAL(16), in the complex bank. OP_ZCVT_Z under OP_CQUAD
converts between kinds: `c` = 0 from COMPLEX(4) or (8) to COMPLEX(16), `c` =
4 or 8 from COMPLEX(16) to that kind. Output is the host's (list-directed by
`ld_complex16`, formatted as two REAL(16) values), as are SUM, PRODUCT and
MATMUL.

A constant REAL power with an INTEGER exponent, such as `10.0**37`, is
folded when compiled: computed in REAL(16) and rounded, as gfortran folds
it correctly rounded (at run time both multiply, which can differ in the
last bit). So is unary minus of a constant, so that `2.0**(-149)` is
folded too.

## Arrays

Each array has a number. The program records its bank, kind and rank, and for
an explicit-shape array its bounds and any initial values. The VM holds the
storage: one contiguous vector per array, in array element (column-major)
order, plus a "defined" flag per element while some element is still
undefined. Instructions address an element by a 0-based linear index held in
an INTEGER slot; `OP_SUBSCRIPT` computes it from subscripts, checking the
bounds of each dimension.

Array expressions are scalarized. For `y = 2*x + sqrt(z)` the compiler emits
one loop over the linear index whose body is the ordinary scalar code for one
element, with an element load for each array operand and a store into `y`.
Before the loop it evaluates the "leaves" that are not elemental, such as
sections, constructors and transformational intrinsics, into temporary
arrays, and evaluates scalar subexpressions once. Every leaf then has the
shape of the result and contiguous storage, so the one loop index addresses
all of them, and their shapes are checked against each other once. Since each
leaf is complete before the loop starts, an assignment such as
`x(2:n) = x(1:n-1)` needs no special case for overlap.

Reductions (`sum`, `maxval`, `count`, `maxloc`, `dot_product` and so on) use
the same loop with an accumulator, so they reuse the scalar instructions and
their checks, including INTEGER overflow and REAL(4) rounding. `matmul`,
`transpose`, `reshape`, reductions along a dimension and section copies are
done natively in the VM. `matmul` of REAL(4) and REAL(8) arrays calls
gfortran's MATMUL with the ranks compiled code gives it, since its library
sums in blocks (and, on some processors, with fused multiply-adds), so that
the results agree to the last bit; an optimized build of sfort must then not
inline MATMUL (`-finline-matmul-limit=0`). Integer and COMPLEX products sum
each element's products in order.

### Vector loops

The element loops above run one bytecode instruction per operation per
element. When an element loop's body is only REAL arithmetic on the current
element, the VM runs it as a vector loop instead: a block of 512 elements at a
time, each operation applied to the whole block by a native loop. The body may
contain element loads and stores, REAL arithmetic and elemental REAL
functions, INTEGER-to-REAL conversion of a loop-invariant value, one
`random_number` call, and the accumulators of `sum`, `product`, `maxval` and
`minval`. The plan is made once per loop, the first time the loop runs with at
least 16 elements; a loop whose body has anything else is run element by
element as before.

The vector loop computes the same operations in the same order of rounding,
so results do not change:
- Each operation rounds to REAL(4) when the instruction says so.
- Accumulators add in element order.
- `random_number` fills a block with the values that one call per element
  would give (gfortran's array form draws them in element order; this was
  checked).
- MAXVAL and MINVAL use the same comparison as the element loop, so NaN is
  handled the same way.

Checks are kept by trying the vector loop only when nothing can fail:
- Every array it reads must be completely defined, which is one comparison of
  the array's count of defined elements with its size.
- Every array it writes must be written whole.
- Every scalar it reads must be defined.

Otherwise, for example when an element might be undefined, the loop runs
element by element, which reports the same error at the same element as
before. REAL arithmetic raises no errors, so no check is lost.

Initializers of arrays, including PARAMETER arrays, are compiled as an
assignment and run on the VM at compile time, like scalar constant
expressions; the resulting values are stored in the program.

## Functions

Functions are PURE or ELEMENTAL, are in modules and take INTENT(IN)
arguments, and they are not recursive. Each function therefore has fixed
storage for its arguments, result and locals, as in FORTRAN 77, and needs no
frames. A call:

1. evaluates the actual arguments;
2. copies each scalar into the function's argument slot, and makes each array
   dummy share the storage of its actual (`OP_BIND`), so no array is copied;
3. jumps to the function (`OP_CALL`, with a return stack);
4. copies a scalar result, or takes over the storage of an array result
   (`OP_TAKE`).

Because arguments are evaluated before any are copied, nested calls such as
`f(g(x), f(y))` are safe. On entry, locals and the result become undefined and
automatic arrays are allocated with bounds computed from the arguments.
Leaving without setting the result is a runtime error.

Signatures (argument and result types and ranks) are collected for all
functions of a module before any body is compiled, so functions can call each
other in any order. Before anything is compiled, a pass over the syntax tree
finds the procedures that may be on a cycle of calls through other
procedures and compiles them as RECURSIVE (Fortran 2018 makes procedures
recursive by default, and gfortran accepts such cycles). It works by name and
errs on the generous side: a vertex for each procedure and each name, edges
from a procedure to every name it uses (including component names and
`operator(op)` for each operator and `assignment(=)` for each assignment),
from a generic name or binding to its specifics, and from a name to the
procedures of that name; a procedure in a strongly connected component with
other procedures is on a cycle. ELEMENTAL procedures are left alone; one
declared RECURSIVE (Fortran 2018) is compiled so, each per-element call
with a frame of its own. During compilation calls are recorded in a graph that is
checked for cycles, so a procedure that calls itself directly without
RECURSIVE is still an error, as in gfortran.

An elemental function is treated like an elemental intrinsic: in an array
expression it is called once per element inside the element loop.

External procedures are declared in a scope that encloses every program
unit, so a call finds them by name. Module specifications and signatures
are compiled first, then the external procedures' signatures (which may
use modules), then all bodies, so any procedure may call any other. A
declaration or interface body naming an external procedure adds a copy of
its symbol to the declaring scope; a function called without such a copy
must have the right implicit type, and an interface block (the copy's
`iface` flag) is required where Fortran requires an explicit interface.
An `external` statement without a type adds such a copy too. Under
IMPLICIT NONE (EXTERNAL), a flag of the scope inherited by the scopes inside
it, calling an external procedure that has no copy in scope is an error.

An interface body for an external procedure not yet declared (as in a
module of interfaces, like Numerical Recipes' `nr`, compiled before the
external procedures) declares a stand-in procedure flagged `fwd_iface`
and `missing`. After the external signatures, `fix_forward_interfaces`
points references to the stand-in (symbols and generic specifics) at the
real procedure; one with no real procedure stays missing, and calling it
is an error, as an unresolved name is at link time.

COMMON blocks hold scalars and explicit-shape arrays. Each block and
position gets one global slot, or one static array (stored as its negated
number), created by the first unit that names it
(`common_key`/`common_slot`), and `apply_commons`, at the end of each
unit's specification part, makes the unit's variables in the block
aliases of those: a scalar's slot or an array's `arr` becomes the shared
one. The type at a position, and an array's shape, must agree. A shape in
the COMMON statement, `common /b/ x(n)`, is moved to the declaration by
`normalize_spec`, as for DIMENSION. Storage is shared by object, not by
byte, so blocks laid out differently in different units are not supported.
A DATA statement in a specification part applies the pending COMMON
statements first, so that it initializes the shared storage. BLOCK DATA is
parsed as an external subroutine (named "block data" and a number, which no
call can name) of specification statements only, never called: its DATA
statements set the static initial values of its COMMON objects.
Positions count across the unit's COMMON statements for one block
(`COMMON /B/ X` then `COMMON /B/ Y`: Y is the second object).

EQUIVALENCE statements are applied after the unit's COMMON statements
(`pend_equivalence`, then `gen_equivalence` from `apply_commons`), so that
a group with a COMMON object anchors on its shared storage. In a group,
one object keeps its storage (the COMMON object, else an array element)
and each other one, a scalar of the same type (CHARACTER: of the same
length), becomes a scalar pointer to it (`in_equiv`). In a group of
arrays with each other (`array_group`), the array whose storage holds
all the others keeps it; the others are bound to its elements by
OP_BIND_AT, OP_ADIM and OP_REBOUND, and DATA for one of them gives values
to that storage at its offset (`eq_arr`, `eq_off`). The parser saves all
the objects of a group with a DATA object, so the storage is static. The
storage is `untracked`: its views keep no common count of defined
elements, so none is checked for being defined.

An array laid over the objects of a COMMON block, as old libraries do to
index a block's scalars (MATH77's `EQUIVALENCE (IVAR(1), SUNIT)`, then
`IVAR(M)`), needs the block's storage as a sequence. `find_sequenced_commons`
finds such blocks in the syntax tree before any unit is compiled (a group
with an object of the block and an array or element outside it), since
every unit with the block must hold it the same way. It also sequences a
block whose objects differ between units in type or shape (beyond one
unit having only the first of them), as LSODE's `COMMON /LS0001/ RLS(218),
ILS(33)` in the routines that save and restore it. A sequenced block
(`seqblks`) is held in static arrays, one per type, indexed by storage
unit offset divided by the type's size (1 for default INTEGER, REAL and
LOGICAL, 2 for DOUBLE PRECISION and default COMPLEX). Each unit's objects
of the block become names of elements of those (`seq_place`): a scalar a
pointer to its element, an array bound there by OP_BIND_AT with its own
bounds (OP_ADIM, OP_REBOUND); an EQUIVALENCE object with a COMMON object
of the block is placed so that the two share their first storage unit.
Values stay typed, so each block records which type holds each range of
units, from every unit, and a range read as another type is an error.

The Fortran backend copies a unit with COMMON as written. In other units, a
group of two whose scalar is a second name of a variable or element of
the same type (`find_aliases`) is written as an associate name: ASSOCIATE
(kexit => iopt(4)) around the executable part (after the statement
functions), without the scalar's declaration or the group.

With `--complex-as-real`, a whole COMPLEX array passed to an
explicit-shape or assumed-size REAL dummy array of its kind (or the
reverse) is converted by `OP_ZASREAL` into a rank-1 temporary of the
dummy's type, two REALs for each COMPLEX value, which is bound to the
dummy; after a call that may change it, the temporary is converted back.
The compiler records each such argument (`add_zarg`, by line, column and
name, since the Fortran backend parses the source again), and the backend
writes the same conversions as standard Fortran: a CALL becomes a BLOCK
with temporaries copied in and out, and a function's argument, only read,
becomes a TRANSFER.

Explicit-shape dummies are rebound on entry. A dummy whose bounds use a
name the body has not declared yet, such as a PARAMETER of its own
(`real p(n)` with `parameter (n=4)`), is rebound when the specification
part ends instead.

An explicit-shape or assumed-size dummy array is bound to its actual's
storage like an assumed-shape one (from an element on, with `OP_BIND_AT`,
when the actual is an array element), and `OP_REBOUND` then gives it its
declared bounds, checking that it needs no more elements than the actual
has. The dummy shares the actual's defined flags and never frees them.

Internal procedures are compiled like module procedures, with the host's
scope as the parent of theirs, so host association is ordinary name lookup.
Their signatures are declared in the host's scope when the host's executable
part begins (after its declarations, which they may use), and their bodies
are compiled after the host's code. Since storage is static and a recursive
host's frame is saved only around a recursive call, an internal procedure
reads and writes the variables of the host activation that called it.

A RECURSIVE procedure has a frame: every slot and array created while its
body is compiled, including storage for its arguments and result that is
separate from the storage callers use. On entry, if the procedure is already
active, its frame is saved on a stack (`OP_FRAME_SAVE`) and its arrays get
empty entries; the arguments are then moved in (arrays by pointer). Before
returning it moves the result and the INTENT(OUT) and INTENT(INOUT) arguments
back to the callers' storage and restores the saved frame
(`OP_FRAME_RESTORE`), so the calling activation finds its locals and
temporaries unchanged. Procedures that are not recursive keep fixed storage
and pay nothing for this. A SAVE variable (or one with an initial value) of a
recursive procedure is in its frame's `keep` list, so restoring a frame
leaves it as the returning activation left it: all activations share it.

NORM2 is the sum of squares scaled by the largest magnitude so far
(starting from 1, so squares of tiny values underflow, as in gfortran), each
operation rounded to the kind. When the scale grows, gfortran's inline code
for a whole array computes `r*(v*v)` and libgfortran's DIM= form `(r*v)*v`,
so the VM does the same in each case; random tests showed both orders matter
in the last bit. STORAGE_SIZE is a constant computed from the type at compile
time (except `8*len(x)` for CHARACTER).

A BOZ literal constant is one token (its letter and digits) and an `N_BOZ`
node. It is never a value on its own: DATA stores its low bits as an INTEGER
of the variable's kind, and INT, REAL, DBLE and CMPLX turn it into a constant
of the result kind at compile time (REAL by reinterpreting the low 32 or 64
bits). In IAND, IOR, IEOR, DSHIFTL, DSHIFTR and MERGE_BITS it becomes an
INTEGER constant of the other argument's kind; when both arguments of BGE,
BGT, BLE or BLT are BOZ constants, the result is a constant from comparing
them as unsigned 128-bit numbers (gfortran's largest kind). An element loop
does not prepare a BOZ argument, so the intrinsic sees it in each element.
Anywhere else it is an error, as in gfortran.

VOLATILE and CONTIGUOUS are only checked. The VM reads every variable from
its storage when it is used, so VOLATILE changes nothing; an array argument
is the same whether or not it is copied in and out, so CONTIGUOUS changes
nothing either, except that a CONTIGUOUS pointer (`sym%contiguous`) cannot
be associated with a section whose stride is a constant other than 1.

IS_CONTIGUOUS gives gfortran's answers, although sfort copies every section
it passes to a dummy. The copy of a section remembers the section's memory
strides in its array (`arr_t%strided`, `mstride`, set by `OP_SEC_GET` and
`OP_SEC_GETX`, carried by `OP_BIND`, composed when a section of such a dummy
is copied again, and cleared on entry for a CONTIGUOUS dummy, which gfortran
copies). The compiler answers true without a run-time test where gfortran
does: for expressions, vector subscripts and CONTIGUOUS objects, and for
sections that are simply contiguous (strides of 1, and after the first partial
dimension only scalar subscripts or `k:k` with constant bounds) of arrays that
are not pointers or assumed-shape dummies. Otherwise the VM checks, as
libgfortran does, that each dimension's memory stride is the product of the
extents before it. A component taken across an array of structures (`a%x`
for an array `a`) is never contiguous in gfortran, whose stride is the size
of the type; the canonicalization pass marks such calls, since their leaves
are separate dense arrays in sfort.

The parser turns ENUM, BIND(C) ... END ENUM into one INTEGER PARAMETER
declaration (kind 4, C_INT), whose entities are the enumerators in order
(N_ENTITY ival = 2). An enumerator without a value gets the expression
`previous + 1` (or 0 for the first), so overflow and the value's type are
checked like any constant expression's.

An enumeration type (F2023) is a type of its own, `TY_ENUM0 + n` for the
n-th one (`enums(n)` has its name and number of enumerators), stored like
INTEGER(4): a value is its ordinal, from 1. Since its type code is its own,
the checks that types match reject mixing it with INTEGER or another
enumeration type without special cases, and arithmetic rejects it as not
numeric. The type's name has `sym%enum`; `TYPE(name)` in declarations,
dummies, results, components and typed constructors looks it up
(`enum_decl_type`). Comparisons compare ordinals; SELECT CASE treats them as
INTEGER selectors once the CASE values' type is checked. The constructor
`name(i)`, NEXT and PREVIOUS check their range in the VM (`S_ENUM_MAKE`,
`S_ENUM_NEXT`, `S_ENUM_PREV`), so constant uses fail at compile time.
Formatted I/O edits the ordinal (a value read is checked); list-directed I/O
of these values is an error, as F2023 requires. The definition node keeps its
type's number, so compiling it again (in a procedure's signature scope)
gives the same type.

The intrinsic module IEEE_ARITHMETIC is a scope made on first USE
(`intrinsic_ieee`, in `sf_compiler_ieee`). Its procedures are symbols marked
with `sym%ieee`, their number in `IEEE_NAMES`; a call through any local name
(after ONLY or a rename) is rewritten to the hidden name `$ieee_...` when it
is first seen (`ieee_resolve`, from `canon_tree`, `rank_of` and `gen_expr`),
and `gen_call` passes such calls to `gen_ieee`. `is_elemental` treats all
but the inquiries as elemental. IEEE_CLASS_TYPE and IEEE_ROUND_TYPE are
enumeration types marked `opaque`: assignment and `==`/`/=` work as for any
enumeration type (`==` only if OPERATOR(==) is accessible, as in gfortran),
while constructors, ordering, INT, NEXT, I/O and SELECT CASE are rejected
(`check_opaque`). The VM computes each function with the host's
IEEE_ARITHMETIC (`S_IEEE_*`, in `ieee_op`), so results are gfortran's. A
REAL(4) is held as a REAL(8), so classification uses the REAL(8) value
(where a signaling NaN stays signaling) except to tell normal from
subnormal; IEEE_FMA passes its third argument in a preceding instruction.
The functions are not constant expressions, except IEEE_SELECTED_REAL_KIND,
as in gfortran.

A derived type without components has one hidden LOGICAL leaf, `$empty`, so
that its variables have storage like any other structure. Constructors, I/O
items and STORAGE_SIZE skip it.

A VALUE dummy is INTENT(IN) to its callers, which already copy a scalar
argument into the procedure's own storage; only its symbol in the procedure's
body drops the INTENT(IN) flag, so the procedure may change its copy. The
procedure keeps the names of its VALUE dummies for this. An array argument
shares the actual's storage, so a VALUE array is bound under a hidden name
(`v$v`), and `v` is a local ALLOCATABLE array assigned from it on entry
(when present, if OPTIONAL), after explicit-shape bounds are applied; to the
program it is not ALLOCATABLE.

Subroutines use the same storage and calls. For an INTENT(OUT) or
INTENT(INOUT) argument the actual must be a variable. A scalar variable or
array element is copied into the dummy (for INOUT) and back after the call,
together with whether it is defined, so an INTENT(OUT) argument left unset
makes the actual undefined. An ALLOCATABLE or POINTER array is moved
into the dummy (`OP_AMOVE`) and back after the call; a POINTER actual is
meanwhile associated with the dummy's target (`OP_PASSOC`), so that a
reference to it by its own name (a module's pointer) still sees it. An
INTENT(IN) POINTER dummy may be given an array that is not a pointer (a
TARGET, or a section of a pointer or TARGET): a hidden pointer associated
with it is passed in its place (`alloc_actual`). A
whole array is shared, and after the call the
actual takes back the dummy's record of which elements are defined
(`OP_UNBIND`). A section of every element, `x(:, :)`, is passed as the
whole array (`expand_actuals`), as gfortran passes it. Another array
section is copied into a temporary with its defined flags and copied back
afterwards. An INTENT(OUT) dummy is made undefined on
entry. An explicit-shape dummy array of derived type is received as an
assumed-shape one (with its constant lower bounds), and on entry the
actual's extents are checked against the declared ones; an automatic
array of derived type is ALLOCATABLE, allocated on entry. An array
result of a type with ALLOCATABLE components keeps, as an array of that
type does, the box numbers of each element's arrays. An array constructor
whose implied DO uses such a component of an element, `[(a(i)%x, i = 1,
n)]`, which a window (bound once for a statement) cannot follow, is built
first in a hidden array, item by item, by a DO loop over a hidden variable.
A section `a(lo:hi:st)` of a rank-1 array of such a type, where it is a
value, becomes the constructor `[(a(k), k = lo, hi, st)]` of its elements
before the statement is canonicalized. A scalar variable
passed to an INTENT(IN) dummy is copied in with
whether it is defined (`OP_MOVX`), so an undefined value is an error only
where the procedure uses it.

## Bytecode

Instructions have an opcode, a destination slot `d`, up to three operands
`a`, `b`, `c`, and a kind `k` (4 or 8) where the operation's precision
matters. Arithmetic is typed: `OP_IADD` adds integers with an overflow check
for kind `k`; `OP_RADD` adds reals and rounds to REAL(4) when `k` is 4.

Counted DO loops use three instructions: `OP_DO_TRIP` computes the iteration
count once, as the standard requires; `OP_DO_TEST` skips a zero-trip loop; and
`OP_DO_NEXT` decrements the count, increments the variable and jumps back.

`.and.` and `.or.` are compiled with short-circuit jumps, which the standard
permits.

Families of intrinsics share an opcode and choose the function with field
`c`: `OP_RFUNC` for elemental REAL functions (F_ selectors), `OP_IBIT` for the
bit intrinsics (BI_), and `OP_RMODEL` for the floating-point model and other
REAL functions of two arguments (MD_). The VM computes each in the kind's own
width with the host compiler's intrinsic, so results match gfortran's, and
checks arguments that the standard restricts, such as a shift larger than
the bit size. MVBITS becomes an assignment `to = $mvbits(...)` of an internal
elemental function, so any variable, element or array can receive it.

### Speed of the dispatch loop

- **Packed instructions.** The VM copies the instructions into one local array
  with six fields per instruction. The dispatch loop then reads them through a
  single base address that the compiler keeps in a register, instead of
  reloading six array descriptors after every instruction that might change
  memory.
- **Direct results.** An assignment `x = expr` normally computes `expr` into a
  temporary and moves it into `x`. When the last instruction of `expr` is an
  arithmetic operation or conversion that reads its operands before writing,
  and nothing else uses the temporary, that instruction writes `x` directly
  and the move is not emitted.
- **Fast DO_NEXT.** While trips remain, `OP_DO_NEXT` increments the DO
  variable without the overflow check. The next value is inside the loop's
  range, so it cannot overflow; only the increment after the last trip is
  checked.

`sfort --dump` writes the bytecode to standard error, for work on sfort.

## The REPL's let, const and reconst

`shorthand` (sf_repl.f90) recognizes `let name[(shape)] = value` and the
`const` and `reconst` forms, and checks the name against the declarations
of the buffer (outside blocks, so not type components). The type comes from
a child step of mode `type`: the buffer's program, ending with
`associate (sfort_probe_ => value); end associate`, is compiled but not run,
and `gen_associate` writes the associate name's type, kind and rank
(`probe_type`; for a structure value, from `is_struct` and `rank_of`, with
no copy) to a file as `type-spec|rank`. The REPL then enters standard
Fortran: for `let`, the declaration is appended to the declarations and the
assignment entered as a statement (the declaration removed if it fails);
`const` and `reconst` enter a PARAMETER declaration, which replaces an
earlier one in its place.

The matrix product operator `@` is rewritten the same way, before
`shorthand`, on every line entered (in constructs too): `matrix_ops` marks
character literals and comments, takes a binary `@` (one not after `(` or
`,`, which would be a multiple subscript) whose operands have none, finds
its left operand (primaries joined by `*`, `/` and `**`, scanning back) and
its right one (a primary, or a power of one), and replaces them by
`matmul(l, r)`, or `dot_product(l, r)` when both are of rank 1, until no `@`
is left. The ranks come from the same probe as `let`'s (`probe_value`); in
a construct being entered a name declared by its lines (a dummy, which may
hide a session variable) has the rank declared there, and a product made
for an earlier `@` of the line the rank it gives; with no rank, `matmul`,
whose arguments the compiler then checks.

## Modules of gfortran module files

When a program uses a module that no source file defines, the driver looks
for `name.mod` in the -I directories and the current one
(`add_module_stubs`), and `sf_modfile` turns it into the source of a stub
module, written to the cache and read before the program's files (in the
REPL, before the buffer, the line where new statements start shifted). The
module file is gzip data (inflated by `sf_inflate.c`) of S-expressions: the
reader takes the generic interfaces (section 2), the symbol records
(section 6: id, name, module, binding label, namespace, and a list of the
attributes, components, type spec, ..., the formal arguments, the array spec
and the result; a PARAMETER has its value before its array spec) and the
public names (section 7). The stub, marked `!$sfort native`, has the named
constants (REAL values, written by gfortran as hexadecimal mantissa and
exponent, converted), the derived types of intrinsic-type components, the
generics, and each procedure that can be written (bounds and lengths are
expressions of dummies, constants, operators and intrinsic calls) with
empty bodies; ONLY lists narrow it. `native_external` makes its native
module's library a module `sfortx_name` that uses the real one, with -I and
the link options, whose wrappers call each procedure by its name or, when
it is private, by its generic's; and only those of procedures the program
calls (`finish_native`, from the targets of the calls). The backend leaves
the stubs out and builds with -I and the link options.

## Standard conformance

`sf_std` holds the standard chosen (`std_level`, its year; 0 without
`-std`) and the checks: `std_require(year, what)` (an error when the year
is later), `std_extension`, `std_deleted` (errors) and `std_obsolescent` (a
warning). Each returns at once when `std_level` is 0, so without `-std`
nothing changes. The parser calls them where it recognises a statement
(`std_statement`, by keyword), an attribute, an I/O specifier, a procedure
prefix or a form of expression; `canon_tree` checks every call of an
intrinsic procedure against `intrinsic_year`; the compiler checks intrinsic
modules, ALLOCATABLE dummies and components, implied-shape arrays,
structure constructors (in `match_args`) and constant formats
(`std_format`). The driver records the first line longer than the standard
allows and reports it after compiling, so an earlier error comes first.
`tools/std_compare.py` runs `gfortran -std=X -fsyntax-only` and
`sfort -std=X --check` over the test programs and lists where they
disagree.

gfortran's extension intrinsics (see [gnu-extensions.md](gnu-extensions.md))
are in `intrinsic_year` as year -1; `gnu_replacement` names the standard
procedure the error message suggests. Those with an exact standard
equivalent are rewritten in the tree by `sf_gnu` (`gnu_standard_form`:
IARGC as COMMAND_ARGUMENT_COUNT, CALL EXIT as STOP with QUIET=, ...),
where the name is not the program's own: in `canon_tree`, after the
`-std` check, and in the backend's typing, so `--emit-fortran` writes the
standard form. AND, OR and XOR depend on their arguments' type
(`gnu_bitwise`: IAND or .AND., ...), so the compiler rewrites them in
`gen_call` and the backend once their first argument is typed. RAND, IRAND
and SRAND run in the VM (S_IRAND, S_RAND, S_SRAND) with libgfortran's
generator, so their numbers are gfortran's. The time extensions (ETIME,
CTIME, LTIME, ...) are S_GNU_CLOCK and its companions; what standard
Fortran lacks, CPU times by user and system, conversion of a time to a
local date with daylight saving, sleeping and C's abort, comes from
`sf_dl.c`. A subroutine form, `call ctime(t, s)`, is compiled as the
assignment `s = ctime(t)`; array arguments (ETIME's, LTIME's) are set
element by element from the parts S_GNU_CLOCK computed (`gnu_parts`).

## Warnings

Warnings (`-W<name>`, all off by default) come after a successful compile,
before the program runs: the driver parses the source again and types the
tree with the backend's typing pass (`sf_typing`), as `--emit-fortran` does,
since compiling rewrites the tree it compiles; `sf_warnings` then walks that
tree. The second parse leaves out the `-std=` checks, which the first made.
`warning` (in `sf_base`) keeps each warning once (code compiled twice, or a
node visited twice, reports one) and `flush_warnings` writes them sorted by
position; with `-Werror` it then stops. An error at compile time writes the
warnings found so far first.

The checks that need only the tree (`implicit-save`, `short-circuit`,
`merge-guard`) look at its declarations and expressions. The flow analysis
(`maybe-uninitialized`, `intent-out-unset`) follows each unit's statements
with, for each variable it tracks, two bits: some path reaches here with the
variable unset, some with it set; a point no path reaches has neither. The
branches of IF and SELECT join (with the state before, where no branch need
be taken); a loop's body is passed through until the state at its start no
longer changes, then once more to report; EXIT and CYCLE add their states
to their construct's. A branch to a label (GO TO, computed GO TO, an
arithmetic IF, END=, ERR=, EOR=) joins its state into the label's, and the
labeled statement starts from its state joined with those; a unit with such
branches is passed through until the states at its labels no longer change
(a branch back is a loop), then once more to report. An I/O statement's
branches leave after its IOSTAT= and IOMSG= are set, before its items are.
A state also holds the conditions of IFs known true or false on every path
reaching it (facts; `n > 0` is the opposite of `n <= 0`, `.not. c` of `c`,
and `n == 1` true makes the unit's other `n == constant` false), and, for
each variable that may be unset, the facts true on every path where it is.
A branch on the opposite of one of those has the variable set, so
`if (n > 0) x = 1 ... if (n > 0) y = x` is not reported. A condition is
followed only if it names the unit's own variables and dummies (not in
COMMON, EQUIVALENCE, or POINTER or TARGET) and calls no procedure but
intrinsic functions; its facts are dropped where a statement may change a
name in it (assigns it, reads it, passes it to a procedure), and on entry
to a loop that may change one.
Variables others may set are left out (see `find_vars`). The checks that need types (`integer-division`,
`precision-loss`, `character-truncation`, `format-*`) take them from `ann`.

## FORTRAN 77 forms

Fixed source form is turned into free form by `sf_fixed` before the lexer,
line for line (after the preprocessor, for `.F` files), so that lines and
columns stay those of the file: comment lines become `!` lines, a
continuation line gets `&` in column 6 and the line it continues an `&`
after its last character (after blanks to column 72 inside a string). A
token split between the lines moves to the continuation line, since the
lexer does not join tokens across lines. The driver records the line ranges
of fixed-form files (`add_fixed_range`), and `push_scope` gives program
units there implicit typing. A FORMAT statement with Hollerith edit
descriptors (`5HHELLO`) is rewritten first, as one line with quoted strings
(`format_holleriths`): the count says how many characters follow, which only
the text as written tells (blanks up to column 72 count when it goes on in
a continuation line), so this cannot wait for the lexer. ASSIGN becomes an
INTEGER assignment of the label, and the assigned GO TO a SELECT CASE over
its labels with a GO TO in each (in the parser).

A name that a unit assigns to, uses as a DO variable or passes as an actual
argument without declaring it is a variable of the unit, even where an
external procedure of the file has the name (old code has a local KM in one
unit and FUNCTION KM in another): `shadow_externals` declares each such
name with its implicit type before the unit's statements are compiled, so
that a use earlier in the text (in a loop) finds the variable too. The
typing pass does the same. An actual argument naming a procedure, for a
dummy that is not a procedure and that the procedure never mentions, is
passed as a zero (`unused_procedure_actual`).

The typing pass for the backend applies the same rules (`imp_state` and
the letter tables by scope; `typing_implicit` from the driver; fixed-form
units by line): a name used without a declaration where implicit typing
applies becomes a variable of its unit (`add_implicit`), as does an
undeclared function result, and an untyped EXTERNAL called as a function
gets its implicit type. So does every undeclared dummy the unit does not
call, used or not (`implicit_dummies`), before a name of the file's
procedures could be taken for it; one it calls is a dummy function of its
implicit type, written `real, external :: g`. An EXTERNAL dummy without a
type that the unit only passes on is a function when the procedure of the
file it reaches (through others too) calls it as one
(`typed_external_dummies`): written with that type, since under IMPLICIT
NONE an EXTERNAL without a type is a subroutine. A reference to a function of
the file that is also an intrinsic function (to F2018), in a unit that does
not declare it, is the intrinsic, as in the compiler
(`intrinsic_references`): NSWC's RCOMP calls GAMMA. All are recorded, and
the emitter writes, after a
unit's USE statements, IMPLICIT NONE (for a program, external procedure or
module) and their declarations. A declaration with attributes only
(DIMENSION x(n)) gets the implicit type in `ann` and is written with it;
IMPLICIT statements are not written. Statement functions are typed (the
function and its dummies) and written as they are; an arithmetic IF is
written as a BLOCK with a temporary and an IF construct.

`TYPE*n` is parsed as kind n (COMPLEX*n as kind n/2) by `star_kind`. An
IMPLICIT statement other than IMPLICIT NONE is an N_IMPLICIT_NONE with the
IMPLICIT_MAP bit and a kid per range of letters, so it goes wherever
IMPLICIT NONE does; it turns implicit typing on for its scope and fills the
scope's letter table (`scopes%imp`), which new scopes copy from their host
and `implicit_type` consults before the default rule. A statement function
is recognised by `stmt_function_def` as the first executable-looking
statement of a unit that is an assignment to `f(names)` with `f` not an
array; it is recorded (scope, definition, types of the result and dummies)
and not compiled. `stmt_function_expand`, first in `canon_tree`, replaces
each reference by a copy of the expression with copies of the arguments
(each in parentheses) for the dummies, inside a conversion to the
function's type and kind; references inside it are expanded only to
statement functions defined before it, so none can recur.

## Attribute and DATA statements

The parser normalizes each specification part before the compiler sees it:
type declarations are split into one per entity, and an attribute statement
(DIMENSION, PARAMETER, SAVE, ...) sets the attribute on that entity's
declaration and moves the declaration to the statement, so that a shape or
value may use constants defined in between. A name with attributes but no
type gets a declaration whose type is implicit (an error under IMPLICIT
NONE). Variables named in DATA statements are marked SAVE (one with no
declaration gets one, typed implicitly), so they have
static storage, and DATA then writes their initial values into that storage
at compile time.

## BLOCK and ASSOCIATE

A BLOCK is compiled in a new scope whose parent is the enclosing one, with
its declarations processed in place, so a local's UNDEF or AFREE runs at
each entry. An ASSOCIATE name for a whole variable is a copy of the
variable's symbol (and of its leaves, for a structure), so it shares the
storage. For an array element or a simply contiguous section (`:` in every
dimension before the last triplet, which has no stride, and scalars after
it) the name is a hidden pointer associated with it on entry
(`alias_section`, with `OP_PASSOC_ELEM` or `OP_PASSOC_SEC`), so it shares
the storage too; the VM's pointers are slices of contiguous storage. For any
other section and for a substring the subscripts are first stored in hidden
variables, the value is copied into a variable named by the associate name,
and on leaving it is assigned back through the same frozen subscripts. Both constructs are pushed on the construct stack as non-loops,
so only a named EXIT leaves them. `canon_tree` stops at them, since their
statements may refer to names that exist only once the construct is entered.

## FORALL

A FORALL is compiled from nodes the compiler already handles. The index
variables are declared in a new scope, as for BLOCK, so they do not touch
variables of the same names outside. Each statement of the body is then
done for all index values in turn:

- An assignment whose target array is not used by its right side, the mask
  or the target's subscripts gives the same result as nested DO loops, so it
  becomes those loops (one DO per index, the first outermost) with an IF for
  the mask around it.
- So does an assignment whose target has FORALL indices by themselves as
  subscripts in some dimensions (distinct, at least one), its other
  subscripts (scalars, or a section's bounds) not using it, when its right
  side and the mask use `a` only with those same indices in those
  dimensions (`own_element_only`): each index value assigns within its own
  slab of `a` and reads only that slab, before assigning it. This covers
  `x(i)%c = f(x(i)%c)`, `x(:, i) = c * x(:, i) + y` and a mask
  `sum(x(:, i)) > 0` for a target `x(2:3, i)`.
- Otherwise (for an element or section of an array of intrinsic type; one
  of a derived-type array is not supported yet) pass one runs the same loops
  and saves each value and the linear index of its target element in two
  arrays, built with the array constructor instructions; for a section, as
  `a(:, i) = a(:, i - 1)`, `OP_SEC_OFFSETS` adds each of its elements and
  their values (an array of the section's shape, or a scalar for every
  element). Pass two assigns them. This is how the standard defines FORALL:
  every value is computed before any is assigned.

A component reference `x(i)%c` has become a reference to the leaf array
`x%c` before these checks, so a reference to a target `x` includes those to
its leaves (`names_part_of`).

Functions called in a FORALL must be pure, so they cannot change the
target. One that reads it through host or module association while it is
being assigned is not detected.

## DO CONCURRENT

DO CONCURRENT (`sf_compiler_concurrent`) also becomes nested DO loops, in a
scope that holds the indices, with the mask as an IF around the statements.
Its iterations run in order, as gfortran runs them without OpenMP, so
results agree (the standard allows any order). The bounds are assigned to
hidden variables first, so they are evaluated once, before any iteration;
the innermost DO takes the construct's name, so `cycle name` goes to the
next iteration.

- LOCAL and LOCAL_INIT variables are declared again in a BLOCK around each
  iteration's statements, like the outer variable (same type, constant or
  run-time bounds and length); the outer one stays reachable under a hidden
  name, `$o_x`, which LOCAL_INIT assigns from. That BLOCK (ival = 1)
  undefines its variables on every entry, even in a main program, where
  BLOCK variables are otherwise static.
- SHARED and REDUCE variables are the outer ones: a reduction accumulates
  directly in iteration order, which is what gfortran does.
- Before compiling, the statements are checked for RETURN, STOP, EXIT and
  CYCLE leaving the construct, and GO TO to a label outside it; under
  DEFAULT (NONE), for variables without a locality (not counting indices,
  BLOCK variables and implied-DO variables). While the body is compiled,
  `concurrent_depth` > 0 makes references to impure procedures errors.

Since the construct is lowered to ordinary loops here, a future backend
that wants to run it in parallel needs to keep it as a construct with its
localities (see backend-options.md).

## Pointers

An array pointer is an array-table entry whose descriptor aliases its
target's storage (`OP_PASSOC`), or a contiguous slice of it; a section
target is accepted when its first and last elements are as far apart as its
size says. A target's undefined-element tracking is dropped, so that shared
storage has no flags to keep consistent. A scalar pointer is an entry of one
element, and every use of it is rewritten (when the statement is
canonicalized) to that element, so that loads, stores, I/O and argument
passing need nothing new; it may alias a bank slot directly. ALLOCATE gives
a pointer new storage it owns, which DEALLOCATE frees.

A scalar TARGET dummy of intrinsic type is held the same way, as a scalar
pointer (`procs%dtarget`, `syms%target_dummy`) that the call associates with
the actual argument's slot, element or pointer target, so a pointer to the
dummy points to the actual and nothing is copied back. To callers it is
still a scalar (`orank` 0), and to the program not a pointer. A scalar
TARGET dummy of derived type has its scalar components of intrinsic type
passed that way (`expand_dummies`), and so are its CLASS(*) components and
POINTER and ALLOCATABLE scalar components of derived type, which are
handles: such a pointer leaf is a scalar to `rank_of`, `gen_expr` and
`dt_handle` take its element, and an assignment to the component stores
through it, so ALLOCATE and assignment in the procedure change the
actual's component. Its POINTER and ALLOCATABLE components of intrinsic
type, deferred-length CHARACTER and array components are still copies.

An array TARGET dummy (`procs%dtarget_arr`) given a section of a variable
shares the section's storage when the section turns out to be contiguous
(`shared_actual`; OP_SEC_GETX with k = 1), and is given a copy otherwise,
copied back as for other dummies; an assumed-rank one given a scalar
variable or element shares its storage as a pointer to it does. So a
pointer the procedure associates with the dummy points to the actual.

A POINTER array result is a pointer in the function: `r => t` associates
it, also with a TARGET argument, and the caller's temporary takes over its
descriptor (OP_TAKE with k = 1, which keeps the result's bounds), so
`p => f(x)` and changes through `p` reach `t`. A reference to such a
function is a variable: `f(x) = v` assigns through a hidden pointer
associated with the result, and it may be the actual argument of an
INTENT(OUT) dummy, which is bound to the temporary.

A scalar POINTER result of intrinsic type (`rptr_scalar`) is kept as a
scalar pointer variable is: an array of rank 1 that points to one element
(`ptr_scalar`), while the function's rank (`rrank`) stays 0. The caller
takes it into a temporary (OP_TAKE, k = 1) and reads its element 1 through
a hidden scalar pointer (`pointer_ref`), which is an error when it is
disassociated. Where the pointer itself is wanted (`p => f(x)`,
ASSOCIATED, set by `ptr_result_array`) the temporary is the value; where
the reference is a variable (`f(x) = v`, an actual argument),
`pointer_result_target` gives a reference to the target.

A recursive type cannot be flattened into leaves, so objects of a derived
type that pointers point to live in a heap: a hidden allocatable array of
the type, created with the type, whose leaf arrays grow (by doubling) as
objects are allocated. A pointer to the type is an INTEGER handle, the
object's index (0 for null), and a pointer component is such a handle
leaf. Canonicalization turns `p` into the heap element `$heap(p$h)`, so
`p%next%value` becomes nested element references that the existing
machinery for arrays of structures compiles; pointer assignment,
ALLOCATE, NULLIFY and ASSOCIATED work on the handles.

A TARGET scalar of derived type that pointers point to must then be an
object of the heap too. Before compiling, `note_ptr_targets` collects the
names of the targets of every `=>` (and pointer initialization) in the
program; a TARGET scalar of a module or the main program with such a name
(`heap_target`) is declared as an ALLOCATABLE scalar is, a handle `x$h`,
and allocated with its type's default values: where it is declared in the
main program, at the start of the main program for a module's. Its uses
are those of a heap element, so `p => x` stores its handle and the
pointer aliases it. (Locals of procedures are not yet held this way: they
would need freeing on return.)

A component of such a TARGET object is a pointer target as its own
variables are: `p => x%c` points into the heap's leaf `$heap#dt%c`.

A POINTER component initialized with a target, `integer, pointer :: p => t`
in the type (F2008), has a hidden pointer of the type's scope declared as
the component is and initialized with `t` there, where `t` is known even
when it is PRIVATE (`component_initial_target`). Its array is the leaf's
`pinit_arr`; each variable of the type (`make_leaf`) takes its association
with OP_PASSOC, after the hidden pointer is associated: at the start of the
main program for a module's variables, at the end of the specification part
of its unit for the others (`pcomp_dst`, `component_targets`).

An array of pointers to a derived type, `type(t), pointer :: p(:)`, is
instead a structure whose leaves are array pointers: `p%c` is a POINTER
array of the component's rank plus `p`'s. `p => x` (an array of structures,
a section of one, or a window into an ALLOCATABLE component of derived
type) associates each leaf of `p` with the same leaf of `x`, so `p(i)%c`,
`p%c`, `size(p)` and passing `p` work as for any array of structures, and
changes through `p` reach `x`. A window shares its box's storage, so `p`
still points there after the statement that bound the window ends. The
TARGET attribute is checked on the structure, not its leaves; NULLIFY
nullifies every leaf, and ASSOCIATED looks at the first.

A pointer to a structure that is not an object of a heap (`p => x%c`, a
variable, an element of an array, a TARGET dummy) is a *view*:
`gen_dt_ptr_assign` associates one hidden scalar pointer with each
component of the target and OP_VIEW makes a view of them in the VM, whose
negative handle `-v` the pointer takes; the views of the same storage are
one (found by the address of the first component), so ASSOCIATED(p, x)
compares handles. Every use of a handle is unchanged: an access to a heap
column with row `-v` (OP_SUBSCRIPT passes it through for a column of rank
1) goes to the view's pointer for that column (`view_elem`, through the
scratch array `prog%view_scratch`; the type column gives the view's
type), and copying the object (OP_HROW_COPY) copies the view's values. So
pointer dummies and results, CLASS dummies, dispatch, SELECT TYPE and
POINTER components holding a view need nothing new. A type whose
components are not all scalars with plain heap columns (an array, a
deferred-length CHARACTER or an ALLOCATABLE array component) has no views
yet. For such a type, a scalar TARGET dummy that some `=>` targets as a
whole (`whole_target_names`; one only whose components are targets keeps
the target_dummy pointers to the actual's) (`target_handle_dummy`) is
passed as a handle, like a CLASS dummy, and the
type is marked `target_handles`: then `heap_target` holds in the heap the
main program's and modules' variables of the type given to procedures,
TARGET or not (compilers passing by reference let a pointer to the dummy
outlive the call, though the standard leaves it undefined), and the
procedures' TARGET locals of such types (and every local, for a
`target_handles` type), a new object on each entry, finalized and freed on
return (`heap_locals`). A pointer to such a structure that is a component,
a SAVE local or a local of a RECURSIVE procedure is still an error when
the `=>` is reached.

A TARGET CLASS(*) scalar dummy (`dany_target`) given a variable of
intrinsic type takes a view of the variable (`any_view`, through
`emit_view`, of the type's wrapper), not a copy, so a CLASS(*) pointer to
the dummy points to the variable, also after the call, and the dummy needs
no copying back. The CLASS(*) value holds the view's handle `h` (<= 0) as
the row `ANY_SHIFT + h`, from `VIEW_ROW` up, so that dividing by
ANY_SHIFT still gives the type; the VM turns such a row back into `h`
where it reaches a heap column (OP_SUBSCRIPT, `view_elem` for the element
ops and OP_PASSOC_ELEM), and `any_clone` and `any_free` copy from the view
and free nothing.

A heap's leaf arrays move when they grow, and the program cannot see
that, so `heap_grow` moves every other descriptor whose elements are in
the old storage (a scalar pointer to an object's component, a TYPE IS
associate name, a TARGET dummy, a bound dummy, a window, a view's
pointer), also those saved for recursive calls, to the same elements of the new storage. Storage
doubles, so this scan of all descriptors runs a logarithmic number of
times.

Heap leaves do not track which elements are defined, except
deferred-length CHARACTER ones (`heap_def` in the VM), whose defined flag
is the allocation status of that object's component: a new object's is
unallocated, a copied row copies them, and the flags keep the capacity of
the leaf, so allocating an object stays O(1).

An ALLOCATABLE component of a type in a heap is a column of box numbers,
as in an array of structures (`boxes` in the array's metadata): OP_HFREE
releases the object's boxes and OP_HROW_COPY clones them, so objects are
copied deeply and freed with their components. A structure copied into an
object for a CLASS dummy is written through windows on the object's boxes,
which are written back right after the copy (and after the copy back),
not at the end of the statement. A type with POINTER array components, or
with ALLOCATABLE array components of a derived type that has ALLOCATABLE
components of its own, has no heap.

A scalar pointer to a type with ALLOCATABLE components (`aliasable`) can
also point to elements of one rank-1 array of the type: `p => a(i)` makes
the handle the subscript i and `a` the pointer's array (`alias_of`, found
before the statements are canonicalized), and `p` is dereferenced to
`a(p$h)`, so its components, including the boxes of ALLOCATABLE ones,
are those of the element. Such a pointer cannot also be ALLOCATEd.

## Type extension and polymorphism

An extended type's first component is its parent (named like the parent
type), so its leaves are `shape%x`, ..., then its own; an inherited
component `c%x` resolves through the parent components. Bindings are copied
from the parent and replaced when overridden.

Polymorphic objects live in the heaps used for pointers. A type's heap
shares the parent's arrays for the inherited leaves, so the heaps of a whole
hierarchy are one table of rows with a column per leaf of any type in it,
plus a column with each row's dynamic type; all columns grow together, and
freed rows are reused. A CLASS dummy, variable or pointer is a handle to a
row, so `s%x` reads the same column whatever the dynamic type is, and an
overriding procedure sees its own columns. A structure passed to a CLASS
dummy is copied into a new row for the call and back afterwards.

A type-bound call on a polymorphic object sets the arguments of the
declared type's procedure and then calls through a dispatch table indexed
by the dynamic type (`OP_DISPATCH`). The tables are filled when everything
is compiled, since extensions may be defined later; for an override, the
entry is a stub that moves the arguments from the base procedure's storage
to the override's, calls it, and moves the results back. SELECT TYPE reads
the dynamic type and compares it with the guards' types (for CLASS IS, all
types that extend the guard's, known by then).

A copy of a polymorphic object (`y = x`, `source=x`, or an ALLOCATABLE
component of a structure being assigned) takes a new row and copies every
column of the hierarchy into it (`OP_HROW_COPY`); each type uses only its
own columns, so the copy is right for any dynamic type. An ALLOCATABLE
scalar component of derived type is a handle like a pointer component, but
owned: assignment copies its object and frees the old one.

An ALLOCATABLE array component of the type's own type (a tree's children,
`type(node), allocatable :: kids(:)`) is an ALLOCATABLE array of such owned
handles (`owned_arr` in the leaf), each of an object in the type's heap; in
the heap itself it is a column of boxes, whose arrays (`own_root`) hold
handles. ALLOCATE gives each element a new object, and an element is the
object of its handle, so `t%kids(1)%kids(2)%v` goes through one window per
level (a window's element index may itself read another window, which is
bound first). Since a tree's depth is known only at run time, copying and
freeing objects follow the handles in the VM: copying a row (`row_copy`) or
a box of handles (`box_copy`) copies every object reached, and freeing one
(`release_row_boxes`) frees them.

The CLASS and POINTER components of derived type of the elements of an
ALLOCATABLE array component (fhash's `buckets(:)`, each with a CLASS key
and a `next` pointer) are handles the same way: in a variable, an array of
handles of the array component's shape; in a heap, a column of boxes of
handles. A window on such a box takes the component's type (`box_hdt`,
CLASS when `box_class`), so an element's component is a handle like any
other. Only those of ALLOCATABLE components are owned (`own_root`), copied
with the structure and freed with it; a POINTER's are not.

GENERIC bindings are lists of specific bindings per generic name (or
`operator(+)`, `assignment(=)`), inherited and extended like other
bindings. A call `x%norm(2)` is given the specific binding whose procedure
matches the arguments with the object at its PASS position; an operator or
assignment with an operand whose type has such a binding becomes that
binding's call, so it is dispatched like any other.

A CLASS(*) value is an INTEGER(8): its dynamic type times 2**32 plus its
row, 0 when unallocated. Each intrinsic type has a hidden wrapper type with
one component, so `x = 7` stores 7 in a new row of the INTEGER wrapper's
heap; a structure is copied into a row of its own type's heap. TYPE IS
(integer) compares the type with the wrapper's, and its associate name is a
scalar pointer to the wrapper's component, so `v = v + 1` changes the
value held. Copies (`OP_ANY_CLONE`) and frees (`OP_ANY_FREE`) find the
hierarchy from the type at run time. An INTENT(OUT) CLASS(*) dummy is still
given its actual's value (and whether it is defined), since its handle
brings the dynamic type that SELECT TYPE tests. A CLASS(*) pointer is such a value too: `q => x`, for x a
CLASS(*) object in a heap (ALLOCATABLE, or a pointer), copies x's value, so
both designate the same row; a target that is not CLASS(*), or a CLASS(*)
dummy (which may hold a copy of its actual), is not supported. An
ALLOCATABLE or POINTER CLASS(*) scalar dummy is a value as well (not an
array of one element, as ALLOCATABLE scalars of intrinsic type are): its
actual, a CLASS(*) entity of the same kind, is copied in and back, and
INTENT(OUT) ALLOCATABLE frees its object on entry.

A function's CLASS(*) scalar result (`rany`) is such a value too, 0 on
entry; `is_any_node` takes a reference to the function as a CLASS(*)
entity, so SELECT TYPE, assignment, SOURCE= and actual arguments use the
value as they use a variable's. Each of those copies the object, so the
object of an ALLOCATABLE result is freed after the statement (a pending
result, `pend_result` with type -1, which for SELECT TYPE is after the
construct); a POINTER result is not freed, and `p => f(x)` copies its value.
A scalar POINTER result of a derived type (`rptr_dt`) is a handle, as a
pointer variable is: in the function, the result is a pointer whose handle
is the result's slot, and `dt_handle` takes a reference to the function as
that handle, so `p => f(x)`, ASSOCIATED and actual arguments work on it.
An ALLOCATABLE CLASS(t) scalar result (`ralloc_cls`) is such a handle too,
0 on entry; its object belongs to the result, so the statement that
references the function copies it where it is kept and then finalizes and
frees it (`pend_result` with type -1 - t). `copy_owned` evaluates its
source once, so the function is called once.

A CLASS(*) pointer pointed to an object of derived type that lives in a
heap (`p => q` for a TYPE or CLASS pointer q, an ALLOCATABLE TARGET, a
TARGET variable held in a heap) takes that object's own row with its
dynamic type, not a copy, so the two alias.

SAME_TYPE_AS and EXTENDS_TYPE_OF compare dynamic types as type numbers: a
CLASS(*) value's type, a CLASS handle's type column (the declared type when
the handle is 0), or the declared type. EXTENDS_TYPE_OF follows the parents
at run time (`S_EXTENDS`, from `prog%type_parent`).

A deferred-length CHARACTER pointer is a CHARACTER array pointer whose
elements keep their own lengths (`clen` -1), as a scalar pointer is an array
of one element: `=>` shares the target's storage and so its length, and
ALLOCATE gives the new element the length of the type-spec or of SOURCE=.

A CLASS(*) array dummy is not an array of handles: it is bound to its
actual argument (an array of intrinsic type) like any array dummy, and its
storage array, marked `any_type`, takes the actual's bank and kind when
bound, so its dynamic type is `bank*32 + kind` (`S_ARR_TYPE`). TYPE IS
(integer) compares that code and binds its associate name, a typed array,
to the same storage, so values stored there reach the actual. An element
passed to a CLASS(*) scalar dummy is wrapped like a scalar by a test of
each intrinsic type (`any_element`), through a typed view of the array, and
copied back after the call. STORAGE_SIZE of CLASS(*) entities is found the
same way, at run time.

An array of a derived type passed to a CLASS(*) array dummy becomes an
array of handles to copies of its elements (as for a CLASS array dummy),
marked with the type (`S_ARR_SET_DT`), so its dynamic type is
`ANY_ARR_DT + dt`; TYPE IS (dt) makes the associate name a CLASS array of
those handles. An ALLOCATABLE CLASS(*) array is such storage too: ALLOCATE
sets its type first (`S_ARR_SET_TYPE`, or handles to new objects for a
derived type) and then allocates it, and an assignment gives it the type,
bounds and values of the value (`S_ARR_ASSIGN_ANY`, copying the objects of
handles). Views of these arrays keep their lower bounds (`keep_bounds`).

A CLASS array is an array of handles, one object per element (all of one
dynamic type, as Fortran requires), with an alias `s$h` for the handles
themselves: `s(i)` is the object of handle `s(i)`, while the whole array
`s` is an INTEGER(8) array, so SIZE, bounds, ALLOCATED and passing it to a
CLASS array dummy (which is such an array too) need nothing new. ALLOCATE
allocates the handles and then a new object for each in a loop (the same
loops free them). An array of a type passed to a CLASS array dummy is
copied into new objects, and back after the call. A `type(t), allocatable`
scalar is a handle like a CLASS allocatable, without polymorphism.

Finalization is compiled where it happens. For an object of type t the
compiler emits the CALL of t's FINAL subroutine (of the object's rank, or
elemental), then the finalization of its components and its parent; for a
polymorphic object it tests the dynamic type against each finalizable type
that extends the declared one. The locals of a procedure (or BLOCK) are
listed as they are declared and finalized at every RETURN (and at the
BLOCK's end); a function result is the hidden structure the caller copies
it into, finalized after the statement. When the finalization of an object
of type t needs that of another object of type t (a recursive type), it
calls an out-of-line copy compiled once, which keeps the handles on a
stack of its own, so that it can call itself.

An object held by a CLASS(*) variable or component may be of any type,
including one declared after the code that deallocates it (a container
module compiled before its user's types). So its finalization is found at
run time: each deallocation (DEALLOCATE, assignment over an allocated value,
an INTENT(OUT) dummy, a local at RETURN) moves the value into one global slot
and calls (OP_CALL) a dispatcher compiled after every unit
(`gen_any_finalizer`), whose entry patches those calls. The dispatcher splits
the value into its dynamic type and its object, compares the type with every
type that has FINAL subroutines, and finalizes the object as that type. Its
slots are a frame of their own (OP_FRAME_SAVE, as a recursive procedure's), so
a FINAL subroutine can deallocate another CLASS(*) object.

An ELEMENTAL subroutine called with arrays is called in a loop over the
first array's elements; other arrays are indexed at the same offset from
their lower bounds, and an array expression is first stored in a hidden
array (of deferred length, for CHARACTER). An array argument that is an
OPTIONAL dummy of the caller splits the call: element by element if it is
present, otherwise a call without it (the arguments after it by keyword).

## Procedure arguments and pointers

A dummy procedure, procedure pointer or procedure pointer component holds
the number of a procedure (0 for none) in an INTEGER(8) slot. A call through
it sets the arguments of its interface (an abstract interface, the procedure
named in PROCEDURE(...), or an interface block, which becomes a procedure
without a body) and then calls through a table of that interface
(`OP_CALLP`), indexed by the procedure's number. The tables are filled when
everything is compiled: for each procedure ever passed or pointed to whose
interface matches, its entry, or a stub that moves the arguments from the
interface's storage to its own and the results back (as for dynamic
dispatch). Interfaces are compared when a procedure is passed or pointed
to, as gfortran does. A call `obj%f(x)` of a component is rewritten into a
call of its interface with `obj` first (unless NOPASS), made through the
component's value.

A component's default `=> f` may name a module procedure defined after
the type, not yet declared when the type is compiled. Its default value is
then -k, a forward value: `resolve_ppc_defaults` checks f after compiling
and records its number in `prog%pfwd(k)`, which `OP_CALLP` and ASSOCIATED
(`S_PROC_VALUE`) use in place of -k.

A dummy procedure with an implicit interface (EXTERNAL, or only called) has
a placeholder interface that agrees with any procedure. Each call through
it makes an interface from the call's arguments (types, kinds, ranks; the
result type from the dummy's declaration), shared by calls of the same
form, and the tables give a stub for each procedure whose interface matches
it; calling one that does not match is a runtime error.

An OPTIONAL dummy has a LOGICAL slot telling whether it is present, which
the caller sets. An OPTIONAL dummy of the caller passed on to another
passes its own flag and its value (whether defined or not), and a scalar
given to a dummy that may change it is copied back, so an absent one stays
absent. An OPTIONAL dummy of the caller given to an ALLOCATABLE, POINTER, CLASS(*)
or procedure OPTIONAL dummy passes its flag the same way (`present_actual`).
An ALLOCATABLE or POINTER actual argument of an OPTIONAL dummy that
is neither (`present_actual`) gives a flag computed at run time
(ALLOCATED, ASSOCIATED, or a nonzero handle); the code that evaluates the
argument, passes it and copies it back is skipped when the flag is false,
and the dummy is passed as absent instead.

## Conditional expressions

(c1 ? e1 : c2 ? e2 : e) is an N_COND node (kids: c1, e1, c2, e2, ..., e).
A scalar one is a chain of conditional jumps, each alternative moved into
one temporary (`gen_conditional`); one of arrays is a leaf of the element
loop machinery (`is_leaf`), computed whole by assigning the chosen
alternative to a hidden ALLOCATABLE array, since alternatives may differ in
shape (`gen_conditional_array`). A CALL whose conditional argument chooses
between variables, or gives .NIL., becomes an IF construct with a call for
each alternative (`lower_conditional_call`), so a variable is passed as such
and .NIL. leaves its argument out (positional arguments after it then go by
keyword). The Fortran backend does the same, and also computes each
conditional expression of an assignment, CALL or PRINT before its statement
into a temporary, since gfortran 17 lacks those of arrays and miscompiles
some others.

## Fortran 2023 syntax

- BOZ constants where F2023 gives them a type (an assignment's value, an
  initializer, an item of a typed array constructor) become INT(z'..', KIND=k)
  or REAL (`boz_as`); the typing pass marks them (`ann%boz_wrap`) so that the
  backend writes the same.
- A multiple subscript, `@v` or `@lo:hi:st`, is an N_MULTI node; `canon_tree`
  expands it (`expand_multi`) into ordinary subscripts: the items of a
  constructor, `v(lbound(v,1)+i-1)` for a variable, or `$elem(e, i)` (element
  i of an array value) for another expression. Array bounds given as arrays,
  in declarations and ALLOCATE, become multiple subscripts first
  (`expand_bounds`).
- TYPEOF(x) and CLASSOF(x) parse as BASE_TYPEOF; after parsing,
  `resolve_typeofs` copies the type spec of x's declaration in the unit or a
  host, and the compiler builds the rest from x's symbol
  (`typeof_from_symbol`). The backend, which parses the source again, does
  the same in its typing pass (`typeof_used`: the kind written as a number,
  a CHARACTER length from the module's declaration), and in a unit it copies
  as written, `copy_unit` rewrites each TYPEOF or CLASSOF declaration line
  with the resolved type spec. The RANK clause becomes a shape of colons in
  the parser (a named constant for the rank is found by the same pass).
- SIMPLE sets FN_PURE and FN_SIMPLE; `check_simple_ref` (in `canon_tree`)
  rejects host and module variables, and calls must be to simple procedures.
- AT and the LZ modes are handled in sf_format: AT trims the value; LZS and
  LZP adjust the zero before the decimal symbol of the host's F, E, D or G
  text (`leading_zero`). gfortran lacks AT, so for a PRINT or WRITE with a
  constant format the backend writes A and trims the items that meet AT
  (`check_at_format`, `ann%at_lower`, `ann%at_trim`): all CHARACTER items
  when every CHARACTER edit is AT (an array item packed into a temporary,
  sfort_c<k>, and written as an implied DO over it), or, for scalar items,
  those that `data_edits_for` (sf_format) finds meet AT.

## Derived-type defaults, initial values and pointer bounds

An array component's array default is a static array (`leaf_t%init_arr`)
whose elements `fill_default` copies into each object's elements in turn
(OP_AFILL_PAT at run time, or the static data). An initialized array of
structures (or a PARAMETER table) is the assignment of its initializer, run
at compile time; each leaf's values become its static data
(`initial_struct_array`). The heap of a type (for objects allocated through
pointers) records the extents of array components, which OP_HEAP_GROW keeps
for each object. `leaf_node` marks the implicit ranges of a whole array
component (op = 1), so that LBOUND and UBOUND of `a(2)%k` give its declared
bounds (`section_shape`). A pointer with bounds (`p(0:) => a`, `p(1:2, 1:3)
=> a`) is associated with its target, then given the bounds with OP_ADIM and
OP_REBOUND (k = 2). ALLOCATE with a polymorphic MOLD= tests the mold's type
number against each type that could be its dynamic type, and allocates that
type (`new_like`). An array constructor of structures given to SIZE, SHAPE
or the bounds is assigned to a hidden array first (`struct_value`).
The default of a scalar component of derived type, a structure constructor
of constants, sets the defaults of the component's leaves that it gives
(`constructor_default`); the others keep those of the component's type.

## Array intrinsics with DIM= and options

MAXLOC, MINLOC and FINDLOC with DIM= on arrays of rank 2 or more are
OP_LOC_DIM, after OP_LOC_OPTS (MASK=, VALUE=, BACK=), scanning each line
along the dimension as OP_REDUCE_DIM does. RESHAPE's PAD= and ORDER= are
fields c and k of OP_RESHAPE; CSHIFT's and EOSHIFT's array SHIFT and
BOUNDARY come with OP_SHIFT_OPTS, an element per line. Nested WHERE
constructs compile with the enclosing block's control mask as the starting
"not yet handled" mask (`where_under`). BESSEL_JN(N1, N2, X) is renamed to
an array intrinsic ($bessel_jn3) in `canon_tree`; OP_BESSEL3 calls
gfortran's own three-argument functions, and for constant arguments repeats
gfortran's compile-time recurrence (`bessel_fold`): the two starting orders
correctly rounded (from REAL(16)), then (2/X)*k*last1 - last2 in the
result's precision. OUT_OF_RANGE is OP_OUT_OF_RANGE, compared in REAL(16).

## LOGICAL kinds

LOGICAL(1), (2) and (8) are the types TY_L1, TY_L2 and TY_L8 beside TY_L
(LOGICAL(4)); `is_logical` tests for any of them. Their values live in
the LOGICAL bank as LOGICAL(4) values do, so converting between kinds only
relabels the value (`convert` returns the same slot with the new type).
The kind shows in KIND, in STORAGE_SIZE and layouts (1, 2 or 8 bytes), in
TRANSFER, in unformatted records (the kind is the k field of
OP_PRINT_LOGICAL and OP_READ_LOG, and an array's `kind`), and in the
matching of arguments and generics, which compare types exactly. `.and.`,
`.or.`, `.eqv.` and `.neqv.` give the larger kind of their operands, ANY,
ALL and PARITY that of their mask, and comparisons LOGICAL(4).

## ISO_C_BINDING

`intrinsic_cbind` makes the module on first use: named INTEGER constants
for the C kinds, with gfortran's values for the system (C_LONG is 4 on
Windows), CHARACTER constants for the special characters, and symbols for
its procedures marked with a negative `syms%ieee` (an index into
`CBIND_NAMES`). `ieee_resolve` turns a call of one, under any local name,
into its hidden name: `$c_sizeof`, compiled as `storage_size(x, 8)/8`,
times `int(size(x), 8)` for an array; `$c_loc`, `$c_associated`,
`$c_funloc` (`gen_c_pointer_fn`) and `$c_f_pointer`, `$c_f_procpointer`
(`gen_c_pointer_sub`).

C pointers point into sfort's own storage. TYPE(C_PTR) and TYPE(C_FUNPTR)
are opaque types (`add_opaque_type`, with `enum_t%c_pointer` set, which
makes `==` on them an error) whose value is an INTEGER(8) slot: for C_PTR a
machine address, of a scalar's slot in its bank or of an array element
(S_CLOC_SLOT, S_CLOC_ELEM), for C_FUNPTR the procedure's number, as a
procedure pointer holds; 0 is C_NULL_PTR and C_NULL_FUNPTR. The banks and
array storage do not move while a variable lives (heap columns are
re-pointed when they grow, but a C pointer into one is not), so an address
stays valid as long as its object does. C_F_POINTER (S_CF_POINTER) makes
the pointer array's storage a Fortran pointer to that address
(`c_f_pointer` in the VM), with the bounds OP_ADIM gave. The VM remembers
the type code (`any_type_code`) of each address C_LOC gave, in a small
table hashed by address, and stops when C_F_POINTER is given a pointer of
another type or kind. C_LOC marks its object defined and untracked, as `=>`
does, since changes made through the pointer are not seen. BIND(C) is
parsed and recorded (FN_BIND, DECL_BIND, N_TYPEDEF d = 1) but changes
nothing: a program run by sfort has no C code to share names or layouts
with. The backend copies units with BIND(C) or ISO_C_BINDING as written.

## Coarrays (one image)

Coarrays run as gfortran's -fcoarray=single runs them. A coarray is an
ordinary variable with a coshape (`syms%coshape`, the N_SHAPE of its
codimensions, recorded by `note_coshapes` and taken by `add_symbol`, or for
an ALLOCATABLE coarray by its ALLOCATE). In `canon_tree`, `caf_rewrite`
replaces each coindexed object (N_COINDEX) by its object, after checking
that constant cosubscripts name image 1, and turns THIS_IMAGE, NUM_IMAGES,
IMAGE_INDEX, the cobounds, COSHAPE and the image-status inquiries into
their values. SYNC statements, CRITICAL (an N_BLOCK with ival = 2) and the
collective subroutines only set STAT= to 0. LOCK_TYPE and EVENT_TYPE are
derived types of ISO_FORTRAN_ENV with one INTEGER(8) component (a lock's
state, an event's count); LOCK, UNLOCK, EVENT POST and EVENT WAIT compile to
tests and assignments of it, with OP_FAIL_MSG for the errors that STAT= does
not catch (and for a wait no other image could end). The Fortran backend copies
units with coarrays as written and builds with -fcoarray=single.

## NAMELIST

A NAMELIST statement is an N_NAMELIST of groups; each group is a symbol
(`nml`: its N_ARGLIST of objects, `nml_scope`: where their names are looked
up). In READ and WRITE, NML=g is the format, an N_NAME with ival = 1 (a
group's name given as the format works too). The compiler expands the group
into OP_NML_ITEMs (`gen_namelist_items`): each object's displayed name (upper
case; a structure's components as P%Q%K, from its flattened symbols), its
slot or array, flags and bank and kind; the statement itself is a
list-directed READ or WRITE with OP_NML_READ or OP_NML_WRITE in place of
items. The VM writes the group as gfortran does (`nml_write`): "&GROUP", each
object's values with repeat counts, a new record after the fifth value group
and then after every sixth, " /"; strings in quotes unless DELIM= is given.
Input (`nml_read`) finds "&GROUP" (sf_format's `nml_find_group`), then reads
each designator up to "=" (`nml_designator`), works out the elements its
subscripts name, and fills them with the list-directed value readers while
`nml_value_ahead` says a value, not the next name or "/", comes next.

## Connection modes

DECIMAL=, SIGN=, ROUND=, DELIM=, PAD=, BLANK= and LEADING_ZERO= of a READ or
WRITE are in the statement's `modes` list (N_KWARG); each becomes an
OP_IO_MODE before the statement starts. OPEN's go with OP_IOSPEC (IO_DECIMAL
... IO_LEADING_ZERO), and the VM keeps them per unit (`umodes`). When a
statement starts (`start_modes`), its own modes override the unit's (an
internal file has the defaults), and they become the format engine's initial
modes as edit descriptors (SP, RD, DC, BZ, LZS; `fmt_set_modes`), the
list-directed writer's (`ld_modes`: a decimal comma and ";" in complex
values, plus signs, rounding), the reader's separator (`ld_set_comma`), the
DELIM= of CHARACTER items, and PAD="NO" (`in_pad_no`, the end-of-record
condition when a field runs past its record). INQUIRE reports the unit's
modes, or UNDEFINED for an unconnected or unformatted unit.

## Fortran 2023 intrinsics

The degree and half-revolution functions are OP_RFUNC codes (and OP_RATAN2D
and OP_RATAN2PI), which the VM computes with gfortran's own SIND ...
ATAN2PI, so run-time values agree with a compiled program. gfortran folds
constant arguments with MPFR, correctly rounded, and those values often
differ in the last bit from its run-time library's; so when every argument
is a constant expression (or in a constant initializer), the compiler adds
F_FOLD to the code (or sets field c of the two-argument ops), and the VM
computes the value in real(16), exact at multiples of a quarter turn with
gfortran's signs of zero (`fold_trig`). SPLIT is the CHARACTER function
CF_SPLIT, whose destination slot holds POS in and out. TOKENIZE fills a
hidden ALLOCATABLE array with OP_TOKENIZE (tokens, separators, first or last
positions), then assigns it to the argument. IEEE_MAX and its relatives are
computed in the VM, since gfortran's IEEE_ARITHMETIC lacks them.

gfortran 17 lacks TOKENIZE too, so the Fortran backend supplies it: the
typing pass marks each CALL of the intrinsic (`ann%helper`), and the emitter
writes a module, sfort_f2023, with a generic sfort_tokenize (the tokens
form, and the positions form for each INTEGER kind), adds `use sfort_f2023`
to each unit with such a call, and renames the calls. The code is sfort's
own, the same algorithm as the VM's `tokenize_op`.

## TRANSFER

sfort keeps values in typed banks (every INTEGER as 8 bytes, every REAL as a
double), so TRANSFER cannot reinterpret storage; it rebuilds the bytes
instead. `OP_TRANSFER` turns each element of the source (a scalar is passed
as an array of rank 0) into the bytes compiled code would hold, at its
declared kind (LOGICAL as gfortran's 0 and 1), concatenates them, and
decodes them as the elements of a rank-1 array of MOLD's type: SIZE of them,
or one for a scalar result, or as many as the bytes fill, zero bytes making
up the rest. Only MOLD's type is used, and its length for CHARACTER.
A CLASS(*) scalar source has no type at compile time: the code tests its
dynamic type against each intrinsic type's wrapper and transfers the
wrapped value of the one it holds.

## Assumed rank

An assumed-rank dummy, x(..) (an N_SHAPE with ival = 1 and no dimensions),
is rank 1 for the compiler (`dassumed_rank`, `sym%assumed_rank`) and its
storage is marked `assumed_rank`: `bind` gives it the rank of the actual
argument, whose descriptor has its extents. A scalar actual argument is
passed in a temporary array of rank 0 (copied back after the call when the
dummy may define it: `how` 7 for a variable, 8 for an array element). Since
the compiler treats it as rank 1, `check_assumed_rank_uses` allows its name
only where the rank does not matter: the inquiries (RANK, whose value comes
from `OP_RANK`, SIZE, SHAPE, the bounds, KIND, PRESENT, LEN, ...), actual
arguments (an ordinary dummy refuses it at the call) and SELECT RANK.
SELECT RANK compares OP_RANK with each RANK (n) and, in the block, binds
(OP_BIND) a new array of rank n, under the selector's name or the associate
name, to the same storage; for RANK (0) a one-element view (`bind` gives
extent 1 when the source has rank 0), used as ALLOCATABLE scalars are; in
RANK DEFAULT the name stays assumed-rank. RANK (*) (assumed-size actual
arguments) never matches.

## Submodules

The parser merges each submodule into its ancestor module once the whole
program is parsed (`merge_submodules` in sf_parser), parents before their
children, so the compiler and the backends see only modules:

- a separate module procedure defined by MODULE PROCEDURE f takes the
  header (dummies, result, prefixes) and a copy of the declarations of its
  interface body; one defined by a full MODULE FUNCTION keeps its own; either
  way the interface body leaves the module (in a named generic interface,
  its name stays, as a specific procedure);
- the submodule's procedures join the module's, each with copies of the
  submodule's USE statements (marked, `c = 1`); its declarations join the
  module's specification part, PRIVATE, as do its other procedures.

A submodule may use a module that uses its ancestor. That works because a
module's procedure bodies are compiled after every module's specification
part, and the signature pass skips a submodule's USE of a module not
compiled yet (the interface comes from the ancestor's own declarations).
A submodule's own declarations cannot use such a module (they are compiled
with the module). The module records its submodules (N_MODULE's d), so a
backend copying a module as written copies them too (at the end, since they
may use modules that come later); it does that also when a submodule uses a
module that comes after the ancestor, since merged that would be a cycle.

## Parameterized derived types

A parameterized derived type is a template: its TYPE definition is kept (a
symbol with `pdt_node` and `pdt_scope`), and each set of type parameter
values makes an instance, an ordinary derived type. `resolve_pdt_decl` runs
on a declaration of TYPE(t(...)) before anything else looks at its type:

- it takes the values given (by position or keyword) and the defaults of the
  others, evaluated in order in a scope of their own under the type's scope,
  where each parameter is a named constant, so a default may use an earlier
  parameter;
- the instance is the TYPE definition compiled again in that scope, under the
  name `t(v1,v2,...)`, so that kinds, bounds and lengths that use the
  parameters are constants (`pdt_home` keeps checks about the type's module
  right); instances are cached by definition and values, so the same values
  give the same type everywhere;
- the declaration is rewritten to name the instance, so the rest of the
  compiler (leaves, assignment, arguments) sees an ordinary derived type.

The instance records its parameters' names and values (`tpnames`,
`tpvals`), and canonicalization turns an inquiry `x%n` into the constant
(`tparam_inquiry`). A structure constructor t(8, 3)(...) (the parameters in
the N_CALL's `d`) is resolved the same way, in canonicalization.

Each object also carries its LEN parameters as hidden INTEGER components
(`$n`, after the others, with the value as default), which constructors and
I/O leave out. They make assumed parameters work: the instance t(8,*) of a
dummy argument is compiled with 1 in place of each `*` (its CHARACTER
components of that length get length -1, the actual's), and since each
array component of a structure dummy is bound to the actual's array, it
takes the actual's shape. `pdt_compatible` lets an instance with the same
KIND and fixed LEN values be passed to it, and `x%n` reads the hidden
component. Assigning to a type parameter is an error (op = -7 marks the
reference made from x%n).

A local variable of a procedure whose LEN values are known only at run time,
`type(t(8, n))`, has the same instance as an assumed dummy (t(8,*)); its
declaration's value expressions are kept (`pdt_rt_decl`, `pdt_rt_list`),
and on entry `pdt_runtime_init` computes them (in the variable's scope),
stores them in the hidden components, and in a scope where the parameters
name those values allocates each component whose bounds or length use them,
as an automatic array or CHARACTER variable is (`allocate_automatic`,
`OP_ACLEN`, `init_length`); for an array of structures, with the array's
dimensions after the component's. Deferred parameters (`:`, with ALLOCATE)
are not done: an ALLOCATABLE structure lives in its type's heap, whose
leaves are rectangular arrays shared by all objects of the type.

## Generic interfaces

A generic interface records its specific procedures (by name until the
procedures of its scope are declared, then by procedure number) and gives
its name a symbol with a `gen` index; USE copies that index, and two
modules' generics of one name are merged. When a statement is
canonicalized, a call of a generic name, an operator with an operand of
derived type or a defined operator `.name.`, and an assignment for which
`assignment(=)` has a matching specific are rewritten into calls of the
specific whose dummies match the actual arguments in type, kind and rank.
The specific is called through a hidden alias, as for type-bound
procedures, so it may be PRIVATE to its module. An interface block for a
generic name that the scope imports makes a new generic of the scope that
starts with the imported specifics, leaving the imported one unchanged.

## Statement labels

The parser attaches each label to its statement; a label on END DO, END IF,
END SELECT or END becomes a labeled CONTINUE at the end of the loop body,
after the construct, or at the end of the unit, and a labeled DO takes the
statements up to its terminal one as its body. The compiler records where
each label is and leaves GO TO jumps to be patched at the end of the program
unit. Every block (each `gen_block` call: a DO body, an IF arm, a CASE) has
an id, and a label or branch records the path of block ids around it; a
branch is allowed only when the label's path is a prefix of the branch's,
that is, into the same block or an enclosing one. END=, ERR= and EOR= read
the status into a hidden IOSTAT variable and branch on it; a condition with
no label still stops the program (`OP_IORAISE`).

## Constant expressions run on the VM

PARAMETER values, initializers, kind selectors and constant intrinsic arguments
are compiled like any expression, run immediately on the VM, and then the code
is discarded, keeping only the resulting constant slot. Compile-time and
run-time arithmetic therefore cannot disagree. In constant mode, names must be
named constants, and runtime errors such as overflow become source errors.

## Checks

| Situation | Result |
|---|---|
| INTEGER overflow, division by zero, `mod`/`modulo` by zero, `0 ** negative` | runtime error |
| REAL to INTEGER conversion out of range or NaN | runtime error |
| DO step of zero | runtime error |
| Reading a variable or array element with no value | runtime error |
| Array index or section out of bounds, a zero section stride | runtime error |
| Arrays of different shapes in one expression or assignment | runtime error |
| Using an unallocated array, allocating an allocated one | runtime error |
| Assigning a DO variable inside its loop, or a PARAMETER | source error |
| REAL division by zero, `sqrt` of a negative | IEEE Infinity / NaN, as compiled code |

REAL(4) transcendental functions call the REAL(4) library routines (`expf` and
so on), as compiled code does, so results match gfortran bit for bit.

## List-directed output rules (measured from gfortran)

Every item after the first is preceded by one blank, except that two adjacent
character items are written with no blank between them. A record starts with a
blank. An empty `print *` writes an empty line.

| Type | Layout |
|---|---|
| INTEGER(4) | right-justified in 11 columns |
| INTEGER(8) | right-justified in 20 columns |
| LOGICAL | `T` or `F` |
| CHARACTER | the characters, no padding |
| REAL(4) | 9 significant digits |
| REAL(8) | 17 significant digits |

For REAL values, the value is first rounded to d significant digits (9 or 17):

- **Fixed form** when 0.1 ≤ |rounded value| < 10^d: right-justified in 12
  (REAL(4)) or 20 (REAL(8)) columns, then 4 or 5 trailing blanks.
  Examples: `0.100000001`, `80.0000000`, `100000000.`.
- **Exponent form** otherwise: one digit before the point, with a 2-digit
  (REAL(4)) or 3-digit (REAL(8)) exponent, right-justified in 16 or 25 columns.
  Examples: `1.00000001E-10`, `1.0000000000000001E-005`.
- **Zero** prints as `0.` followed by d−1 zeros; a negative zero keeps its sign.
- **Infinity and NaN** are right-justified in 16 or 25 columns, with no
  trailing blanks.

The digits come from one correctly rounded internal `ES` write of the host
compiler, which is then laid out in fixed or exponent form. INTEGERs, list-directed
and with I editing, are written without the host's run-time library
(`int_str`, `int_edit`): each call of it costs some microseconds.

## Derived types

A derived type is flattened into leaves, one per component of intrinsic type,
with nested types expanded (paths such as `v%x`). A variable `p` of the type
is a set of hidden variables named `p%x`, `p%v%x`, ...; an array of the type
has one array per leaf, whose first dimensions are the component's and whose
last are the variable's, so `pts(i)%v(j)` is element `(j, i)` of the array
`pts%v`. Before a statement is compiled, each component reference is
rewritten into an ordinary reference to its leaf variable, so subscripts,
sections, array expressions, checks, arguments and I/O need no special code.
Structure assignment, constructors and arguments work leaf by leaf; a
structure argument is passed as its leaves, so array components share storage
like any array argument.

An ALLOCATABLE array component is a leaf like any other, an allocatable
hidden array; since leaves of an array of structures are rectangular arrays,
such components are allowed only in scalar structures for now. A
deferred-length CHARACTER component is a CHARACTER leaf whose elements keep
their own lengths, so it works in arrays of structures too; "unallocated"
is "undefined". Structure assignment copies an allocatable leaf with
`OP_ASSIGN_ALLOC`, which also copies an unallocated status. An ALLOCATABLE
dummy argument takes over the actual argument's array descriptor for the call
(`OP_AMOVE`) and gives it back afterwards, so allocation in the callee is seen
by the caller; MOVE_ALLOC is the same move.

An ALLOCATABLE scalar of intrinsic type is an ALLOCATABLE array of rank 1
and one element (`sym%alloc_scalar`, and `is_scalar` in its array metadata
for messages), as a scalar pointer is: canonicalization (`deref`) turns
each use of it into a use of its element, except in ALLOCATE, DEALLOCATE,
ALLOCATED and MOVE_ALLOC, which take the variable itself. ALLOCATE gives it
bounds 1:1; an assignment to it allocates it first if it is not
(`allocate_scalar_if_needed`). So the array machinery provides allocation
status, STAT=, the errors for using an unallocated variable or allocating
an allocated one, ALLOCATABLE dummies (`dalloc_scalar`, passed with
`OP_AMOVE` like arrays) and deallocation of INTENT(OUT) ones. A function
with an ALLOCATABLE scalar result keeps it as such an array
(`ralloc_arr`); on return its element becomes the ordinary scalar result,
so callers are unchanged. An ALLOCATABLE scalar component is a leaf of the
same kind (`leaf%alloc_scalar`), so structure assignment copies it with
`OP_ASSIGN_ALLOC` and a constructor allocates it (`assign_leaf`). In an
array of structures its leaf holds box numbers, as for an ALLOCATABLE array
component, with boxes of rank 1 (`sym%box_scalar`); the window on an
element's box is itself an ALLOCATABLE scalar, so `deref` applies to it.
`OP_AMOVE` keeps a window's box number, so MOVE_ALLOC into or out of an
element's component writes back when the window is unbound (MOVE_ALLOC,
flagged in field b, also takes the storage from the source's box, which
an argument passed with `OP_AMOVE` only borrows). An INTENT(OUT) array of
structures releases every box of each such leaf (`OP_BOX_CLEAR`).
An ALLOCATABLE scalar of derived type is instead a handle
into its type's heap, as a pointer is (0 when unallocated); an ALLOCATABLE
dummy of derived type (TYPE or CLASS) is passed as that handle and back,
like a pointer dummy (`dptr_dt`, with `dalloc` set and rank 0). An
INTENT(OUT) one is given its handle anyway, so that the callee can finalize
and free the object on entry; MOVE_ALLOC of such scalars moves the handle.
Deferred-length CHARACTER scalars stay CHARACTER
slots whose "unallocated" is "undefined"; a typed ALLOCATE gives one blanks
of the length, and gives a deferred-length array its element length
(`OP_ACLEN`).

An elemental procedure of derived type called with arrays of structures
runs in the element loop, like an elemental intrinsic: the loop's shape comes
from one leaf of the array (the same section of it, for a section such as
`v(2:)` or `m(i, :)`), and each call gets the element `v(lo + k*st)` (or
`v(iv(k))` for a vector subscript, `x(k)%c` for a component `x%c`). A scalar
structure argument is passed unchanged. An elemental function with a result
of derived type fills a hidden array of results, one call per element, after
evaluating array arguments that are not variables into hidden arrays.
MERGE (with a scalar mask) and PACK of structures, array constructors of
structures used as arguments, and `(x)` (a copy) of a structure are compiled
leaf by leaf into hidden variables; PACK of structures with array,
ALLOCATABLE or POINTER components packs the indices of the selected elements
(so the mask is evaluated once) and copies those elements, and then VECTOR's
remaining ones, into a hidden array through an array constructor. Sections of arrays of structures are I/O
items through an implied DO over their elements (input) or a hidden copy
(output).

A type-bound procedure call `obj%b(args)` is rewritten, before the statement
is compiled, into a call of the bound procedure with `obj` inserted as its
PASS argument. The procedure is found in the scope where the type was
defined and called through a hidden alias symbol, so a PRIVATE procedure can
be bound and called from other modules. Without EXTENDS there is no dynamic
type, so CLASS(t) dummies are TYPE(t) ones and calls are resolved statically.

### ALLOCATABLE array components

An ALLOCATABLE array component of derived type in a single structure, as in
`v%xx(:)`, is stored like an ALLOCATABLE array variable of that type: one
ALLOCATABLE array per leaf (`v%xx%month`, ...), and a symbol `v%xx` of the
type, so ALLOCATE, assignment and the rest find it by name.

In an array of structures each element may have an array of its own size,
which flat leaf arrays cannot hold. Such a leaf (ragged) holds instead an
INTEGER array, of the shape of the structures, of box numbers; a box is an
array of the VM, made at run time, and 0 means unallocated. A reference to
one element's array, `p(i)%x(j)` or the whole `p(i)%xx`, becomes a window:
an ordinary hidden ALLOCATABLE array (or, for a component of derived type,
a hidden variable whose leaves are windows) that every array operation can
use as it is. Each statement binds the windows it uses to their boxes
(`OP_BOX_BIND`, which shares the box's storage, as a bound dummy does) and
writes them back at its end (`OP_BOX_UNBIND`), keeping a change (allocation,
reallocation, deallocation, newly defined elements) unless another window
wrote the box since. A statement binds only the windows of its own
expressions: those of the statements inside a construct are bound by those
statements, each time they run. Assigning a whole array of such structures
copies every box (`OP_BOX_COPY`), and the element-by-element copies go
through windows, so copies are deep. A component of an element whose
elements have such components of their own (a third level) is not
supported.

The elements of such a component may themselves have deferred-length
CHARACTER components, POINTER components (handles) and ALLOCATABLE scalar
components of derived type; their leaves are boxes like the others. A
deferred-length CHARACTER leaf (`box_own`, and its windows `own_lengths`)
keeps a length and a defined flag per element, so ALLOCATED of one
element's component asks that element, and copying such an array of
structures copies the flags with the values (`OP_ASSIGN_ALLOC`), leaving
unallocated components unallocated. ALLOCATE (x, SOURCE=src) of an array of
derived type without bounds takes them from src (`bounds_from_source`).

## Characters

A CHARACTER slot holds a string together with its length. A variable of
fixed length starts as blanks of that length, and assignment (`OP_CSET`)
pads or truncates the value to the variable's current length; a deferred-length
variable takes the value as it is. A dummy of assumed length receives the
actual's value, length included, so the same rule gives it the actual's
length. A length that depends on arguments is set on entry (`OP_CINIT`).
Elements of a CHARACTER array are strings, and each array records the length
its elements are fitted to.

An internal WRITE runs the ordinary output code with the records captured
instead of written. PRINT_END then checks them against the internal file (a
scalar: one record of its length, given in a slot; an array: one record per
element) before storing them: a scalar's record goes to a slot and is assigned
to the variable, unless IOSTAT= reports a condition, and an array's records
go straight into its elements. A record too long is the end-of-record
condition, one too many the end-of-file condition (IOSTAT= -2 and -1, as in
gfortran). An internal READ from an array reads the elements, joined, as
records of their length. Because a function called in an output list may
itself do an internal WRITE, the state of the interrupted output statement is
saved and restored.

## Formatted output

A format string is parsed at compile time into a flat list of edits with group
markers, so syntax errors are reported with their position in the string. At
run time each output item takes the next data edit; control edits on the way
are applied, and repeat counts, nested groups, `:` and format reversion follow
the standard.

A FORMAT statement never reaches the compiler. The parser rebuilds its text
from the tokens (blanks outside strings do not matter in a format) and keeps
it, with its label, until the end of the program unit. Then every PRINT,
WRITE or READ that gave that label gets a string node holding the text, so
the compiler sees a format given as a string. Each procedure resolves its own
labels when it ends, so an internal procedure cannot use its host's FORMAT
statements, as the standard says.

Each number or logical value is converted by an internal WRITE of the host
compiler, with the single data edit preceded by the sign, scale and rounding
modes in effect, and with a variable of the item's own kind. Since sfort is
built with gfortran, the digits, field overflow and exponents are exactly
those of gfortran. sfort itself handles strings, `A`, positioning and
records.

## Input

Input shares the format walker with output: each item takes the next data
edit, which selects a field of the current record, and `/`, reversion and
the end of a record read the next record. List-directed input is split into
values by a small scanner that handles separators, null values, repeat counts,
`/` and quoted strings. Every value is then converted by an internal READ of
the host compiler with the item's kind (and, for formatted input, the same
edit descriptor and BN/BZ mode), so the accepted forms and the errors are
gfortran's. A null value leaves its item unchanged; an array element is read
through a copy that keeps its old value and defined flag. As in gfortran,
with DECIMAL='POINT' a `;` by itself after the first item is a null value
(the standard makes it a separator only with DECIMAL='COMMA'), which data
files written for gfortran use to end a line's values.

## Files

Unit numbers are passed to the host's runtime library: OPEN, CLOSE,
INQUIRE and the positioning statements run the host's own statements, records
are written with the host's `write (u, '(a)')` and read a record at a time
with non-advancing host reads. sfort lays out every record itself, so output
to a file is the same as to standard output, while IOSTAT= values, IOMSG=
messages, NEWUNIT= numbers, implicit `fort.N` files and the treatment of
STATUS= and POSITION= are gfortran's. The specifiers of a file statement are
evaluated first, passed by `OP_IOSPEC` (specifier, slot) and then run by one
`OP_IOCTL`. ERR=label on a file statement adds a hidden IOSTAT= variable
(when the statement has none) and a jump to the label when it is positive.
INQUIRE's character and integer specifiers are those of the host's INQUIRE,
except that a sequential unformatted file (which sfort opens as a stream) is
reported as sequential. An I/O statement started by a function during another one is
allowed on a different unit: the interrupted statement's state (its record,
format position and unit) is pushed and restored when the inner one ends.

A non-advancing READ keeps the rest of its record, and its position, in a
small table by unit; the next READ of that unit starts there instead of
reading a record. OPEN, CLOSE, REWIND, BACKSPACE and ENDFILE drop the kept
record. A field that runs past the end of the record sets the end-of-record
condition, which ends the statement after that item is stored. Units whose
end of file has been read are remembered, so that a further READ fails with
IOSTAT 5001 as in gfortran. For IOMSG=, conversion errors take the message of
the host's own internal READ (with the item number of the statement).

### Unformatted files

An unformatted WRITE collects the bytes of its items, each at its kind, in a
buffer, and writes the buffer with one host WRITE at the end of the
statement. On a stream file that is all. A sequential unformatted file is
opened as a stream instead, and sfort writes each record with its length in
4 bytes before and after it, as gfortran does, so the files are the same.
This lets an unformatted READ read a whole record and hand its bytes to the
items one by one, which the host's sequential READ, item by item, could not.
BACKSPACE steps back over a record by its trailing length, and a WRITE
truncates the file after the record it writes, as for a sequential file.

## Native modules

A module preceded by a `!$sfort native` comment is compiled by gfortran into a
shared library that sfort calls.

**Finding the directives.** Before parsing, `sf_native` scans the source for
the directives. For each native module it takes the text of the modules
defined before it (which it may use), its own text up to `END MODULE`, and
that line.

**Compiling.** The compiler compiles the module's declarations and procedure
interfaces as usual, but not the executable statements of its procedures.
Each procedure body becomes one `OP_NATIVE` instruction, placed after the
code that sets up the dummies and allocates an explicit-shape result. So
sfort's own argument passing still does all the work of a call: keyword and
OPTIONAL arguments, copy-in and copy-out of sections, elemental calls.

**Wrappers.** For each procedure the compiler writes a wrapper into the
module's text, just before `END MODULE`. A wrapper inside the module can
call private procedures, such as the specific procedures of a public generic
interface. A PUBLIC statement naming the wrappers is added before the
module's CONTAINS: in a module whose default is PRIVATE, gfortran 16 gives
the wrappers hidden visibility on Linux and other ELF systems, and the library
would not export them. Every wrapper has the same C interface,
`(void **argv, int64_t *dims)`:
- `argv` holds the address of sfort's storage of each argument, then of the
  result; null for an absent OPTIONAL argument.
- `dims` holds the extents of the array arguments.

The wrapper turns each address into a Fortran pointer of sfort's storage
type with `c_f_pointer`. That storage type is INTEGER(8), REAL(8),
COMPLEX(8) or default LOGICAL. The wrapper then calls the procedure with
keyword arguments:
- An argument of a 4-byte kind is copied into an allocatable variable of the
  dummy's kind, and copied back unless it is INTENT(IN).
- An absent argument becomes a disassociated pointer or an unallocated
  variable, so the procedure sees it as absent too.
- REAL(8), INTEGER(8), COMPLEX(8) and LOGICAL arrays are passed without
  copying.

Because every wrapper has the same interface, the VM needs no description of
signatures and no foreign-function library: `OP_NATIVE` fills `argv` and
`dims` from the dummies' slots and arrays and calls the wrapper.

**Checks at the call.** INTENT(IN) arguments must be defined, which for an
array means completely defined. After the call, the other arguments and the
result are marked defined.

**Building and loading.** The library source is hashed together with the
compile command, and the library is built into a cache directory on first
use. It is compiled to a temporary name and then renamed, so an interrupted
or concurrent build leaves no partial library. `sf_dl.c` loads it with
`LoadLibrary` or `dlopen`; this is sfort's only C code. If gfortran fails,
sfort shows its messages and the path of the source it wrote.

**Run-time state.** sfort links the gfortran run-time library statically, so a
native library has its own copy, with its own units and random number state.
To keep output in order, sfort flushes standard output before each native
call, and each wrapper flushes unit 6 before returning.

## The Fortran backend

`--emit-fortran` and `--compile` turn the program into Fortran that gfortran
(or another compiler) builds into an executable. The bytecode compiler cannot
be the backend's front end: canonicalization (`canon_tree`) splits structures
into leaf variables and rewrites the tree it compiles. So the driver first
compiles the program to bytecode as usual (errors are sfort's), then parses
the source again, and the backend works on that fresh tree:

```text
parse ─► compile to bytecode (checks; the tree is consumed)
parse ─► sf_typing (types, units) ─► sf_emit_fortran ─► gfortran
```

`sf_typing` is a pass of its own over the parsed tree, with its own symbol
tables:
- scopes for modules, procedures, BLOCK and DO CONCURRENT/FORALL, with host
  association and USE (renames, ONLY);
- derived types as scopes of components, and each structure's type kept by
  its symbol (`tinfo_t%dts`), so a structure imported without its type still
  has one;
- named INTEGER constants evaluated for kinds (`kind`, `selected_real_kind`,
  `selected_int_kind`, ISO_FORTRAN_ENV);
- generic interfaces and defined operators resolved to the specific
  procedure whose dummies match the arguments' types.

It records the type, kind and rank of every expression node (`ann`) and, for
each unit (main program, external or module procedure, module specification
part), whether it can be translated, or the first construct that cannot and
why. An internal procedure belongs to its host's unit.

Some features gfortran lacks or gets wrong are lowered into ones it has, so
the backend builds programs gfortran cannot:
- An enumeration type (F2023) becomes, in a generated module used where it
  was declared (`sfort_enum_<name>`), a derived type with one INTEGER
  component, its enumerators named constants of it, and generic INT, HUGE
  (with an assumed-rank argument), NEXT and PREVIOUS (a pure specific, and an
  impure one with STAT, which a pure procedure could not define) and
  relational operators, all elemental. Formatted I/O of the type is that of
  its component. SELECT CASE on one selects on INT of it, with the
  enumerators' ordinals (from the typing pass, `tinfo_t%ord`) as the values,
  by the names the module gives them (`sfort_ord_<enumerator>`).
  USE statements are hoisted to the top of each unit so that the module's
  can join them.
- A VALUE array dummy (F2008) becomes an INTENT(IN) one plus a local copy
  (`sfort_` and its name, ALLOCATABLE with SOURCE= when assumed-shape) made
  where the executable part starts, and the executable part refers to the
  copy, except in PRESENT.
- x = t(..., m, ...), with m an ALLOCATABLE variable for an ALLOCATABLE
  component (gfortran and ifx crash when m is unallocated): the constructor
  without m, by keywords, then `if (allocated(m)) x%c = m`. The typing pass
  marks such arguments (`moved`, `kwname`), only for a scalar target that
  the constructor does not use, and a type that extends none.

- Each instance of a parameterized derived type (found by the typing pass,
  which declares it with its parameters as named constants, `insts`) becomes
  an ordinary derived type named after its values (`matrix_8_2_3`), written
  where the parameterized type is defined, with the values printed in place
  of the parameters; declarations name the instance (`decl_inst`), a type
  parameter inquiry is its value, and the type's name in PUBLIC, PRIVATE
  and USE lists stands for its instances (`pdt_ref`). This is done only when
  every unit is translated (a unit copied as written, such as a procedure
  with an assumed-parameter dummy, uses the parameterized type itself, which
  is then written as it was).

`sf_emit_fortran` prints a translated unit from the tree and copies any other
unit from the source text as written, between the lines its node records
(`node_t%end_line`). What it prints is meant to be read and maintained:
- Long statements are broken at a blank after a comma at the lowest
  parenthesis depth in the second half of the line (`put`), continued with
  "&" and indented; only a token too long for that is split inside.
- A logical IF stays one (the parser marks it, N_IF `ival` 1), unless its
  statement needs more than one line (a conditional expression computed
  first, a long statement), when it becomes an IF construct. WRITE and READ
  with a format stay in that form (N_PRINT `name` 'parens').
- Kinds are written as the source names them: the default kind as the type
  alone, else a named constant the unit sees that the source uses as a kind
  of that type (`tsym_t%as_kind`, so `wp` is not written for an INTEGER kind
  of the same value), else an ISO_FORTRAN_ENV constant (`real64`, `int64`)
  with a USE of it added to the unit (`need_use`, `add_uses`), else the
  number. Implicitly typed names are declared together, one declaration per
  type.
- Tidying as written:
  - `put` joins a declaration to a line of the run of declarations just
    written (`joined`, `run_lines`: nothing else written since, checked
    against the end of `out`) with the same indentation and text before
    ` :: ` (a type and attributes, or an attribute statement,
    `is_decl_spec`): the latest such, where the result fits `JOIN_WIDTH`
    and the declaration names nothing the lines after that one declare;
    in a type's components (`run_ordered`) only the line just before. Not
    a statement with a comment on its line (`no_join`, set by `emit_stmt`
    from `comment_on`).
  - `order_spec`, as execution starts, reorders the written specification
    part of a procedure (from `spec_from`, after USE, IMPLICIT and the
    comments describing it, which `emit_implicit` writes before the
    implicitly typed names' declarations): the declarations of dummies
    first, in argument order, each after the declarations of what it
    names (visited depth first), then the rest as written; a declaration
    of dummies and locals is split. Left as written if it has an IMPLICIT,
    USE or directive, or if a name the moved declarations need is in
    another statement (PARAMETER, COMMON, DATA, ...).
  - `with_constants`, on the finished text, finds the declarations of
    named constants in programs and procedures (one line, without a
    comment; values naming only intrinsics and `dp`, of `sfort_kinds` in
    that unit), groups them by name and by declaration (`first_alike`, a
    hash), reports each name defined more than once, and with
    `share_constants` moves the definition most units have to a module
    `sfort_constants`, which those units USE after their other USEs; not
    in a unit with a USE without ONLY.
  - `with_module_constants`, before it, does the same within the module
    of external procedures (`pmod`), always: a named constant that two or
    more of its procedures define alike (one entity to a line) is declared
    once in the module's specification part, PRIVATE (a program using two
    such modules sees no clash), and the procedures' declarations go; they
    reach it by host association, and one that defines it otherwise keeps
    its own, which hides it. A value may name intrinsics and constants
    moved before it, and a procedure's declaration goes only if its own
    declarations of those went too (`own_ok`); not a name of a procedure
    of the module or in its specification part, nor in a module with an
    IMPLICIT statement that types names.
  - `intrinsic_clashes`, once a program or procedure is written, finds
    the names its declarations (at its body's indentation) give that are
    in `STANDARD_FUNCTIONS`, and reports them or, with `rename_intrinsics`,
    renames them in its text (`word_renamed`, `fresh_name`), internal
    procedures included; it leaves a name it cannot rename by words alone
    (a type keyword, `name=` inside parentheses, a name in EXTERNAL,
    INTRINSIC or NAMELIST, a keyword argument of the source, a library's
    dummy).
  - `emit_procedure` gives a function without RESULT one (unless
    `keep_results`, or the source has its name as a keyword argument,
    `kwarg_named`), named by `fresh_name`; the type of its prefix becomes a
    declaration `emit_implicit` puts first (`res_decl`), which `order_spec`
    places after the dummies (`res_name`: a class of its own, never
    joined), and once the body is written its name is renamed in the text
    (`word_renamed`: not in comments, literals or components). Interface
    bodies made from it know the name (`added_result`).
  - `expr_text` writes a DOUBLE PRECISION literal with the kind `dp`
    (`dp_literal`) and KIND(1d0) as `dp`, where the unit takes `dp` from
    `sfort_kinds` (`sfort_dp`: not in its own definition), and a call of
    an intrinsic by a specific name as its generic (`generic_call`), where
    every argument has the type and kind the specific name takes.
  - `emit_body` leaves out a RETURN that is the last statement of a
    procedure and is not branched to.
  - `element_run` (from `emit_range` and `emit_body`) writes a run of at
    least 3 (2 where they continue a run the line's width ended,
    `run_next`) assignments to consecutive constant elements of a rank-1
    array as one assignment to the section, where the values are
    `plain_expr` (no calls but of intrinsics) and do not name the array,
    no later statement is branched to, no comment is among them, and the
    array is not CHARACTER, derived, or in EQUIVALENCE; values are
    converted to the array's type and kind (`converted`), equal ones
    written once.
  - `negated` (the conditions GO TO restructuring makes) and `cond_text`
    (an IF or DO WHILE condition that is .NOT. x) write the opposite
    relation where it is exact (`flipped`: == and /= of intrinsic types,
    the others of INTEGER and CHARACTER), De Morgan's laws over .AND. and
    .OR. of such (`demorgan`), and .EQV. as .NEQV.; `expr_text` flips
    .NOT. of a single relation anywhere.
  - `expr_text` spaces a product (`heavy_product`: a factor in
    parentheses or a function reference) where it is not an operand
    (`in_operand`) nor inside a reference, its left factors of the same
    product too (`in_chain`); `spaced_products` (default on).
  - `emit_body` writes statement functions as internal functions:
    `plan_stmt_fns` picks them (types from `name_tinfo`; none in an
    internal procedure, `internal_depth`) and the names to drop,
    `drop_entities` takes those out of the declarations written (a
    continued one written anew by `put`), `put_stmt_fns` writes the
    functions after CONTAINS, which it adds where the unit has none. The
    syntax tree keeps the statement functions, so `plan_pure` and
    `plan_simple` judge the unit as before.
  - `plan_error_stop` (`--error-stop`, before `plan_pure`) makes the
    STOP statements of procedures that say an error (a message folded
    into it, or a code other than 0; a bare STOP ends the program
    normally, status 0, and stays) ERROR STOP in the syntax tree (`ival`),
    keeps the constant message before one without a code, or with code 1
    (gfortran's status for ERROR STOP with a message; ifx gives 128), in
    `stop_msg`, its lines apart and blank lines at either end left out,
    and marks its output statements `dropped`, which `emit_stmt` and
    `plan_pure` skip; the STOP is written with a line of code for each
    line of the message.
  - `--partial` (`partial_units` in the driver) lets the backend write
    a file sfort rejects in part. sfort cannot carry on after a source
    error (`die` stops), so the driver runs itself again with
    `--partial-probe=FILE` (compile, then stop; `die` writes the error's
    line to FILE) and `--partial-skip=a-b,...`, the lines of the program
    units found so far blanked (`skipped_source`, line numbers kept),
    until the rest compiles; each time the unit holding the error
    (`unit_ranges`, by first and END statements) is added, and an error
    outside one is reported as it is. The units left out are copied as
    written (`partial_head`, modules, before the rest; `partial_tail`,
    after it, `with_partial`), with `allow_undefined` (calls of them) and
    `keep_external` (a copied unit may call the others as external
    procedures).
  - `select_chain` (as an IF construct is written; `--keep-if-chains`
    turns it off) writes as SELECT CASE an IF construct of three or more
    tests of one scalar INTEGER or CHARACTER variable against literals:
    each condition `v == c` either way round, an `.OR.` of those, or for
    INTEGER `lo <= v .and. v <= hi` (or with `>=`) as a range; ELSE as
    CASE DEFAULT. Not where a value meets two tests (the first wins in an
    IF; overlapping cases are an error): the conditions have no side
    effects, so the same arm runs.
  - `plan_simple` (after `plan_pure`) finds the external procedures that
    could be SIMPLE: pure, with no reference to a variable of COMMON or
    from outside (`outer_variable`, which counts USE association by the
    flag `used` of the typing pass's copies of a module's entities), and
    calling only procedures found simple (a fixed point). `emit_procedure`
    notes them; `add_interface` drops the note from interfaces.
  - `no_comments` makes `comments_before`, `trailing_comment` and
    `emit_logical_if` drop every comment but directives
    (`directive_comment`).
  - `cased` (from `put_comment` and the writers of trailing comments)
    writes a comment in capitals only in sentence case with
    `sentence_comments`: `cap_next` carries the end of a sentence from one
    comment line to the next of the same paragraph (`cmt_end`).
  - `comments_before` writes a comment line of only `!`, or with no
    letter or digit unless `keep_rules` (`rule_comment`), as a blank line
    between two comment paragraphs, else not at all.
  - A signed right operand is in parentheses after an arithmetic
    operator, a*(-b), not after a relational or logical one, x < -1.0.
  - The module of procedures has the one IMPLICIT NONE (`pm_member`: its
    procedures write none; `add_interface` gives interface bodies their
    own).
  - Modules are PRIVATE by default (`default_private`): a translated
    module of the source gets `private` and PUBLIC for what it declares
    and imports by ONLY, less what has an access already (`put_access`,
    after its IMPLICIT statement); not one with a USE without ONLY, an
    enumeration or a default access statement. The modules sfort makes are
    noted (`note_gen_module`) and, in the finished text, given `private`
    and PUBLIC for the names USE ONLY statements of them take, or all
    their procedures for a library or the interfaces module
    (`with_access`); one some unit USEs without ONLY stays PUBLIC.

- The kind of DOUBLE PRECISION (`dp_kinds`, unless
  `--double-precision=keep`) is `dp`, a named constant `kind(1.0d0)` of a
  module `sfort_kinds` written first when anything uses it (`kinds_used`,
  `with_kinds`): `kind_text` gives it for REAL and COMPLEX of kind 8 (with
  "sfort_kinds:dp" in `iso`, which `need_iso` turns into a USE), or
  `sfort_dp` (USE with a rename) where the unit has another entity `dp`,
  or the unit's own `dp` if that is a named constant of the value.
  `type_spec` writes DOUBLE PRECISION, DOUBLE COMPLEX, and REAL or COMPLEX
  with the literal kind 8 (REAL(8), REAL*8, COMPLEX*16) through it;
  `expr_text` writes DBLE(x) as REAL(x, KIND=dp) and DCMPLX(x, y) as
  CMPLX(x, y, KIND=dp); COMMON modules and assumed abstract interfaces
  use it too. A module whose specification part uses it declares it
  PRIVATE (`private_kinds`), so its users do not get it from there. A
  procedure's prefix is written in its own scope, its USEs passed to its
  body (`head_need`).
- Statement labels are written only where something branches to them
  (`label_used`); a DO loop is written with END DO, so its CONTINUE goes.
- A conditional expression that is the whole right side of an assignment
  becomes an IF construct assigning the variable; one inside an expression
  is computed first into a temporary (`sfort_cond<k>`). A rank-1 array
  variable in a multiple subscript is indexed from 1 where its declared
  lower bound is 1 (`lower_bound_one`), else from LBOUND; one meeting AT is
  indexed itself rather than packed into a temporary (`sfort_items<k>`).
- Format strings with an apostrophe and no quote are delimited by quotes.
- A variable a DATA set gives its whole value (`find_data_inits`: a whole
  variable of intrinsic type and constant bounds, not a dummy, in COMMON,
  EQUIVALENCE or a NAMELIST, or POINTER, TARGET or ALLOCATABLE, initialized
  by that set alone, every value a literal) gets the value in its
  declaration, and the set goes: `real, parameter :: x(5) = [...]` when
  nothing in its unit, internal procedures included, may define it, else
  `real, save :: x(5) = [...]`; in a module only the latter, as other units
  may define it. "May define" is decided from the syntax, conservatively
  (`stmt_defines`): the target of an assignment, a DO or implied-DO
  variable, an argument of a CALL or of a reference to a procedure that is
  neither intrinsic nor a statement function (the typing pass records which,
  `tinfo_t%callee`; not one passed to an external procedure of the file
  whose dummy is INTENT(IN), declared or inferred, or to an internal
  procedure of the unit whose dummy is, `keeps_arg`), a
  selector, any mention in a READ, OPEN, ALLOCATE, pointer assignment,
  FORALL and the like. An array DATA sets give element by element
  (`element_inits`: every set naming it names only its elements, at
  constant subscripts, each element once, all of them) gets its whole
  value so too, the values put in array element order. Runs of four or more equal values
  become SPREAD, rank 2 and more RESHAPE, and CHARACTER values of different
  lengths a constructor with a type spec of the longest.
- Local variables of a program or procedure that get a value once and
  that nothing may define (as above) become named constants too, added to
  the unit's `dinits`:
  - one whose declaration initializes it (`init_constants`): such a
    variable is SAVE and keeps that value, so PARAMETER means the same; a
    whole variable of intrinsic type declared once, with no attribute a
    named constant cannot have, not in COMMON, EQUIVALENCE, a NAMELIST, a
    DATA or an attribute statement; the declaration is written with
    PARAMETER and its own initializer (an empty `init`);
  - with `--named-constants` (`named_constants`), one given its value by
    one of the unlabeled assignments that begin the executable part
    (`lead_constants`), which runs once before anything
    else: a whole variable declared once as above (no initializer,
    constant bounds and length) or typed implicitly, not a dummy or the
    function's result, not mentioned by the assignments before it, with a
    constant expression (`const_ok`: literals, a named kind only one the
    declaration's kind names, operators, the standard intrinsic functions
    a constant expression may reference (not COMMAND_ARGUMENT_COUNT,
    PRESENT, THIS_IMAGE, ...), array constructors, and named constants declared in an earlier statement,
    `earlier`; for a name typed implicitly, whose declaration is written
    first, no names); the assignment goes (it joins `dsets`).
  Neither takes an array an element of which is an actual argument of a
  procedure (`element_passed`): sequence association needs a variable;
  nor a variable in the argument of IS_CONTIGUOUS or LOC, whose results
  for a constant's section differ from a variable's, or of FINDLOC, which
  gfortran folds wrongly for a REAL constant and an INTEGER value. A
  procedure whose saved variables all become constants may be PURE
  (`data_all_constants` lists them). `lead_constants` is not the
  default, since its expression was evaluated at run time: gfortran folds
  expressions of named constants as it compiles, exactly, where it
  evaluates expressions of variables at run time with the C library (the
  last digit of BESSEL_JN or of 10.0**37 can differ), refuses an INTEGER
  overflow it would otherwise wrap, and folds FINDLOC of a REAL array for
  an INTEGER value wrongly (see compiler-bugs.md). The same folding reaches
  the expressions that use a variable `init_constants` makes a constant, so
  without `--named-constants` it takes only one whose uses fold alike
  (`fold_risky`): no reference that folds (the whole variable, or an
  element at constant subscripts) in an operand of `**`, a divisor, or an
  argument of an intrinsic outside a list that folds exactly (math
  functions do not), where that may be constant (`maybe_const`: it names
  no variable of the unit, no element at a subscript other than a
  literal, no function but intrinsics); other arithmetic is rounded alike
  either way. Not an INTEGER of other than the default kind, nor one
  initialized with HUGE, TINY or a literal near the range. So a table
  read at a variable subscript (`a_vec(rule)`) or with variables
  (`y + r1(9)` in a divisor) becomes a constant.
- A variable of a procedure that keeps a value between calls because it is
  given one (an initializer that does not become a named constant, an
  initialized pointer, DATA written as an initializer) is written with
  SAVE, which it has anyway (F2018 8.5.16), so that the code says so
  (`save_inits`; `dinit_t%save`): each in a declaration of its own, so
  that the attribute reaches no other entity.
- GO TOs that form loops and branches are written as constructs
  (`try_goto_patterns`, as each statement list is written; `--keep-goto`
  turns it off), each only where no branch from elsewhere enters the
  statements it moves into a block:
  - a statement labelled L up to the last GO TO L (or IF (c) GO TO L)
    after it becomes DO ... END DO (with `if (.not. c) exit` at its end),
    or DO WHILE when it starts with IF (c) GO TO the statement after it;
    the other GO TO L in it become CYCLE and GO TO the statement after it
    EXIT, except inside a loop within it, where those would belong to that
    loop;
  - an arithmetic IF or computed GO TO followed by the blocks it branches
    to, each ending with GO TO one statement after them (left out), or
    another GO TO, STOP or RETURN, becomes an IF or SELECT CASE construct:
    the statement after a computed GO TO, where an index out of range goes,
    is CASE DEFAULT; an arithmetic IF of a REAL needs the block of its third
    label last, as ELSE, where a NaN goes; its expression goes into a
    temporary when evaluated twice and not plainly a value (`plain_expr`);
  - IF (c) GO TO L past statements becomes IF (.NOT. c) THEN, with an ELSE
    block when those end with GO TO M past more statements starting at L,
    or GO TO where the statements being written go next
    (`flow_next_label`: the next statement, where a GO TO next goes, or
    after the last of an IF or CASE block the statement after the
    construct);
  - a GO TO where control goes next anyway is left out.

  Before that, the tree itself is changed in three ways (`move_blocks`,
  `copy_tails`, `loop_jumps`; with `--keep-goto` none):
  - a block that only one GO TO leads to and that nothing falls into (the
    statement before it is a GO TO, RETURN or STOP), up to the next RETURN
    or STOP of its list or the end of a subprogram (a RETURN is then
    added), none of its other labels branched to from outside it, is
    moved to that GO TO: IF (c) GO TO L becomes an IF construct of the
    block, GO TO L the block itself. Not into a DO loop whose variable it
    may define. Its comments go with it: `comments_before` writes the
    lines of a moved block (`mv_lo`..`mv_hi`) only while it is written;
  - a block of at most three simple statements (assignments, CALL, WRITE,
    CONTINUE) up to a RETURN or STOP, or the end of a subprogram, is
    written at each GO TO leading to it when all references to its label
    are such GO TOs (`copy_tails`); the same statement nodes are then in
    several lists (`shared`), their comments written with the first copy
    only, and the block is left out of its place unless the statement
    before it falls into it;
  - a GO TO a DO loop's terminal CONTINUE becomes CYCLE, and one to the
    statement after the loop EXIT, of a loop it is in; when other loops are
    between, the loop is named `loop` and its label (`goto_loop`).

- A COMMON block becomes a module, `common_NAME`, when every unit written
  lays it out alike (`plan_commons`, before any unit is written;
  `--keep-common` turns it off; not in a library: written alone, without
  a main program, its users may declare the block, and in the program
  using it, `--library-module`, a block a library unit has stays COMMON,
  `library_lines`, the two runs writing the block alike): the same sequence of objects (or the
  first of them), each INTEGER, REAL, COMPLEX, LOGICAL or CHARACTER of the
  same kind, length and shape, the bounds and lengths constants (named
  constants by their values, `unit_const_int`). The module declares the
  objects by the first unit's names (kinds by their ISO_FORTRAN_ENV
  constants), with the values BLOCK DATA gives them as initializers
  (`block_data_values`, through `find_data_inits`), and each unit's COMMON
  statement becomes `use common_NAME, only: local => name` for the names
  that differ; its declarations of the objects are left out (`cm_of`
  marks the groups of COMMON statements and the declarations' entities).
  A BLOCK DATA unit whose blocks all became modules is left out (a
  comment says where its values went); one with a block that stays COMMON
  keeps all its blocks COMMON and is copied as written. Blank COMMON is
  module `blank_common`; a block a unit continues in another COMMON
  statement is one USE of all its objects there (`block_objects`). A block
  stays COMMON where it is in a unit copied as written or a module, or
  where an object is in
  EQUIVALENCE, in DATA outside BLOCK DATA (or BLOCK DATA's DATA does not
  give whole variables their values), or has an attribute or initial
  value.

- The external procedures become the procedures of one module
  (`plan_proc_module`, after `plan_commons`; `--keep-external` turns it
  off), named after the first file with `_procs` or by `--module-name`.
  It holds each translated external procedure but those that must stay
  external: one a call reaches with arguments only an implicit interface
  allows (the typing pass records every call with its scope, `note_call`,
  and compares the calls of the file's procedures with their dummies
  after all units are typed, `check_file_calls`, `call_mismatch`: the
  number of arguments, type and kind, a scalar for an array other than an
  array element or CHARACTER scalar, an array for a scalar, a procedure
  for a variable or the reverse, a function's result typed otherwise
  where it is called), and a caller that passes its own EXTERNAL dummy of
  unknown kind for a variable that way (gfortran then takes the dummy for
  a subroutine, and rejects a function passed to the caller); one a
  module or a unit copied as written refers to
  (a module comes before the module of procedures, which may use it, and
  copied text keeps its EXTERNAL declarations); one with an interface
  body. The module comes after the file's modules, and the units that
  USE it (`use m, only:` the procedures each refers to, `pm_need`) and
  come before it wait until it is written, each unit's comments taken
  from after the unit before it in the file. A unit's declarations of
  the module's procedures (EXTERNAL, a type, an implicit type) are left
  out (`pm_ref`, through the typing pass's `names_procedure`, which
  knows a variable, dummy or statement function of the name from the
  procedure). A procedure of the module that calls an intrinsic function
  with the name of another of its procedures (NSWC's RCOMP calls GAMMA)
  declares it INTRINSIC, since the module's procedure would hide it.
  A name a unit only gives a type (REAL GAMMA) is still the intrinsic of
  that name (`type_call`), as gfortran has it.
- A library, a file of external procedures meant to be used by other
  programs, is written as a module in two runs. First the file alone, with
  `--keep-unused --module-name NAME`: with `--emit-fortran` a set of files
  needs no main program (`parse_source`'s `library`; `compile_program`
  then compiles no main program, only to report errors), and the module
  of procedures holds them all. Then the programs using it, with
  `--library-module NAME=FILE` and FILE among the sources, so that their
  calls are typed and checked against its procedures: the driver records
  the lines of the joined source that are FILE's (`lib_modules`), its
  units are left out (`lib_of`, `emit_unit`), and each unit calling its
  procedures USEs NAME for them (`lib_need`, written by `pm_uses`), the
  procedures of a unit's own module in each procedure that calls them,
  and their declarations (EXTERNAL, a type) go (`pm_ref`,
  `put_externals`). The other external procedures form the usual module,
  named after the first file that is not a library. Being written by the
  other run, the library's procedures do not count as PURE for their
  callers (`note_callee`). A test directory with a LIBRARY file
  (`tests/multi/library_modules`) checks the two runs.

- The INTENT of a dummy that has none is `intent_for` at `--intents`
  (`intent_level`): `dummy_in`, `dummy_out`, `dummy_inout` at `sure`, and
  at `all` also INOUT for an external procedure's dummy that
  `dummy_maybe_inout` allows: no call of the file passes it, by position,
  a value that cannot be changed (`definable`: not a variable, element,
  section, substring or component, a named constant, a dummy declared
  INTENT(IN), or the variable of a DO loop running there, which the typing
  pass keeps in `active_do` and records with each call, `pcall_busy`);
  `check_file_calls` collects those positions (`fixed_args`). Only when
  the file has a main program (`whole_program`): without one (a library
  written alone) the calls of its users are not seen, and one of them may
  pass a constant where the change does not happen.

- External procedures are declared PURE where they may be (`plan_pure`,
  after `plan_proc_module`; `--no-pure` turns it off; `make_pure`, by
  node, read by `emit_procedure`). Each procedure is checked on its own
  (`unit_may_be_pure`): its dummies' INTENTs, declared or as the typing
  pass infers them (`intent_of`), saved variables (SAVE, initializers, and
  DATA unless `find_data_inits` makes every DATA object a named constant:
  DATA objects are SAVE in their declarations, from the parser), COMMON
  and module variables defined or passed to subroutines (`global`,
  through the typing pass's `outer_variable`), and statements a pure
  procedure cannot have (`body_ok`). Its calls of the file's procedures
  are recorded, those without an explicit interface where made (outside
  the module of procedures or of interfaces) as impure; then, to a fixed
  point, a procedure calling one not pure is not. `--verbose` reports the
  reason for each (`why`). Interface bodies take PURE from the text.

- `--elemental` (`elemental_level`, `plan_elemental`, after `plan_pure`)
  marks ELEMENTAL (`make_elemental`) the external procedures of the
  module of procedures that may be: `shape_why` checks the procedure
  (scalar dummies and result, not POINTER or ALLOCATABLE, no dummy
  procedure or alternate return, no dummy in a declaration's kind, length
  or bounds), then `refs_in` walks every kept unit: a candidate the unit
  names (`file_procedure`) other than in a reference with scalar
  arguments (an actual argument, a pointer target), a reference with an
  array argument (which would become elemental), one from itself
  (recursion), or any mention in a unit copied as written rules it out.
  Level 1 takes only procedures also PURE (`make_pure`, or PURE in the
  source), written PURE ELEMENTAL; level 2 writes the others IMPURE
  ELEMENTAL.

- IMPLICIT NONE is written as `implicit none (type, external)`
  (`inone`, `inone_external`, `--implicit-none`), also in a top-level unit
  sfort gave no implicit typing without the statement
  (`implicit_none_unstated`). Each unit then declares EXTERNAL the
  procedures it calls (CALL, or a function reference typing resolved to a
  procedure) that have no interface there (`put_externals`, after
  `put_proc_dummies`): the typing pass's `implicit_proc` excludes internal
  and module procedures, statement functions, generics, and names a
  module the unit or a host USEs declares (its symbols, or the text of a
  module copied as written, `module_names`); the backend excludes the
  procedures of the module of procedures (`in_pmod`), dummies with an
  abstract interface, and names the unit declares EXTERNAL itself
  (including the implicit declarations, `ext_written`). A procedure that
  references a dummy function gets plain IMPLICIT NONE
  (`calls_dummy_fn`), for gfortran's sake (docs/compiler-bugs.md).

- A dummy procedure of a procedure of the module may be declared
  `procedure(name) ::` with an abstract interface (`plan_proc_ifaces`,
  after `plan_proc_module`, before `plan_pure`; `--procedure-interfaces`,
  `proc_iface_level`). The typing pass records what each call of the
  file's procedures passes for a dummy procedure (`note_proc_args`,
  `pe_*`): a procedure of the file, a dummy procedure of the caller (a
  link: whatever reaches that one reaches this), or something else. A
  dummy that only procedures of the module reach, all with the same
  characteristics (`iface_key`: function or subroutine, the result's type,
  each dummy's type, kind, rank, INTENT as written, and kind of shape,
  explicit or assumed-size, which gfortran compares), and whose calls fit
  them (`calls_fit`: types, ranks, variables for arguments not
  INTENT(IN); F77 passes REAL arrays where COMPLEX ones are declared),
  gets the interface; one that something else, or nothing, reaches (an
  entry point's, reached by the library's users) keeps EXTERNAL, as does
  one a dummy without passes its own to. Dummies with the same key share
  an interface, named for the types (`dp_fn_dp`, `sub_int_realv`;
  `sub_17args` when long), made after the procedures are written from the
  text written for the first procedure passed (`add_interface`, renamed;
  PURE only if all those are) and put in the module before CONTAINS
  (`absi_at`), or in the module of interfaces, whose bodies IMPORT it and
  whose procedures USE it. At `all`, a dummy no call reaches gets one
  assumed from its calls (`assumed_iface`): PURE, the types and ranks of
  the actual arguments (an array assumed-size), a function's arguments
  INTENT(IN), a subroutine's IN where a call passes a constant or
  expression, OUT where every call passes a local variable that no
  statement before mentions, else INOUT; nothing where the calls disagree
  or the dummy is passed on. A call of such a dummy counts for PURE as a
  call of the procedures passed for it (`note_iface`), and an argument it
  passes to an INTENT(IN) argument is not changed by it (`keeps_arg`,
  `iface_arg_in`), so a dummy only passed there is INTENT(IN). At
  `functions` (level 3, for a library), only a dummy called as a function
  gets one, not PURE, its arguments INTENT(IN): INTENT is a characteristic
  the procedure passed must match, but purity is not (a PURE procedure may
  be passed where the interface is not PURE), so users may pass any
  function whose arguments are INTENT(IN); a dummy subroutine keeps
  EXTERNAL, since the INTENTs assumed for it (INOUT for a variable used
  before the call) rarely match those users write; so does a dummy
  function passed an array, since the shape of an interface's dummy must
  be the shape of the procedure's (x(2) is not x(*)), which a library
  cannot know. A call through such an interface keeps its caller from
  being PURE (`impure_iface`).

- What is never referenced is left out (`prune_units`, before the
  plans above): external procedures, modules and module procedures that
  nothing kept names, starting from the main program, and, in a kept
  module that is translated, the entities of its declarations and its
  derived types that nothing kept names (`ent`, `ekept`). A kept entity
  adds the names in it (its initializer and shape, its declaration's type,
  kind and length), so a named constant used only in a kept bound stays;
  the other statements of the specification part (COMMON, EQUIVALENCE,
  NAMELIST, DATA, attribute statements) are walked whole, so what they name
  stays, as does a BIND(C) declaration. Entities left out are taken out of
  the tree (`drop_kid`), with a declaration left empty, and out of the
  module's PUBLIC and PRIVATE lists (`pruned_ents`, by module). One comment
  after the header counts them all (`omit_count`, `with_omitted`); the
  report (`--verbose`) names each. Then the local variables and named
  constants of the kept translated units (main program, procedures,
  internal procedures, and their BLOCK constructs) that nothing in the
  scope names are left out the same way (`prune_locals`,
  with `unused_locals` of `sf_unused`, which `-Wunused` uses too), again
  after each removal; and variables named only by DATA, with the DATA
  sets that name nothing else (`data_only_locals`); not one of derived
  type when the program has a FINAL procedure, whose finalization would go
  with it.

- With `--interfaces` (`use_interfaces`) the same plan gives a module of
  interface bodies instead, `<file>_interfaces`: the procedures are
  written in place as external procedures, each USEing the module for the
  others it calls (no INTRINSIC is needed, as nothing is host
  associated), and the module goes where the module of procedures would
  (`iface_at`), put in once every unit is written. Each interface body is
  made from the text written for its procedure (`add_interface`): the
  first statement, USE statements but of the module itself, IMPLICIT
  NONE, the declarations' entities that are dummies or the result, the
  named constants those use (by name, repeatedly), EXTERNAL for each
  dummy procedure (`dummy_procedure`) not declared so, and the END. A
  procedure whose dummy's declaration uses a variable of its own (a bound
  in COMMON, `locals_in_dummies`) gets no interface; that is known before
  any unit is written, as the units' USE lists depend on it.

- A dummy argument without INTENT is declared INTENT(IN) where the typing
  pass finds nothing may change it (`dummy_in`, `may_change`): no
  assignment, READ, internal WRITE, DO, ALLOCATE or ASSOCIATE selector
  names it, nor an internal procedure, and every procedure it is passed
  to keeps it: an intrinsic or statement function, or an external
  procedure of the program whose dummy is INTENT(IN), VALUE or (followed,
  results kept by procedure and dummy) itself unchanged; a cycle of calls
  counts as a change. Not procedure, POINTER, TARGET or VALUE dummies,
  nor those in a NAMELIST. A dummy of intrinsic type (not ALLOCATABLE,
  POINTER, TARGET, OPTIONAL or VALUE, for which INTENT(OUT) does more) is
  declared INTENT(OUT) when a statement of the body itself gives it a
  value whole without using it (`covers`), and no statement before that
  mentions it or contains a RETURN, GO TO or arithmetic IF. Such a
  statement assigns it, or a section of all of it; or is a DO loop over
  one of its extents (from 1 to the upper bound as declared, step 1)
  whose body, mentioning it nowhere else, assigns an element subscripted
  by the variables of the enclosing loops, one to a dimension, or is such
  a loop (`covers_loop`); or is an IF construct with ELSE each of whose
  blocks does so before anything else uses it, or stops, where in a block
  for `n == 1` the element x(1) is all of x(n) (`covers_block`). An
  element or section counts only for an explicit-shape array whose lower
  bounds are 1 and upper bounds are literals, the procedure's constants
  or dummies it does not change (`full_shape`), so that the extents are
  those of entry. Nothing in the
  specification part may use it (a bound, a statement function), and the
  procedure has no internal procedures (`dummy_out`). Another that every
  call changes is declared INTENT(INOUT): a statement of the body itself
  assigns it or a part of it, or makes it a DO variable, with no RETURN,
  GO TO or arithmetic IF before (`dummy_inout`; not POINTER). One changed
  only sometimes keeps no INTENT: its callers may pass a constant where
  the change does not happen, which INTENT(INOUT) forbids. The compiler's
  `changes_dummy` makes the same decision for passing an argument in only,
  on the tree it compiles.

  Labels are scoped by unit: each reference (`find_used_labels`, which
  ignores the tree the bytecode compiler took) records its unit, found
  through `up`, the node each node is a kid of; a label is written while a
  reference of its unit remains that the restructuring did not replace.

`run_tests.py` checks the translation of a program test that ends with
`! EMIT-CONTAINS: text` or `! EMIT-LACKS: text` lines: some line of the
`--emit-fortran` output, its indentation removed, must (or must not)
contain the text.

The emitter makes no semantic decisions, so that a C or
LLVM emitter, fed by a lowering pass from the same typed tree, can replace
it. `--verbose` lists the translated and copied units with the reasons;
`--dump-types` lists each expression's type. `run_tests.py --backend fortran`
builds every program test this way and compares its output with the
gfortran-built original.

## The REPL

The compiler stops the process at the first error and keeps global tables, so
the REPL (`sf_repl`) runs each step in a child process: `sfort --repl-step
program state-in state-out line mode`. The child compiles the generated
program; the main program's statements before `line` are compiled but jumped
over (one JMP at the first of them, patched to the first new one). Before
the program runs, the VM restores the kept values from state-in: the compiler
lists the persistent storage (variables of the main program, modules and
procedures, by qualified name; heap arrays and object counts), and values are
matched by name, so declarations added later, which move every slot, do not
matter. At the end (or at STOP, through an exit hook; not after an error), the
VM writes state-out in full under a temporary name and then renames it, so
the REPL takes a step as done exactly when the new state exists. Bare
expressions run as a final `print *` that is not kept, with list-directed
records losing their leading blank. Error positions in the generated program
are mapped back to the numbers of `.list`. A declaration of a name already declared replaces the earlier one in the
buffer (removing the name from the line that declared it, or the line); a
type definition, procedure or module entered again replaces the block of that
name. Only the buffer changes: kept values are matched by name as always.
Background compilation (`.compile on`): at each prompt, if the buffer's
program (hashed) has no build, the REPL writes it and a small script (a
batch file on Windows) that runs `sfort --compile` with
SFORT_FC_FLAGS=-O2 -fcheck=bounds and then leaves a marker file, `.ok` or
`.fail`; the script starts in the background (`start /b`, or `&`) with its
standard input taken from the null device, since it would otherwise read
the REPL's input. One build runs at a time: while one runs, the next
prompt or `.run` starts the newest buffer's once it ends. `.run` and
`.time` wait (sleeping through `sf_sleep_ms` in `sf_dl.c`) for the marker
of the current buffer and run the executable when the build succeeded and
the values kept are those of the buffer (`needs_run` false). The
procedures of the buffer are also probed as a native module: a variant of
the program puts them, after the USE lines and IMPLICIT NONE (so that a use
of a program variable is an error to gfortran, not a new variable), in
`module repl_native` marked `!$sfort native`, which the program uses,
together with the declarations of the program with the PARAMETER attribute
and its TYPE ... END TYPE definitions (`moved_spec`; moved, not copied, so
the program has them through USE, and part of the key); a
background `sfort --native-probe` compiles it with `native_probe` set
(an interface native calls do not take, SAVE variables in a procedure, or
variables in any module are errors) and builds the library into the cache.
Its marker is keyed by the hash of the modules, USE lines and procedures,
so changing statements does not rebuild it. Once it is there, every step
and query compiles the variant, whose library the child finds in the
cache. SFORT_NATIVE_FLAGS is set in the REPL's environment (with bounds
checking) unless given, since the flags are part of the libraries' names.
For `.time`, the child reads the
clock before compiling, before running and at the end (in the exit hook, so
STOP is timed too) and writes the two times to a file for the REPL; later runs
of `.time n` discard their standard output.

## STOP and exit status

| Statement | Standard error | Exit status |
|---|---|---|
| `stop` | nothing | 0 |
| `stop n` | `STOP n` | n |
| `stop 'msg'` | `STOP msg` | 0 |
| `error stop` | `ERROR STOP` | 1 |
| `error stop n` | `ERROR STOP n` | n |
| `error stop 'msg'` | `ERROR STOP msg` | 1 |

These match gfortran, except that sfort does not print gfortran's backtrace
after ERROR STOP. sfort's own errors exit with 1 (source) or 2 (runtime).
