# sfort roadmap

Each milestone adds language features in general form: one mechanism per
feature, not one code path per usage pattern. Each must keep the whole test
suite passing.

## Milestone 1: scalars in a main program (done)

- Full free-form lexer and expression parser.
- Typed storage banks, register bytecode, VM.
- INTEGER(4/8), REAL(4/8), LOGICAL scalars; PARAMETER constants and
  initializers; implicit typing.
- IF constructs, counted DO, DO WHILE, bare DO, named constructs, EXIT, CYCLE,
  STOP, ERROR STOP.
- `print *` and `write (*,*)` matching gfortran byte for byte.
- Elemental and inquiry intrinsics for scalars.
- Test harness with gfortran as the oracle; CI on Linux, Windows and macOS.

## Milestone 2: arrays (mostly done)

Done:

- One mechanism for every rank up to 15: contiguous storage, linear element
  index, scalarized element loops.
- Explicit-shape and allocatable arrays, sections and vector subscripts,
  whole-array expressions and assignment, reallocation on assignment, array
  constructors and implied-DO, PARAMETER and initialized arrays.
- Array intrinsics: `size`, `shape`, `lbound`, `ubound`, `sum`, `product`,
  `maxval`, `minval`, `count`, `any`, `all`, `maxloc`, `minloc`,
  `dot_product`, `matmul`, `transpose`, `reshape`.

To do:

- FORALL and nested WHERE.
- Array SHIFT for `cshift` and `eoshift`; `dim` for `maxloc`, `minloc` and
  `findloc` on higher ranks; `pad` and `order` for `reshape`; `kind`
  arguments.
- Vector loops for INTEGER arithmetic (with its overflow checks), masked
  reductions, WHERE and sections without a copy.

## Milestone 3: procedures (started)

Done:

- Modules with PARAMETER constants and PURE or ELEMENTAL functions;
  USE with ONLY and renaming; ISO_FORTRAN_ENV.
- INTENT(IN) scalar and assumed-shape array arguments, keyword arguments,
  scalar and array results, automatic and allocatable locals.
- Subroutines, pure or impure, with INTENT(OUT) and INTENT(INOUT) arguments.
- PUBLIC and PRIVATE statements and attributes in modules.
- Impure functions and subroutines (IMPURE ELEMENTAL too); OPTIONAL arguments and PRESENT.
- Module variables, PROTECTED, and SAVE locals.
- RECURSIVE procedures, with frames saved and restored on recursive calls.

To do:

- ELEMENTAL subroutines with array arguments of rank above 1.
- SAVE locals in recursive procedures; intrinsic procedures as actual
  arguments; FORMAT statements.
- A traceback of calls in runtime error messages.

## Milestone 4: characters (done)

- CHARACTER scalars and arrays with fixed, assumed, deferred and automatic
  length; substrings; concatenation and comparisons; the string intrinsics;
  CHARACTER arguments and results; internal WRITE; run-time formats.

Still to do: internal READ, substrings of array sections (`a(:)(1:3)`),
CHARACTER kinds other than 1, `maxval` and `minval` of CHARACTER arrays.

## Milestone 5: formatted I/O (started)

Done:

- Formatted output to standard output with the format as a string: all data
  and control edit descriptors, groups and reversion, matching gfortran.

- READ from standard input and internal READ, list-directed and formatted,
  with IOSTAT=. Formats in CHARACTER variables; internal WRITE.
- Formatted sequential files: OPEN (with NEWUNIT=), CLOSE, READ and WRITE
  on units, INQUIRE, REWIND, BACKSPACE, ENDFILE, FLUSH, IOSTAT= and IOMSG=,
  `advance='no'` output, I/O on another unit from a function in an output list.
- Non-advancing input with SIZE= and end-of-record; IOMSG= on READ and WRITE
  with gfortran's messages.

To do:

- Unformatted, direct and stream access files.

## Done outside the milestones

- FORMAT statements, referred to by label from PRINT, WRITE and READ.
- The C preprocessor (#if, #define, #include, ...; -cpp, -D, -U, -I), as
  gfortran's cpp runs it.
- `--dep`: the files of the modules a program uses, found in its directory
  and the -I directories and ordered.
- `--fpm`, `--test`, `--example`: programs of fpm packages, from fpm.toml.
- STOP and ERROR STOP with QUIET= (F2018).
- LOGICAL kinds 1, 2 and 8 (and C_BOOL).
- REPL background compilation: `.run` and `.time` use a gfortran build of
  the buffer made while the next line is typed, and the procedures entered
  run as native code in every line once built, with the session's
  PARAMETER constants and derived types.
- ISO_C_BINDING kinds, characters and C_SIZEOF; BIND(C) accepted; C_PTR
  and C_FUNPTR pointing into sfort's own storage (C_LOC, C_F_POINTER,
  C_ASSOCIATED, C_FUNLOC, C_F_PROCPOINTER) for objects of intrinsic type.
  Next: C_LOC of derived-type objects, C_F_POINTER to pointers of derived
  type; later, calling C functions through generated wrappers, as native
  modules are built.
- FORTRAN 77 forms: IMPLICIT statements, sized types (REAL*8, ...),
  statement functions, fixed source form. Next: COMMON and BLOCK DATA,
  then EQUIVALENCE, ENTRY, ASSIGN, Hollerith constants; --dep finding the
  files of external procedures.
- Modules compiled by gfortran, through their .mod files (stdlib in the
  REPL). Next: CHARACTER arguments and results, ALLOCATABLE results and
  arguments, derived types, module variables (see the stdlib survey: 45%,
  then 75%, 79%, 99% of its procedures).
- `-std=` conformance checks (stage 1: statements, attributes, intrinsics,
  formats, constructors). Next: ISO_FORTRAN_ENV names by standard,
  internal procedures as actual arguments, finer rules, obsolescent
  features (statement functions, fixed form, computed GO TO).
- The backend writes old code in modern form: implicitly typed names
  declared under IMPLICIT NONE, arithmetic IF as an IF construct.
- INCLUDE lines; construct names on IF, and EXIT from IF, SELECT CASE and
  SELECT TYPE constructs.
- ALLOCATABLE array components of derived type, also in arrays of
  structures (each element with its own array), two levels deep.
- FORALL; unformatted I/O on stream and sequential files; OPTIONAL
  ALLOCATABLE and derived-type arguments, and OPTIONAL arguments of
  ELEMENTAL procedures; substrings of constants.
- Derived-type PARAMETERs and initialized derived-type variables (scalars);
  PRIVATE components; functions with INTENT(OUT) and INTENT(INOUT)
  arguments.
- Intrinsics: the bit intrinsics (with MVBITS), the floating-point model,
  DIM, DPROD, MAXEXPONENT and MINEXPONENT, the specific names of FORTRAN 77,
  RANDOM_SEED with SIZE=, PUT= and GET=, DATE_AND_TIME; and from Fortran
  2008, the inverse hyperbolic, error, gamma and Bessel functions and HYPOT.

- A feature checklist, [feature-status.md](feature-status.md), with the rows
  of rfortran's so the two can be compared, and a test behind every mark: an
  `unsupported_*` error test for each form sfort rejects. Intrinsic
  procedures sfort lacks, and several other unsupported forms, are now
  reported as not supported rather than as unknown names or syntax errors.

- Programs of several source files, given in compilation order, on the
  command line or in a list (`@files.txt`); messages name the file and line.

- Speed: vector loops for REAL array expressions and reductions, packed
  instructions in the dispatch loop, arithmetic results written directly into
  the assigned variable, and an unchecked DO increment while trips remain.

- COMPLEX of kinds 4 and 8: arithmetic, intrinsics, arrays and I/O.

- Internal procedures of the main program and of module procedures, with
  host association; TYPE(t) and CHARACTER function prefixes.

- Type extension and polymorphism: EXTENDS, CLASS dummies and variables,
  dynamic dispatch, SELECT TYPE, ABSTRACT types and DEFERRED bindings,
  GENERIC bindings (including operators and assignment), copies of
  polymorphic objects, ALLOCATABLE scalar components of derived type and
  CLASS, CLASS(*) with intrinsic type guards, arrays of polymorphic objects
  (rank 1), ALLOCATABLE scalars of derived type, and FINAL subroutines.

- Pointers: to scalars, arrays (and contiguous sections) and derived types
  (linked lists and trees), pointer components and dummies.

- Generic interfaces, defined operators and defined assignment.

- BLOCK and ASSOCIATE constructs; array constructors of structures; I/O of
  whole arrays of structures.

- Statement labels: labeled DO, GO TO (also computed), arithmetic IF, END=,
  ERR= and EOR=.

- External procedures and interface blocks; explicit-shape and assumed-size
  dummy arrays with sequence association; arguments without INTENT.

- Attribute statements (DIMENSION, ALLOCATABLE, PARAMETER, SAVE, INTENT,
  OPTIONAL, TARGET, INTRINSIC) and DATA statements.

- ALLOCATABLE dummy arguments and MOVE_ALLOC; ALLOCATABLE and deferred-length
  CHARACTER components; type-bound procedures with CLASS(t) dummies.

- IMPLICIT NONE by default, with `--implicit-typing` to allow implicit typing;
  IMPLICIT NONE (TYPE, EXTERNAL).

- The VALUE attribute for scalar and array dummy arguments.

- NORM2 and STORAGE_SIZE.

- BOZ literal constants in DATA, in INT, REAL, DBLE and CMPLX, and in the
  bit intrinsics (F90, F2003 and F2008).

- Derived types without components.

- VOLATILE and CONTIGUOUS attributes; IS_CONTIGUOUS.

- ENUM, BIND(C) enumerators.

- Fortran 2023 enumeration types (no reference compiler supports them yet;
  outputs were checked with rfortran).

- DO CONCURRENT with LOCAL, LOCAL_INIT, SHARED, DEFAULT (NONE) and REDUCE;
  a type in FORALL and DO CONCURRENT headers.

- ALLOCATABLE scalars of intrinsic type (variables, dummies, results);
  typed ALLOCATE with intrinsic types; MOLD= and ERRMSG=; MOVE_ALLOC with
  STAT= and ERRMSG=; ALLOCATABLE scalar components of intrinsic type, also
  in arrays of structures. Next: MOLD= for derived types.

- IEEE_ARITHMETIC: values, classes, inquiries and the functions of REAL
  arguments (F2003 and F2018). Still to come: IEEE_GET/SET_ROUNDING_MODE and
  the underflow mode (the VM's own arithmetic must keep rounding to nearest),
  then IEEE_EXCEPTIONS (flags and halting, kept apart from the flags the VM
  raises itself, and gfortran's note on signalling exceptions at STOP).

- SELECT CASE on INTEGER, CHARACTER and LOGICAL expressions.

- Derived types with scalar, constant-shape array and nested components,
  default values, constructors, structure arguments and results.

- Toward a 28,000-line application of 20 files (an options-trading program),
  each blocker fixed in turn: FORALL; unformatted I/O; ALLOCATABLE
  components in arrays of structures; ELEMENTAL procedures of derived type
  on arrays, sections and components of structures; derived array results;
  MERGE and PACK of structures; parenthesized arguments as copies; SAVE in
  recursive procedures; procedures on call cycles made RECURSIVE; INQUIRE
  specifiers, ERR= and RECL=; the command-line intrinsics and
  EXECUTE_COMMAND_LINE; I/O of sections of arrays of structures; arrays of
  pointers to derived types. It now compiles, and runs as the
  gfortran-compiled program does as far as it can without its input data.

## REPL (started)

- Done: the buffer and its commands, steps run in a child process, values kept
  between steps by name (scalars, arrays, derived types, CLASS objects, SAVE
  variables, the random number generator), bare expressions, procedures and
  modules in the buffer, `.vars`, `.shapes`, `.sizes`, `.time` (the buffer,
  n runs of it, or one statement), redeclaration replacing an earlier
  declaration, type, procedure or module.
- To do: open files and pointer associations kept between steps, READ from
  the terminal at the prompt, `let`/`const` conveniences as in ofort,
  running and timing the buffer with other compilers (as ofort's `.timec`).

## Native code (started)

- Done: native modules (`!$sfort native`) compiled by gfortran into a cached
  library, called through generated wrappers; numeric and LOGICAL scalar and
  array arguments of any kind and rank, OPTIONAL arguments, scalar and
  explicit-shape array results.
- Next: CHARACTER arguments; ALLOCATABLE array arguments and results;
  derived-type arguments and results; procedure arguments (callbacks into
  interpreted code); native modules in the REPL.
- Then: calling compiled libraries such as stdlib and scifort, by parsing
  their public interfaces from source and generating wrappers for the
  procedures whose arguments can be passed.

## Done recently

- Submodules (F2008), merged into their modules by the parser.
- TRANSFER (not of derived types yet).
- Conditional expressions and arguments (F2023).
- F2023 BOZ constants in assignments, initializers and typed constructors;
  TYPEOF and CLASSOF; the RANK clause; array bounds as arrays; multiple
  subscripts (@); SIMPLE procedures; AT, LZ, LZS and LZP edit descriptors.
  Still to do: array bounds from dummy arrays and in pointer remapping,
  TYPEOF of a data-ref, and the backend's writing of array bounds, LZ,
  LEADING_ZERO=, and AT mixed with A for array items (gfortran lacks them).
- Connection modes DECIMAL=, SIGN=, ROUND=, DELIM=, PAD=, BLANK= and
  LEADING_ZERO= in OPEN, READ, WRITE and INQUIRE.
- Coarrays on one image (as gfortran -fcoarray=single). Still to do: several
  images, teams, FAIL IMAGE. (LOCK/UNLOCK and events are done.)
- NAMELIST input and output (not yet arrays of derived type or internal-file
  output).
- IANY, IALL, IPARITY and PARITY.
- Derived types: array component defaults, initialized arrays and PARAMETER
  tables of structures, MOLD= of a structure, typed constructors [t :: ...],
  bounds of components of elements; pointer bounds and remapping; polymorphic
  MOLD=; constructors of structures in inquiries. Still to do: CLASS arrays
  of rank above 1, bounds for pointers to derived types.
  (Array components of pointer-allocated objects, once of size 0, are fixed.)
- DIM= for MAXLOC, MINLOC and FINDLOC on any rank; RESHAPE's PAD= and
  ORDER=; array SHIFT and BOUNDARY for CSHIFT and EOSHIFT; nested WHERE; the
  three-argument BESSEL_JN and BESSEL_YN; OUT_OF_RANGE.
- The F2023 intrinsics SIND ... ATAN2PI, SELECTED_LOGICAL_KIND, SPLIT,
  TOKENIZE and IEEE_MAX ... IEEE_MIN_MAG. (The Fortran backend supplies
  TOKENIZE, which gfortran lacks, in a generated module; not yet IEEE_MAX,
  since it copies units that use IEEE_ARITHMETIC as written.)
- Assumed-rank dummies and SELECT RANK (F2018); not yet ALLOCATABLE or
  POINTER assumed-rank dummies, or ones of derived type.

## Compiler backends (started)

- Done: a Fortran backend (`--emit-fortran`, `--compile`). A typing pass
  annotates the parsed tree and decides which units can be translated; the
  others are copied as written, so every program compiles. All program tests
  give gfortran's output this way, with most units translated
  (`run_tests.py --backend fortran` lists the reasons for the rest).
- Done: features gfortran lacks translated into ones it has: enumeration
  types, VALUE arrays, constructors given unallocated ALLOCATABLE variables.
- Next: type-bound procedures and CLASS, interface bodies, ASSOCIATE and
  SELECT TYPE, implicit typing; more features gfortran lacks (F2023
  conditional expressions once sfort has them); sfort's run-time checks as
  optional instrumentation.
- Then: a lowering pass to a low-level IR, a runtime with BIND(C) entry
  points, and a C emitter (see docs/backend-options.md).

## Pointers to derived-type components (done for fhash)

Wanted: `p => x%c`, `p => x` and `p => a(i)` for a scalar `type(t),
pointer :: p` whose target is not an object allocated through a pointer: a
component of derived type, a variable, an array element, a dummy. fhash
needs it (`data => node%value` in `fhash_sll.f90`, `node` an
`intent(in), target` dummy whose actual is an element of an ALLOCATABLE
array component or an object of a heap). Today such a pointer is a handle,
the object's row in t's heap, which can name only a whole object of that
heap, and the targets above are errors ("only to objects allocated through
pointers").

Done so far (2026-12-13 to 2026-12-15):

- A heap's growth moves every descriptor that points into its old storage,
  including those saved for recursive calls (`heap_grow` in `sf_vm.f90`;
  DESIGN.md, Pointers), so pointers into objects of a heap stay valid.
- Scalar TARGET dummies of intrinsic type, and the scalar components of
  intrinsic type of a scalar TARGET dummy of derived type, are pointers to
  the actual's storage (`procs%dtarget`, `syms%target_dummy`,
  `target_actual` and `pass_target` in `sf_compiler_references.f90`,
  `target_leaf` in `expand_dummies`).
- Steps 1 and 2 below (2026-12-15), for TARGET structure dummies: their
  CLASS(*) components and POINTER and ALLOCATABLE scalar components of
  derived type are pointers to the actual's, whose element ALLOCATED,
  ASSOCIATED, SELECT TYPE, ALLOCATE, DEALLOCATE, assignment and pointer
  chains use (`rank_of`, `gen_expr`, `dt_handle`, `assign_polymorphic`).

The plan, in order:

1. **(Done for TARGET structure dummies.) CLASS(*) values, handles and
   owned components reached through a scalar pointer.** A component that is a CLASS(*) value (`is_any`), a
   handle of a POINTER component (`ptr_dt`) or an owned ALLOCATABLE scalar
   (`owned`, `is_class`) is compiled from a scalar slot in many places.
   Made a scalar pointer (as `target_leaf` would make the components of a
   TARGET structure if it allowed them), every use failed: ALLOCATED,
   SELECT TYPE, assignment, ASSOCIATED, `it%next%n`, ALLOCATE, DEALLOCATE
   ("the array ... cannot be used here", "only a variable of derived type
   has components"). Those places must accept the pointer's element (the
   N_CALL with ival -1 that dereferences a scalar pointer). Steps 2 and 3
   both need this, since fhash's container type has CLASS(*) components.
2. **(Done.) The other components of TARGET structure dummies:** allow CLASS(*),
   handle and owned components in `target_leaf`, once step 1 is done; so
   `data => node%value` points into the caller's object, not into the
   callee's copy, which is gone after the call.
3. **(Done otherwise, 2026-12-15: views in the VM, which keep every
   pointer a handle; see DESIGN.md, Pointers. The plan was:) View
   pointers.** A scalar pointer to a type t becomes, besides its
   handle, one hidden scalar pointer per leaf of t (`p%c`), each pointing
   at the same leaf of the target, as arrays of pointers to derived types
   already are. The handle is the row when the target is an object of t's
   heap, -1 otherwise, 0 when null. `p%c` is then an ordinary scalar
   pointer access.
   - Which pointers: decided per type, by a scan of the whole program
     before compiling. t is a view type when some `=>` gives a pointer of
     type t a target that is not an object of t's heap (today an error, so
     programs that compile now are unchanged). Every scalar `type(t),
     pointer` variable, dummy and function result of a view type is a
     view, so callers and callees agree; POINTER components stay handles,
     and other types keep plain handles (linked lists keep their speed).
   - Operations: `=>` points each leaf's pointer at the target's leaf and
     sets the handle; ALLOCATE takes a row and points the leaves at it;
     DEALLOCATE frees the row (an error when the handle is -1); NULLIFY and
     ASSOCIATED(p) use the handle; ASSOCIATED(p, x) compares where the
     leaves point; pointer dummies and results pass the leaves and the
     handle; storing a view into a POINTER component stores the handle,
     and is a run-time error when it is -1.
   - Not in a first version: types with ALLOCATABLE or POINTER array
     components, CLASS pointers (which stay handles, for the dynamic
     type), types defined in the REPL. Since 2026-12-15 pointers to
     structures of types with array components are handles instead: a
     TARGET dummy of such a type that some `=>` targets is passed as its
     object's handle, and the variables given to it (TARGET or not) and
     TARGET locals of such types are held in the heap. Still an error when
     reached: a pointer to such a structure that is a component, a SAVE
     local or a local of a RECURSIVE procedure.
   - Risks: one operation per leaf for each `=>` to a view type; values
     copied into heap rows for CLASS dummies.
4. **CLASS(*) pointers to variables that are not CLASS(*), and to CLASS(*)
   dummies** (fhash's `pointer=.true.` mode, `fhash_container_scalar` in
   `fhash_data_container.f90`). Done (2026-12-14) for objects of derived
   type in a heap, TARGET scalars of a module or the main program among
   them (held in a heap when some `=>` targets their name, which also lets
   TYPE and CLASS pointers point to them). TARGET locals of procedures
   are targets since 2026-12-15, as views. Done (2026-12-15) for TARGET
   CLASS(*) dummies: given a variable of intrinsic type, the dummy is a
   view of it (any_view), so pointers to the dummy point to the variable.
   Still not: `p => x` for a CLASS(*) pointer p and a variable x of
   intrinsic type outside a call, and a pointer to a TARGET CLASS(*) dummy
   given an expression (a copy, undefined after the call, as the standard
   says).
5. **fhash:** run it, and record the result in
   [tested-codes.md](tested-codes.md).

fhash after step 3 (2026-12-15): `data => node%value` works. Every
program now stops at its iterator (`fhash_tbl_iter.f90`, which only
`4-iter-demo` uses): pointers to `fhash_tbl_t`, which has no heap since
its ALLOCATABLE array component `buckets` is of a type with a CLASS
component. On a scratch copy without the iterator the other programs stop
at the same thing, binding calls on a table passed to a CLASS dummy. So
the next step for fhash is heaps (and so pointers and CLASS objects) for
types with ALLOCATABLE array components of types with CLASS or POINTER
components.

fhash after those heaps (2026-12-15, with `-fwrapv`, which its FNV hash
needs): `0-simple-demo`, `1-methods-demo`, `2-derived-type-demo` and
`3-custom-key-demo` match gfortran (`5-benchmark` takes longer than the
comparison allows). `4-iter-demo` stops at its iterator's pointer to the
table: a view of a type with an ALLOCATABLE array component (step 3's
exclusion). The test program passes its `fhash_fnv` and `fhash_key`
suites and stops in `container-scalar-ptr`: a CLASS(*) pointer to a
TARGET CLASS(*) dummy whose actual is an INTEGER variable (step 4).

fhash after steps 3 and 4 for these cases (2026-12-15): every program
matches gfortran with `-fwrapv`, the test program's suites included,
except `5-benchmark`, which takes longer than the comparison allows under
gfortran too.

## Later

- Derived types: allocatable components in arrays of structures, CLASS
  arrays of rank above 1 (and their assignment and SELECT TYPE), CLASS(*)
  arrays and function results, FINAL subroutines of rank 1 for CLASS
  arrays; parameterized types with deferred parameters (`:` with ALLOCATE,
  which needs heap objects whose leaves differ in size), type-bound
  procedures and extension (constant parameters, constructors, assumed `*`
  dummies and run-time values for local variables are done).
- Pointers: arrays of pointers to derived types with ALLOCATABLE or POINTER
  components, ASSOCIATED with a section as the target, non-contiguous
  section targets, bounds remapping, pointer results (and procedure pointer
  results).
- Compile time: a 28,000-line program takes about 40 seconds to check;
  find and remove what grows faster than linearly. Worse on Calc
  (https://github.com/Beliavsky/Calc, see docs/tested-codes.md):
  `sfort --check` of its interpreter (`xinterpret`, 32,000 lines, 13,900 in
  `interpret.f90`) takes 145 seconds, against 42 for gfortran to build it;
  its `tests` program (without `interpret.f90`) checks in 6 seconds.
- FORMAT statements (deferred: a format string does the same job, and the
  compile-time error already suggests one).
- A code generator from the same bytecode or IR, making sfort a compiler.
- DO CONCURRENT for speed: in the VM, send bodies that are element-wise
  REAL arithmetic over the index to the vector loops (the iterations'
  independence makes running them a block at a time valid); in a backend,
  keep the construct and its localities, to emit `do concurrent` or an
  OpenMP loop. Optionally, a run-time check that iterations do not depend
  on each other.

## Test corpus

Alongside sfort's own tests, track the pass percentage over a fixed external
corpus: ffort's test programs and ofort's cases, with expected output
regenerated by gfortran. Record the reason each program is rejected, so the
most common missing feature is visible.
