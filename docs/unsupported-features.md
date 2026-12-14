# Unsupported features

Generated from [feature-status.md](feature-status.md) by `python tools/feature_status.py`;
do not edit. These are the rows marked ❌ (not supported) or 🟡 (partly
supported); the notes say what is missing.


## Source form and declarations

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| Standard conformance checks (`-std=f90` ... `f2023`, `legacy`) | N/A | 🟡 | Features of later standards, extensions and deleted features are errors, obsolescent ones warnings; statements, constructs, attributes, intrinsic procedures and modules, I/O specifiers, constant formats, constructors, ALLOCATABLE dummies and components, line length. Not every rule yet; `tools/std_compare.py` checks against gfortran |
| Fixed source form (`.f`, `.for`, `.ftn`, `.f77`, `.fpp`) | F77 or earlier | 🟡 | By suffix, or `-ffixed-form` / `-ffree-form`; `-ffixed-line-length-n` (72 by default, `none`). Comment lines (C, c, *, D, !), labels, continuation lines (splitting tokens and strings), tab-format lines, text past the line length ignored, INCLUDE files in the form of their includer, `.F` preprocessed first. Units of fixed-form files have implicit typing by default. Blanks are significant, as in free form: `DO10I=1,N` and names with blanks in them are not supported |
| Implicit typing, IMPLICIT statements | F77 or earlier | 🟡 | `--implicit-typing` gives the default rule (I-N INTEGER, otherwise REAL) to scopes without IMPLICIT NONE. An IMPLICIT statement (`IMPLICIT DOUBLE PRECISION (A-H, O-Z)`, with INTEGER, REAL, DOUBLE PRECISION, COMPLEX, DOUBLE COMPLEX and LOGICAL of any kind sfort has, `(k)` or `*n`) gives its scope, and those inside it, implicit typing with those letters' types, even without `--implicit-typing`. Not IMPLICIT CHARACTER or TYPE |
| Empty or comment-only source files | N/A | 🟡 | Allowed among the files of a program; a program with no main program is an error, since sfort runs it |
| Declaration initialization | F90 | 🟡 | Of derived-type scalars and arrays, including extended types, array components, nested structures and NULL() for ALLOCATABLE and POINTER components; pointers initialized with targets (F2008), data and procedure pointers, a local one associated on the first call. Not supported: arrays of a type with POINTER components (not declarable yet) |
| COMMON blocks | F77 or earlier | 🟡 | Named and blank COMMON of scalars and explicit-shape arrays (the shape in the declaration or the COMMON statement), the same block in several units sharing storage by position, `SAVE /name/`, initial values from BLOCK DATA. Each object must have the same type, and an array the same shape, in every unit; not CHARACTER or derived-type objects |
| EQUIVALENCE | F77 or earlier | 🟡 | Scalars with an element of an array (constant subscripts), an array (its first element) or another scalar of the same type and kind, in programs and procedures; not objects of different types (sfort keeps values typed), arrays with each other, CHARACTER, derived types or module variables |
| Named enum types (Fortran 2023) | F2023 | 🟡 | `ENUMERATION TYPE` with PUBLIC/PRIVATE; enumerators are constants of the type with ordinals from 1; the constructor `t(i)`, `==` ... `>=` within one type, INT, HUGE, NEXT and PREVIOUS (with STAT, elemental), SELECT CASE, typed constructors `[t :: ...]`, variables, arrays, components, dummies and results, generic resolution, formatted I/B/O/Z input and output (list-directed is not allowed). Not POINTER or ALLOCATABLE components, array default values of components, array READ items or an array STAT. gfortran and ifx do not support them; the expected outputs were checked with rfortran |

## Types and kinds

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| INTEGER kind 16 | F90 | ❌ |  |
| REAL kind 16 (quad precision) | F90 | ❌ | Neither kind 16 nor kind 10 (not required: the standard requires two REAL kinds, default and double precision; `real128` and `selected_real_kind(30)` are -1, so a program that falls back to double precision runs) |
| Complex part designators `z%re` and `z%im` | F2008 | 🟡 | Of COMPLEX scalars, arrays, elements, sections and components, as values and as assignment targets (each element's part, also in WHERE, FORALL and DO CONCURRENT and through pointers); not yet as input items or as actual arguments of subroutines. A generic named REAL, AIMAG or CMPLX does not change them |
| CHARACTER | F77 or earlier | 🟡 | Kind 1 only (kind 4, ISO 10646, is not supported) |
| ISO_FORTRAN_ENV | F2003 | 🟡 | The named constants (`int64`, `real64`, `output_unit`, `iostat_end`, ..., F2008's `integer_kinds`, `real_kinds`, `logical_kinds` and `character_kinds` with sfort's kinds, `real128` -1 as sfort has no REAL kind of 128 bits, and F2023's `logical8` ... `logical64` and `real16`; `character_storage_size`, `numeric_storage_size`, `file_storage_size`); COMPILER_VERSION (sfort's, and the compiler that built it) and COMPILER_OPTIONS (sfort's options) |
| C pointers (C_PTR, C_FUNPTR, C_LOC, C_F_POINTER, C_ASSOCIATED, C_FUNLOC, C_F_PROCPOINTER) and calling C | F2003; descriptors F2018; C_F_POINTER LOWER F2023 | 🟡 | Pointers to sfort's own variables: C_LOC of a TARGET or POINTER scalar, element or whole array of intrinsic type; C_F_POINTER (SHAPE, LOWER) to a scalar or array pointer of intrinsic type, checking that the type and kind are the C_LOC object's; C_ASSOCIATED; C_FUNLOC and C_F_PROCPOINTER; C_NULL_PTR, C_NULL_FUNPTR; C_PTR variables, arrays, components, dummies and results. `==` on them is an error, as in gfortran. `--compile` builds such programs (and calls C through BIND(C) when given the object files). Not C_LOC of a section or of derived-type or CLASS(*) objects, C_F_POINTER to such pointers, C_F_STRPOINTER, or calling C from the interpreter |
| IEEE_ARITHMETIC | F2003; F2018 functions | 🟡 | IEEE_VALUE, IEEE_CLASS with the IEEE_CLASS_TYPE constants (including the F2018 SUBNORMAL names) and `==`/`/=`, IEEE_ROUND_TYPE constants, IEEE_IS_NAN, IEEE_IS_FINITE, IEEE_IS_NEGATIVE, IEEE_IS_NORMAL, IEEE_SIGNBIT, IEEE_UNORDERED, IEEE_COPY_SIGN, IEEE_NEXT_AFTER, IEEE_LOGB, IEEE_SCALB, IEEE_REM, IEEE_RINT, IEEE_FMA, IEEE_MAX_NUM, IEEE_MIN_NUM, IEEE_MAX_NUM_MAG, IEEE_MIN_NUM_MAG, F2023's IEEE_MAX, IEEE_MIN, IEEE_MAX_MAG and IEEE_MIN_MAG (which gfortran lacks; checked with ifx), the IEEE_QUIET_* and IEEE_SIGNALING_* comparisons, the IEEE_SUPPORT_* inquiries and IEEE_SELECTED_REAL_KIND, elemental, through ONLY and renames, with gfortran's results. Not the rounding and underflow modes (IEEE_GET/SET_ROUNDING_MODE, ...), IEEE_RINT's ROUND argument, or IEEE_INT and IEEE_REAL (which gfortran also lacks) |
| IEEE_EXCEPTIONS and IEEE_FEATURES | F2003 | ❌ | Exception flags and halting are not recorded |

## Control flow

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| DO CONCURRENT | F2008; locality F2018; REDUCE F2023 | 🟡 | A type and mask in the header; LOCAL, LOCAL_INIT, SHARED, DEFAULT (NONE) and REDUCE with every operation; iterations in order, as gfortran runs them, so results agree; the standard's restrictions on RETURN, STOP, EXIT, CYCLE, GO TO and impure references. Not LOCAL arrays of derived type, or in a main program LOCAL arrays and CHARACTER variables without constant bounds and length. Runs no faster than DO |
| Assigned GOTO, arithmetic IF | F77 or earlier | 🟡 | Arithmetic IF; not ASSIGN or assigned GO TO |

## Arrays

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| Array bounds as arrays, `a(lo:hi)` with rank-1 `lo` and `hi` | F2023 | 🟡 | In declarations, when the bound arrays' sizes are known at compile time (constructors, explicit-shape arrays), and in ALLOCATE; not from dummy arrays in a declaration, and not in pointer bounds remapping. `--compile` cannot write them yet |
| Assumed-rank dummies `x(..)` | F2018 | 🟡 | Of intrinsic types, taking scalars (copied back when not INTENT(IN); a scalar variable need not be defined), also through a generic and arrays of any rank; RANK, SIZE, SHAPE, the bounds and other inquiries of them, SELECT RANK, passing them on. Not ALLOCATABLE or POINTER ones, or of derived type |
| TRANSFER | F90 | 🟡 | INTEGER, REAL, COMPLEX, LOGICAL and CHARACTER sources and molds of every kind sfort has, scalar and array, with SIZE; the bytes are those of compiled code (gfortran's layout). Not derived types |
| FORALL | F95 | 🟡 | Statements and constructs, masks, strides, nesting; an assignment whose right side and mask read its target only where the same index values assign it, as in `x(i)%c = f(x(i)%c)` or `x(:, i) = c * x(:, i) + y`; not an assignment to a section whose right side reads what other index values assign (`a(:, i) = a(:, i - 1)`), or a WHERE inside whose masks or values use the arrays it assigns (one that does not runs as DO loops) |

## ALLOCATABLE and POINTER

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| ALLOCATE with SOURCE=, MOLD=, STAT=, ERRMSG= | Mixed | 🟡 | SOURCE= and STAT=, also for scalar pointers and pointer components; MOLD= for arrays, intrinsic scalars (a deferred-length CHARACTER one takes the mold's length) and objects of derived type, polymorphic ones (of the mold's dynamic type) included, not CLASS arrays; SOURCE= or MOLD= without bounds gives an array its shape (arrays of derived type, and their deferred-length CHARACTER components, too); ERRMSG= with gfortran's messages |
| POINTER association with TARGET | Mixed | 🟡 | To contiguous sections only (empty ones too), and only to derived-type objects allocated through pointers. A scalar TARGET dummy of intrinsic type (CHARACTER: of assumed length) is associated with its actual, so pointers to it point to the actual, also after the call (F2018 15.5.2.4), and so are the scalar components of intrinsic type of a scalar TARGET dummy of derived type; a fixed-length CHARACTER scalar TARGET dummy, CLASS(*), POINTER, ALLOCATABLE and array components of a TARGET structure, and an array TARGET dummy given an element (other than to an assumed-rank dummy) or a section that is not contiguous, are still copies of their actuals: an array TARGET dummy given a contiguous section shares its storage, as an assumed-rank one given a scalar variable or element does |
| Pointer bounds remapping | F2003 | 🟡 | Lower bounds, `p(0:) => a`, and remapping, `p(1:2, 1:3) => a`, for pointers to intrinsic types; a remapped target of rank 1 (a whole array or a contiguous section) or a whole array of higher rank (not a pointer unless CONTIGUOUS); remapping the POINTER array result of a function. Not pointers to derived types, or remapping a section of higher rank |
| CHARACTER and derived-type pointers | F90 | 🟡 | CHARACTER pointers, of deferred length too (scalars, arrays and dummies; not components); pointers to derived types for linked structures; arrays of pointers to derived types (`type(t), pointer :: p(:)`), variables and dummy arguments, ALLOCATEd or pointing to arrays, contiguous sections and ALLOCATABLE components of structures, for types without ALLOCATABLE or POINTER components; scalar pointers, ALLOCATABLE scalars and CLASS objects of types with ALLOCATABLE components (not POINTER array components, nor ALLOCATABLE array components of a derived type that has such components), which are ALLOCATEd, copied deeply and freed with their components, or point to elements of one rank-1 array (`p => a(i)`, and then cannot be ALLOCATEd); not other scalar pointers to derived-type variables, nor to their components (designed: ROADMAP.md, Pointers to derived-type components). |
| POINTER function results | F90 | 🟡 | Arrays of intrinsic type: the result is a pointer, so `r => t` in the function (also `r(lo:) => t`, `r(1:n) => t` and `call c_f_pointer(p, r, ...)`) makes it point to `t`, a TARGET argument included, and `p => f(x)` points `p` there too, with the result's bounds; an ALLOCATEd result is new storage, and `r => null()` returns a disassociated result. A reference is a variable (F2008): `f(x) = v`, an actual argument of an INTENT(OUT) or INTENT(INOUT) dummy, the pointer of ASSOCIATED. Not scalars or derived types |

## Derived types

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| Derived array constructors with scalar and array-valued items | Mixed | 🟡 | In assignments to rank-1 arrays (with a type-spec too, `[t ::]` and `[t :: t(1), ...]`, and appending, `x = [x, t(k)]`), as procedure arguments, in output, and as arguments of SIZE, SHAPE, LBOUND and UBOUND; not elsewhere in expressions |
| Scalar polymorphic POINTER components | F2003 | 🟡 | Pointing to objects allocated through pointers; not to variables |
| Arrays of derived type, including elements as procedure arguments and in type-bound calls | Mixed | 🟡 | Type-bound calls on elements, and on arrays and sections (`d%to_str()`, `call d%bump(1)`) when the procedure is ELEMENTAL; not non-elemental procedures on arrays, CLASS arrays as the object, or sections given to an ELEMENTAL subroutine. ALLOCATABLE dummy arrays of derived type; `(x)` passes a copy; a parenthesized structure `(x)` is its value |
| FINAL procedures | F2003 | 🟡 | As gfortran: on DEALLOCATE, on return, at the end of a BLOCK, for INTENT(OUT), on assignment and for function results; not for function results in specification expressions |
| Derived-type named constants, SAVE and initialized objects | F90 | 🟡 | Scalars and arrays (PARAMETER tables of constructors, one constructor for every element), including extended types, array components, nested structures and NULL() for ALLOCATABLE and POINTER components. Default values of array components, `real :: r(3) = [1., 2., 3.]`. Not supported: arrays of a type with POINTER components (not declarable yet) |
| CLASS(*) | F2003 | 🟡 | Dummy arrays of CLASS(*) take arrays of intrinsic type, and whole arrays of rank 1 of a derived type (passed as handles to copies, copied back): SELECT TYPE on them (TYPE IS and CLASS IS of derived types too), their elements as CLASS(*) scalars, SIZE and STORAGE_SIZE. ALLOCATABLE arrays of CLASS(*) (variables and dummies): ALLOCATE with a type-spec, SOURCE= or MOLD=, DEALLOCATE, MOVE_ALLOC, and intrinsic assignment, which gives them the value's type; derived types in rank 1 only. An INTENT(OUT) scalar dummy takes an undefined actual; generics resolve CLASS(*) dummies; STORAGE_SIZE is that of the dynamic type. ELEMENTAL procedures with CLASS(*) scalar dummies take arrays and array expressions, element by element (arrays of a derived type: variables and sections of rank 1). CLASS(*) POINTER variables and components point to CLASS(*) objects (ALLOCATABLE variables and components, other pointers): `=>`, null(), NULLIFY, ASSOCIATED; not to targets that are not CLASS(*), nor to CLASS(*) dummies. ALLOCATABLE and POINTER scalar dummies of CLASS(*) (OPTIONAL too) take such CLASS(*) variables and components. Not POINTER arrays or array components of CLASS(*); objects of a derived type held by a CLASS(*) array are not finalized. A RECURSIVE procedure with a CLASS(*) array dummy |
| Scalar polymorphic POINTER objects | F2003 | 🟡 | Pointing to objects allocated through pointers; not to variables |
| Scalar polymorphic ALLOCATABLE objects | F2003; MOLD F2008 | 🟡 | Not MOLD= |
| Polymorphic ALLOCATABLE arrays and CLASS(*) ALLOCATABLE objects | F2003; MOLD F2008; assumed rank F2018 | 🟡 | Rank 1 only (ALLOCATABLE arrays of CLASS(*): see CLASS(*)) |
| Parameterized derived types | F2003 | 🟡 | KIND and LEN parameters with constant values (defaults, keywords, inquiries such as `x%n`) in variables, arrays, components and dummies; structure constructors `t(8, 3)(...)`; dummy arguments with assumed LEN parameters (`type(t(8, *))`), whose components take their shapes and lengths from the actual argument; local variables and arrays of procedures with LEN values known only at run time (`type(t(8, n))`). Not yet: deferred parameters (`:`) with ALLOCATE, type-bound procedures, extension. `--compile` writes each constant instance as a derived type of its own (procedures with assumed parameters are copied as written) |
| Procedure-pointer components | F2003 | 🟡 | PASS (the default) and NOPASS; not PASS(name) |

## Procedures

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| External procedures, compiled separately | F77 or earlier | 🟡 | External procedures work, but all files are given to sfort together; there is no separate compilation |
| Modules or procedures after the main program in the same file | Mixed | 🟡 | External procedures may come after the main program; modules must come before it |
| PURE and ELEMENTAL | Mixed | 🟡 | RECURSIVE ELEMENTAL procedures (F2018). ELEMENTAL subroutines take arrays of any rank, in array element order (array expressions and sections, which are copied back when the dummy may change them, CHARACTER ones too, and absent OPTIONAL arrays among them); elemental functions in array expressions take OPTIONAL dummy arrays of the caller, absent or not. Elemental procedures of derived type take arrays of structures, their sections of rank 1 and their components, and scalar structures. An IMPURE ELEMENTAL function may have INTENT(OUT) and INTENT(INOUT) arguments (an array given for one must be a whole array variable) |
| Dummy procedures | F77 or earlier | 🟡 | With implicit interfaces (EXTERNAL) too, and passed on through them. Not intrinsic procedures as actual arguments |
| Procedure pointers | F2003 | 🟡 | Not as function results. Procedure pointer components of structure dummies can be pointed elsewhere or to null(), and passed (also of an element of an array of structures) as procedure arguments |
| ENTRY statements | F77 or earlier | ❌ |  |
| Statement functions | F77 or earlier | 🟡 | `f(x, y) = expr` after the declarations; each reference is the expression with the arguments, which must have the dummies' types, converted to the function's type; references to earlier statement functions; in programs and procedures, and their internal procedures. Not CHARACTER statement functions |

## Input and output

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| LZ, LZS and LZP edit descriptors, and LEADING_ZERO= | F2023 | 🟡 | The edit descriptors and the LEADING_ZERO= specifier of OPEN, WRITE and INQUIRE, for REAL F, E, D and G output; not COMPLEX output |
| OPEN, CLOSE, REWIND, BACKSPACE for sequential formatted files | F77 or earlier; POSITION F90; IOMSG F2003; NEWUNIT F2008 | 🟡 | ERR= on these statements and INQUIRE; RECL= with FILE=; the connection modes (DECIMAL=, DELIM=, PAD=, ...), also of a preconnected unit opened again without FILE= (`open(unit=input_unit, pad='yes')`), which changes only the modes given; not ENCODING=, ASYNCHRONOUS= and other OPEN specifiers |
| Unformatted sequential and direct access | F77 or earlier | 🟡 | Sequential, with records laid out as gfortran writes them; not direct access |
| NAMELIST | Mixed | 🟡 | NAMELIST statements (groups extended by later ones); WRITE and READ with NML= or the group as the format, on units, with IOSTAT=, DELIM= and DECIMAL=; output laid out as gfortran writes it (repeat counts, line breaks); input by name in any order, with elements, sections, components (p%c), repeat counts, null values, comments, and other groups skipped. Objects: variables of intrinsic types (scalars and arrays) and structures (their components by name). Not arrays of derived type, POINTERs, internal-file WRITE, or a substring of a CHARACTER object in input |
| Defined derived-type I/O | F2003 | ❌ |  |

## Intrinsic procedures

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| Inverse hyperbolic functions `ASINH`, `ACOSH`, `ATANH` | F2008 | 🟡 | REAL arguments; not COMPLEX |
| Array transformations (`PACK`, `UNPACK`, `SPREAD`, `RESHAPE`, `TRANSPOSE`, `CSHIFT`, `EOSHIFT`) | F90 | 🟡 | Array SHIFT and BOUNDARY for CSHIFT and EOSHIFT, PAD= and ORDER= for RESHAPE; of these, only PACK takes structures (an ARRAY of rank 1 for types with array, ALLOCATABLE or POINTER components) |
| `STORAGE_SIZE` | F2008 | 🟡 | Intrinsic types, CHARACTER (also of run-time length) and derived types laid out as gfortran lays them out; not types with ALLOCATABLE or POINTER components |

## Parallel features

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| Coarrays | F2008; collectives F2018 | 🟡 | On one image, as gfortran -fcoarray=single runs them: coarray declarations (`[*]`, `[0:1, 2:*]`, CODIMENSION, ALLOCATABLE, dummies, of derived type, in modules), coindexed objects and assignments (a constant image index other than 1 is an error), THIS_IMAGE, NUM_IMAGES, IMAGE_INDEX, LCOBOUND, UCOBOUND, COSHAPE, FAILED_IMAGES, STOPPED_IMAGES, IMAGE_STATUS, SYNC ALL, IMAGES and MEMORY, CRITICAL, CO_SUM, CO_MIN, CO_MAX, CO_BROADCAST, CO_REDUCE, the STAT_ constants, LOCK and UNLOCK (LOCK_TYPE, ACQUIRED_LOCK=, STAT_LOCKED, STAT_UNLOCKED), EVENT POST, EVENT WAIT (UNTIL_COUNT=) and EVENT_QUERY (EVENT_TYPE); a lock this image already holds, unlocking a lock that is not locked, and waiting for posts that cannot come are run-time errors. Not several images, teams or FAIL IMAGE. `--compile` copies coarray units and builds with -fcoarray=single |

## sfort

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| COMPLEX arrays passed as REAL ones and the reverse (`--complex-as-real`) | N/A | 🟡 | Off by default (a type mismatch is an error). A whole COMPLEX array passed to an explicit-shape or assumed-size REAL dummy array of its kind is twice as many REALs (real and imaginary parts in turn), a REAL one to a COMPLEX dummy half as many COMPLEX values: converted into a temporary and back after a call that may change it. `--emit-fortran` and `--compile` write the conversions as standard Fortran (a BLOCK with copies for CALL, TRANSFER for function references), except in units copied as written. Not array elements as the start of the sequence, or EQUIVALENCE of COMPLEX with REAL |
| Modules compiled by gfortran, used through their module files (`.mod`, versions 15 and 16) and object files | Extension | 🟡 | `-I` the .mod directory, object or library files (`-L`, `-l`); named constants, derived types, generics and procedure interfaces read into a stub; calls through generated wrappers (in the REPL and `--compile` too), for arguments native calls take; not CHARACTER, derived-type, ALLOCATABLE or POINTER arguments or ALLOCATABLE results yet, nor module variables |
| Native modules (`!$sfort native`), compiled by gfortran and called from sfort | Extension | 🟡 | INTEGER, REAL, COMPLEX and LOGICAL arguments of any kind and rank, OPTIONAL ones, scalar and explicit-shape results; not CHARACTER, derived-type, ALLOCATABLE, POINTER or procedure arguments. In the REPL, with background compilation, the procedures entered become one (see below) |
| Compiling to an executable through generated Fortran (`--compile`, `--emit-fortran`) | N/A | 🟡 | Every program compiles; units with type-bound procedures, interface bodies or IEEE_ARITHMETIC are copied as written rather than translated. Under implicit typing, the output declares each implicitly typed name, and each external function referenced, under IMPLICIT NONE. Enumeration types, VALUE arrays and constructors given unallocated ALLOCATABLE variables are translated into Fortran gfortran builds. Procedures and modules nothing refers to are left out, as are specifics of generic interfaces no reference resolves to (`--keep-unused` keeps them). With `--specifics`, references to generic procedures and operators of modules are written as references to their specific procedures, and generic interfaces no longer used are omitted. Comments are kept (not those on END lines). Checked by `run_tests.py --backend fortran` on all program tests |
