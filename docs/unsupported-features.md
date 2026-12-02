# Unsupported features

Generated from [feature-status.md](feature-status.md) by `python tools/feature_status.py`;
do not edit. These are the rows marked ❌ (not supported) or 🟡 (partly
supported); the notes say what is missing.


## Source form and declarations

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| Fixed source form (`.f`, `.for`, `.ftn`, `.f77`, `.fpp`) | F77 or earlier | ❌ |  |
| Preprocessor conditionals (`#if`, `#ifdef`, `#else`, `#endif`) | Extension | ❌ | A `#` line is an error |
| INCLUDE lines | F90 | ❌ |  |
| Implicit typing | F77 or earlier | 🟡 | `--implicit-typing` gives the default rule (I-N INTEGER, otherwise REAL) to scopes without IMPLICIT NONE. IMPLICIT statements other than IMPLICIT NONE are rejected |
| `IMPLICIT NONE (TYPE, EXTERNAL)` | F2018 | ❌ |  |
| Empty or comment-only source files | N/A | 🟡 | Allowed among the files of a program; a program with no main program is an error, since sfort runs it |
| BOZ literal constants | F90 | ❌ | `int(z'ff')` and the other forms are rejected |
| Named IF, SELECT CASE, BLOCK and ASSOCIATE constructs | Mixed | 🟡 | Names on SELECT CASE, BLOCK and ASSOCIATE (and DO); not on IF |
| INTENT | F90 | 🟡 | Every dummy argument of a function must be INTENT(IN) (or have no INTENT), so a function cannot change its arguments |
| Declaration initialization | F90 | 🟡 | Not for derived-type variables (assign them in the executable part) |
| SAVE | F77 or earlier | 🟡 | Not in recursive procedures |
| VALUE attribute | F2003 | ❌ |  |
| CONTIGUOUS attribute | F2008 | ❌ |  |
| VOLATILE attribute | F2003 | ❌ |  |
| COMMON blocks | F77 or earlier | ❌ |  |
| BLOCK DATA | F77 or earlier | ❌ |  |
| EQUIVALENCE | F77 or earlier | ❌ |  |
| Unnamed ENUM, BIND(C) enumerators (Fortran 2003) | F2003 | ❌ |  |
| Named enum types (Fortran 2023) | F2023 | ❌ | gfortran does not support it either |

## Types and kinds

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| INTEGER kinds 1, 2, 4, 8 | F90 | 🟡 | Kinds 4 and 8 only |
| INTEGER kind 16 | F90 | ❌ |  |
| REAL kind 16 (quad precision) | F90 | ❌ | Neither kind 16 nor kind 10 |
| Sized types `REAL*8`, `COMPLEX*16`, `INTEGER*4`, `LOGICAL*4` and `DOUBLE COMPLEX` | Extension | 🟡 | `DOUBLE COMPLEX` only; the `*n` forms are rejected |
| LOGICAL | F77 or earlier | 🟡 | Default kind only |
| CHARACTER | F77 or earlier | 🟡 | Kind 1 only |
| `SELECTED_INT_KIND`, `SELECTED_REAL_KIND`, `SELECTED_CHAR_KIND`, `KIND`, and kind expressions such as `real(kind(0d0))` | Mixed | 🟡 | SELECTED_CHAR_KIND is missing. Only kinds 4 and 8 exist, so SELECTED_INT_KIND and SELECTED_REAL_KIND never return 1, 2, 10 or 16 as gfortran does |
| ISO_FORTRAN_ENV | F2003 | 🟡 | The named constants (`int64`, `real64`, `output_unit`, `iostat_end`, ...); not COMPILER_VERSION or COMPILER_OPTIONS |
| ISO_C_BINDING and C procedure bindings | F2003; descriptors F2018; C_F_POINTER LOWER F2023 | ❌ | A native module may use it inside, since gfortran compiles it |
| IEEE_ARITHMETIC | F2003 | ❌ |  |

## Control flow

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| DO CONCURRENT | Mixed | ❌ |  |
| EXIT from a named BLOCK, IF, SELECT CASE or ASSOCIATE | F2008 | 🟡 | From BLOCK and ASSOCIATE; not from IF or SELECT CASE |
| SELECT RANK | F2018 | ❌ |  |
| Assigned GOTO, arithmetic IF | F77 or earlier | 🟡 | Arithmetic IF; not ASSIGN or assigned GO TO |

## Arrays

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| Assumed-rank dummies `x(..)` | F2018 | ❌ |  |
| TRANSFER | F90 | ❌ |  |
| WHERE, ELSEWHERE, nested WHERE | Mixed | 🟡 | WHERE and ELSEWHERE; not nested WHERE |
| FORALL | F95 | ❌ |  |

## ALLOCATABLE and POINTER

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| ALLOCATABLE scalars | F2003 | 🟡 | Of derived type; not of intrinsic type |
| MOVE_ALLOC | F2003; STAT/ERRMSG F2018 | 🟡 | Without STAT= and ERRMSG= |
| ALLOCATE with SOURCE=, MOLD=, STAT=, ERRMSG= | Mixed | 🟡 | SOURCE= and STAT=; not MOLD= or ERRMSG= |
| Typed ALLOCATE (`allocate(character(len=5) :: s)`) | F2003 | 🟡 | With a derived type (`allocate (circle :: s)`); not with an intrinsic type |
| POINTER association with TARGET | Mixed | 🟡 | To contiguous sections only, and only to derived-type objects allocated through pointers |
| Pointer bounds remapping | F2003 | ❌ |  |
| CHARACTER and derived-type pointers | F90 | 🟡 | CHARACTER pointers; pointers to derived types for linked structures, but not to derived-type variables |

## CHARACTER

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| Deferred-length CHARACTER arrays | F2003 | 🟡 | Assignment allocates them; ALLOCATE with a type-spec does not work yet |

## Derived types

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| Derived array constructors with scalar and array-valued items | Mixed | 🟡 | In assignments to rank-1 arrays; not elsewhere |
| Components that are arrays of a derived type, fixed or ALLOCATABLE | Mixed | 🟡 | Fixed-size ones; not ALLOCATABLE ones |
| Scalar polymorphic POINTER components | F2003 | 🟡 | Pointing to objects allocated through pointers; not to variables |
| Nonpolymorphic ALLOCATABLE scalar and deferred-length CHARACTER components | F2003 | 🟡 | Of derived type, and deferred-length CHARACTER; not of other intrinsic types |
| Arrays of derived type, including elements as procedure arguments and in type-bound calls | Mixed | 🟡 | Type-bound calls on elements; not on whole arrays |
| PRIVATE components and access checking | Mixed | 🟡 | PRIVATE and PUBLIC apply to type names, not components |
| Derived-type named constants, SAVE and initialized objects | F90 | 🟡 | SAVE objects; not PARAMETERs or initializers of derived type |
| TYPEOF declarations | F2023 | ❌ | gfortran does not support it either |
| CLASSOF declarations | F2023 | ❌ | gfortran does not support it either |
| Scalar polymorphic POINTER objects | F2003 | 🟡 | Pointing to objects allocated through pointers; not to variables |
| Scalar polymorphic ALLOCATABLE objects | F2003; MOLD F2008 | 🟡 | Not MOLD= |
| Polymorphic ALLOCATABLE arrays and CLASS(*) ALLOCATABLE objects | F2003; MOLD F2008; assumed rank F2018 | 🟡 | Rank 1 only; not arrays of CLASS(*) |
| Parameterized derived types | F2003 | ❌ |  |
| Procedure-pointer components | F2003 | 🟡 | PASS (the default) and NOPASS; not PASS(name) |

## Procedures

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| External procedures, compiled separately | F77 or earlier | 🟡 | External procedures work, but all files are given to sfort together; there is no separate compilation |
| Modules or procedures after the main program in the same file | Mixed | 🟡 | External procedures may come after the main program; modules must come before it |
| PURE and ELEMENTAL | Mixed | 🟡 | ELEMENTAL subroutines take arrays of rank 1 only |
| Dummy procedures | F77 or earlier | 🟡 | Not intrinsic procedures as actual arguments |
| Procedure pointers | F2003 | 🟡 | Not as function results |
| ENTRY statements | F77 or earlier | ❌ |  |
| Statement functions | F77 or earlier | ❌ |  |

## Modules

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| Submodules | F2008 | ❌ |  |

## Input and output

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| FORMAT statements | F77 or earlier | ❌ | Give the format as a string |
| OPEN, CLOSE, REWIND, BACKSPACE for sequential formatted files | F77 or earlier; POSITION F90; IOMSG F2003; NEWUNIT F2008 | 🟡 | Not RECL=, DELIM=, PAD=, BLANK= and other OPEN specifiers |
| INQUIRE | F77 or earlier; ACTION F90; IOMSG F2003 | 🟡 | EXIST=, OPENED=, NUMBER=, NAME=; not ACTION=, FORM= and others |
| Unformatted stream access | F2003 | ❌ |  |
| Unformatted sequential and direct access | F77 or earlier | ❌ |  |
| NAMELIST | Mixed | ❌ |  |
| Defined derived-type I/O | F2003 | ❌ |  |

## Intrinsic procedures

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| Inverse hyperbolic functions `ASINH`, `ACOSH`, `ATANH` | F2008 | ❌ |  |
| Degree and half-revolution trigonometry (`SIND`, `ACOSD`, `ATAN2D`, `SINPI`, `ATAN2PI`, ...) and `ATAN(Y, X)` | Mixed | 🟡 | `ATAN(Y, X)`; not the degree and half-revolution functions |
| `SIGN`, `DIM`, `DPROD` | F77 or earlier | 🟡 | SIGN; not DIM or DPROD |
| `ERF`, `ERFC`, `GAMMA`, `LOG_GAMMA`, `HYPOT` | F2008 | ❌ |  |
| Bessel functions `BESSEL_J0`, `BESSEL_J1`, `BESSEL_JN`, `BESSEL_Y0`, `BESSEL_Y1`, `BESSEL_YN` | F2008 | ❌ |  |
| `ERFC_SCALED` | F2008 | ❌ |  |
| Specific names (`IABS`, `FLOAT`, `DSQRT`, `AMOD`, `ISIGN`, `MAX0`, ...) | F77 or earlier | 🟡 | `FLOAT`, `SNGL`, `DBLE`, `DCMPLX`, `DIMAG`, `DCONJG`; not most others |
| `OUT_OF_RANGE` | F2023 | ❌ |  |
| Numeric inquiries (`HUGE`, `TINY`, `EPSILON`, `DIGITS`, `PRECISION`, `RANGE`, ...) | F90 | 🟡 | Not MAXEXPONENT or MINEXPONENT |
| Floating-point model (`FRACTION`, `EXPONENT`, `SCALE`, `NEAREST`, `SPACING`, ...) | F90 | ❌ |  |
| Bit intrinsics (`BTEST`, `IAND`, `IOR`, `IEOR`, `NOT`, `IBSET`, `IBCLR`, `IBITS`, `ISHFT`) | F90 | ❌ |  |
| `ISHFTC` | F90 | ❌ |  |
| `BGE`, `BGT`, `BLE`, `BLT` | F2008 | ❌ |  |
| `POPCNT`, `POPPAR`, `LEADZ`, `TRAILZ`, `DSHIFTL`, `DSHIFTR`, `BIT_SIZE` | Mixed | 🟡 | BIT_SIZE only |
| `SHIFTL`, `SHIFTR`, `SHIFTA`, `MASKL`, `MASKR`, `MERGE_BITS` | F2008 | ❌ |  |
| Reductions (`SUM`, `PRODUCT`, `MAXVAL`, `MINVAL`, `COUNT`, `ANY`, `ALL`) | F90 | ❌ |  |
| Locations (`MAXLOC`, `MINLOC`, `FINDLOC`) | Mixed | 🟡 | DIM= for arrays of rank 1 only |
| Array transformations (`PACK`, `UNPACK`, `SPREAD`, `RESHAPE`, `TRANSPOSE`, `CSHIFT`, `EOSHIFT`) | F90 | 🟡 | Not an array SHIFT for CSHIFT and EOSHIFT, or PAD= and ORDER= for RESHAPE |
| `NORM2` | F2008 | ❌ |  |
| `STORAGE_SIZE` | F2008 | ❌ |  |
| `TRANSFER`, `IS_CONTIGUOUS` | Mixed | ❌ |  |
| `RANDOM_NUMBER`, `RANDOM_SEED` | F90 | 🟡 | RANDOM_SEED without arguments |
| `CPU_TIME`, `SYSTEM_CLOCK`, `DATE_AND_TIME` | Mixed | 🟡 | CPU_TIME and SYSTEM_CLOCK; not DATE_AND_TIME |
| `GET_COMMAND_ARGUMENT`, `GET_ENVIRONMENT_VARIABLE` | F2003 | ❌ |  |
| `COMMAND_ARGUMENT_COUNT`, `GET_COMMAND`, `EXECUTE_COMMAND_LINE` | Mixed | ❌ |  |

## Parallel features

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| Coarrays | F2008 | ❌ |  |

## sfort

| Feature | Introduced | Status | Notes |
|---|---|---|---|
| Native modules (`!$sfort native`), compiled by gfortran and called from sfort | Extension | 🟡 | INTEGER, REAL, COMPLEX and LOGICAL arguments of any kind and rank, OPTIONAL ones, scalar and explicit-shape results; not CHARACTER, derived-type, ALLOCATABLE, POINTER or procedure arguments; not in the REPL |
