# sfort

sfort ("self-hosted Fortran") is a Fortran interpreter written in
Fortran by Claude Opus 5.5. It compiles source to a typed register
bytecode and runs it on a small virtual machine. The plan is to grow
the language subset in general steps, and later to add a code
generator so the same frontend, intermediate representation, runtime
library and tests also serve a compiler.

It is a fresh start that reuses lessons, and selectively code, from
[ffort](https://github.com/Beliavsky/ffort); see ffort's
`docs/REWRITE-ROADMAP.md` for the reasoning.

**Status: a prototype under active development.** Supported so far: main
programs, modules, and internal and external procedures; INTEGER, REAL,
COMPLEX, LOGICAL and CHARACTER scalars and arrays; derived types with
type-bound procedures, extension and polymorphism; pointers; list-directed
and formatted input and output, on standard units and sequential formatted
files. [What is supported](#what-is-supported) gives the details and what
is missing, and [docs/feature-status.md](docs/feature-status.md) is a
checklist of Fortran's features, from FORTRAN 77 to Fortran 2023, marked
supported, partly supported or not supported.

## Download

Executables for Windows (x86-64), Linux (x86-64) and macOS (Apple Silicon)
are attached to each [release](https://github.com/Beliavsky/sfort/releases):
unpack the archive and run `sfort` (and `sfix`) from it. They need no Fortran
compiler, except to compile a program to an executable (`--compile`, which
uses gfortran). `sfort --version` gives the version and the commit it was
built from.

They are not signed. Windows SmartScreen may warn when one is first run
("More info", then "Run anyway"); on macOS, remove the quarantine that the
download gave it, with `xattr -d com.apple.quarantine sfort sfix`.

An executable takes the kinds and floating-point behaviour of gfortran on the
system it was built on (as `selected_real_kind` and the intrinsic functions'
last bits), so it gives the results gfortran gives on that system.

## Build and run

Requirements: GNU Fortran and fpm. Python 3 runs the tests.

```sh
fpm build --profile release --flag -ffp-contract=off
fpm run --profile release --flag -ffp-contract=off -- program.f90
```

(`-ffp-contract=off` matters on ARM processors, as Apple's: without it,
gfortran's optimizer fuses multiplications and additions there, and
sfort's results differ from gfortran's in the last bits.)

or run the built executable directly:

```sh
sfort program.f90                    # compile to bytecode and run
sfort kinds.f90 stats.f90 main.f90   # a program in several files, in compilation order
sfort @files.txt                     # the same, with the files listed in files.txt
sfort --dep main.f90                 # the same, the module files found and ordered by sfort
sfort --dep -I ../lib main.f90       # looking for modules in ../lib too
sfort --deps-list main.f90           # write the files --dep would read, in order (an @list)
sfort --fpm                          # run the program of the fpm package in this directory
sfort --fpm report                   # run its executable "report"
sfort --test                         # run its test programs (--test NAME for one; --example too)
sfort -cpp -DDEBUG program.f90       # preprocess (#if, #define, ...); .F90 files always are
sfort old.f                          # fixed source form, by the suffix (or -ffixed-form)
sfort -std=f2008 --check prog.f90    # check against a standard (f90 ... f2023, f2028)
sfort --check program.f90            # compile only, reporting errors
sfort -Wall --check program.f90      # also warn about likely mistakes (see Warnings)
sfort --dump program.f90             # also write the bytecode to standard error
sfort --no-native program.f90        # interpret modules marked !$sfort native
sfort --verbose program.f90          # report how native modules are built or loaded
sfort --implicit-typing program.f90  # allow implicit typing
sfort -fwrapv program.f90            # INTEGER overflow wraps around instead of stopping
sfort --complex-as-real old.f       # pass COMPLEX arrays as REAL ones (and back), as old code does
sfort --allow-undefined --check lib.f90  # a CALL of a subroutine no file defines is not an error
sfort --reached-only lib.f main.f    # compile only the procedures the program can reach
sfort --compile program.f90 -o prog  # build an executable, through Fortran compiled by gfortran
sfort --emit-fortran program.f90     # write that Fortran to standard output (or -o file)
sfort program.f90 -- a b c           # pass arguments a, b, c to the program
```

Exit status: 0 on success or the program's STOP code, 1 for a source error and
2 for a runtime error. Errors are reported as `file:line:col: error: message`.

Warnings, all off by default, report likely mistakes that the run-time
checks miss or find only on the paths a run takes, as
`file:line:col: warning: message [-Wname]` in the order of the source.
`-Wall` turns on all but the two of style, `-Wextra` all, `-W<name>` one, `-Wno-<name>` turns one
off; `-Werror` makes those on errors (`-Werror=<name>` one), so that the
program does not run. The warnings: `implicit-save` (a variable of a
procedure initialized in its declaration, which gives it SAVE),
`integer-division` (`x = n/m` with REAL x, and `1/2`), `precision-loss`
(`real(dp) :: x = 0.1`), `character-truncation`, `short-circuit`
(`allocated(x) .and. size(x) > 0`: Fortran may evaluate both operands),
`merge-guard` (`merge(1/n, 0, n /= 0)`: MERGE evaluates all its arguments),
`format-reversion` and `format-unused` (output items and data edit
descriptors that do not match), `maybe-uninitialized` (a variable read where
some path has not set it), `intent-out-unset` (an INTENT(OUT) dummy or
function result some path leaves unset), `unused` (a local variable
nothing refers to; also `-Wunused-variable`, gfortran's name) and
`unused-but-set-variable` (a local variable only assigned, allocated or
read, its value never used), `unused-dummy-argument` and `unused-private`
(a PRIVATE module entity the module never uses: dead code, or a missing
PUBLIC), `unused-label` (a statement label nothing branches to) and
`unused-only` (a name of an ONLY list nothing refers to),
`could-be-intent-in` and `could-be-intent-out` (an INTENT(INOUT) dummy
nothing changes, or whose value on entry is never used), `conversion` (an
assignment that may change a value, as gfortran's), `implicit-open` (READ
or WRITE on a unit no OPEN opens, which uses a file `fort.N`),
`unreachable` (a statement after RETURN, STOP, GO TO, EXIT or CYCLE) and
`zerotrip` (a DO loop with no iterations), `shadow` (a local variable of a
module procedure with the name of a variable of its module, which it
hides); in -Wextra, not -Wall,
`unguarded-optional` (an OPTIONAL dummy used where no IF has tested
PRESENT, which is an error whenever it is absent); and, of style,
`missing-intent` (a dummy with no INTENT, and the one it can have),
`unnamed-optional` (an argument of an OPTIONAL dummy of a procedure with
an explicit interface given by position, not with its keyword) and
`attribute-statement` (`optional :: c` after `integer :: c`, where
`integer, optional :: c` would do; the backend writes the latter), and
`unused-parameter` (a local named constant nothing refers to, as in
gfortran). `sfort --help`
describes each.

With `--dep`, sfort reads the files of the modules a program uses, and of
the modules those use, before it, in an order that works. It scans the
`.f90` (and `.F90`, ...) files in the program's directory, then in each `-I`
directory, for MODULE and SUBMODULE statements, so a file need not be named
after its module; a module in the program's directory hides one of the same
name in an `-I` directory. A module's submodules come along with it. Files
with a main program are not searched, modules nothing uses are not read,
and intrinsic modules are not looked for. Preprocessed files are scanned
after preprocessing. Two files of one directory that define the same
module, a module found nowhere and modules that use each other are errors.

With `--fpm`, sfort runs a program of the fpm package in the current
directory as `fpm run` would, reading `fpm.toml`: the executables (listed in
`[[executable]]`, and found in `app/` unless `auto-executables = false`;
`--test` and `--example` for `[[test]]` and `[[example]]`), the library's
`source-dir` and `include-dir`, the dependencies (path dependencies by
their own `fpm.toml`; git and registry ones where `fpm build` has fetched
them, in `build/dependencies`), `[fortran] implicit-typing` and the
`[preprocess] cpp` macros and suffixes. The modules are then found as
`--dep` finds them, in the program's source directory, the library and
each dependency, subdirectories included. `--test` with no name runs every
test and reports those that fail. sfort does not fetch dependencies or
compile C sources.

A list of source files, given as `@list.txt`, names one file a line, in
compilation order:

```text
# The library first, then the program.
lib/kinds.f90
lib/stats.f90
main.f90
```

- Blank lines and lines starting with `#` or `!` are ignored.
- A relative path is relative to the list's directory, so
  `sfort @project/files.txt` works from any directory.
- Lists and files may be mixed (`sfort @lib.txt main.f90`), but a list
  cannot name another list.
- In PowerShell, quote the argument: `sfort '@files.txt'`. Unquoted, `@` is
  PowerShell's splatting operator. cmd and Unix shells need no quotes.

## The REPL

`sfort` without a source file starts an interactive session:

```text
> integer :: n
> n = 5
> n*n
25
> print *, 'once'
 once
> n = n + 1
> real :: x(3)
> x = [1.0, 2.0, 3.0] * n
> sum(x)
36.0000000
> x(4) = 1
error: index 4 is outside the bounds 1:3 of array "x"
> x
6.00000000       12.0000000       18.0000000
> .quit!
```

Enter declarations, statements, constructs (over several lines, with a `...`
prompt), procedures and modules; they make up `program repl_session` (with
procedures after `contains`, and modules before it). A statement runs when it
is entered, and the values persist: earlier statements are not run again, so
their output and random numbers are not repeated. An expression on its own line
shows its value without being added to the buffer. A line that does not
compile, or that fails when it runs, is rejected with sfort's message and the
session is left as it was. SAVE variables, CLASS and ALLOCATABLE objects,
derived types and the random number generator are kept between lines.

Three shorthands, as in ofort, declare a name from its value. They are kept
in the buffer as standard Fortran, so a saved session builds with gfortran:

| Entered | Stored as |
| --- | --- |
| `let x = 2.5` | `real :: x` and `x = 2.5` |
| `let v = [1, 2, 3] * n` | `integer, allocatable :: v(:)` and `v = [1, 2, 3] * n` |
| `let t = trim(s) // '!'` | `character(:), allocatable :: t` and the assignment |
| `let p = point(1, 2)` | `type(point) :: p` and the assignment |
| `let u(3) = 0.0` | `real :: u(3)` and `u = 0.0` |
| `const n = 10**6` | `integer, parameter :: n = 10**6` |
| `const w = [1.0, 2.0]` | `real, parameter :: w(*) = [1.0, 2.0]` |
| `reconst n = 1000` | the declaration of `n` replaced, in its place |

The type, kind and rank are those of the value, which may be any expression
(calls of the session's functions too); a CHARACTER literal gives a fixed
length, another CHARACTER value a deferred one. `let` and `const` of a name
that exists are errors (assign to a variable; `reconst` a named constant), as
is a polymorphic value. A variable named `let` or `const` is unaffected: only
`let name = value` (with an optional shape) is the shorthand.

The matrix product operator `@`, as in NumPy, is stored the same way:

| Entered | Stored as |
| --- | --- |
| `c = a @ b` | `c = matmul(a, b)` |
| `x @ y` (both of rank 1) | `dot_product(x, y)` |
| `2*a @ b @ x` | `matmul(matmul(2*a, b), x)` |

`@` binds as `*` does, from the left; its right operand is a primary (or a
power of one), so `a @ b + c` is `matmul(a, b) + c`. The ranks are the
compiler's, or, in a procedure being entered, those declared there. For
COMPLEX vectors `dot_product` conjugates its first argument, unlike NumPy's
`@`. At a prompt, the line is shown as stored. In a source file `@` is an
error; the multiple subscript `a(@v)` of Fortran 2023 is unaffected.

| Command | Purpose |
| --- | --- |
| `.` or `.run` | Run the whole buffer from the start |
| `.list` / `.list -n` | Show the buffer, numbered / the whole program |
| `.del n[:m]`, `.ins n text`, `.rep n text` | Edit lines (then `.` reruns) |
| `.time [n]` | Run the buffer from the start (n times, showing output once) and show the compile and run times |
| `.time statement` | Run one statement, or show an expression, and show its times |
| `.compile on` / `off` / `.compile` | Build the program in the background, for `.run` and `.time` / stop / show how the build went |
| `.vars [names]`, `.shapes`, `.sizes` | Show variables, array shapes and sizes |
| `.module name` or `?name` | Show what `use name` makes accessible: derived types and their components, named constants and variables with their values, generic interfaces and procedures with their arguments |
| `.save [file]` / `.load file` | Save the program (never replacing a file) / load one |
| `.clear` | Empty the buffer and forget the values |
| `.quit` / `.quit!` | Save to an unused `main*.f90` and leave / leave |

`.time` reports the compile time and the run time measured inside the child
(from the start of execution to its end or STOP), so process start-up is not
counted:

```text
> .time s = sum([(real(i, 8), i = 1, 100000)])
compile 0.000852 s, run 0.022312 s
> .time 10
run over 10 runs: mean 0.000031 s, min 0.000027 s, max 0.000038 s (compile 0.000927 s)
```

A declaration of a name declared before replaces the earlier one, in its
place, so that later lines using the name still come after it (only that
name, when the earlier line declares several), with a note; so does a type,
procedure or module entered again under the same name. A replacement that a
later line cannot use (an array bound that is no longer an INTEGER
constant, say) is rejected with that line's number:

```text
> integer, parameter :: n = 10
> integer :: i
> i = n
> integer, parameter :: n = 20
note: n was 10 (line 1), now 20
warning: 1 executable line already ran with the earlier declaration (a value that no longer fits is now undefined); "." runs the buffer again
```

Statements that already ran are not run again; a variable keeps its value
when it still fits its new declaration.

With `.compile on` (or the option `--background-compile`), the program of
the buffer is built in the background, through the Fortran backend and
gfortran (`-O2 -fcheck=bounds`), after each entry, while the next line is
typed. `.run` then runs the executable instead of interpreting the buffer,
waiting for a build that is still running, and `.time` times it too:

```text
> .compile on
> integer :: i
> real(8) :: s
> s = 0
> do i = 1, 20000000
...   s = s + sqrt(real(i, 8))
... end do
> .time
compile 0.001318 s, run 5.620636 s
compiled run 0.207206 s (wall clock, process start included)
```

The procedures entered are built too, as a native module (see Native
modules), so that every line calling them runs them at compiled speed,
while the values stay in the session:

```text
> .compile on
> real(8) :: t
> function f(n) result(s)
...    integer, intent(in) :: n
...    real(8) :: s
...    integer :: i
...    s = 0
...    do i = 1, n
...       s = s + sqrt(real(i, 8))
...    end do
... end function f
> .time t = f(20000000)
compile 0.002381 s, run 15.748771 s
> .time t = f(20000000)
compile 0.001685 s, run 0.046080 s
```

The first `.time` ran before the build was ready, so `f` was interpreted;
lines entered meanwhile always run, interpreted. The named constants and
derived types declared in the session (declarations with the PARAMETER
attribute, and TYPE ... END TYPE) go into the native module too, so
procedures may use them, as in `real(dp)`. Procedures stay
interpreted when they cannot be native without changing what they do: when
one takes arguments native calls do not (CHARACTER, derived types,
ALLOCATABLE, POINTER, procedures), has SAVE variables (which the session
would not keep), uses a variable of the program (or a constant declared by
a separate PARAMETER statement), or when a module has
variables; and always with `--implicit-typing`. `.compile` tells which, and
why; `.compile wait` waits for the builds (for scripts). Native code is
built with bounds checking (`-O2 -ffp-contract=off -fcheck=bounds`, unless
SFORT_NATIVE_FLAGS is set).

The rest of each line runs in the interpreter as always, on the values
kept. `.run` uses the compiled program
when the values kept are those the buffer gives (not just after an edit,
when it interprets the buffer to bring them up to date), and the session
keeps its values: running the buffer from the start ends where the session
is, unless it uses random numbers, input or the clock. A program gfortran
cannot build is interpreted, and `.compile` shows why. One build runs at a
time; the files go when the session ends.

Options: `--nologo`, `--prompt text`, `--implicit-typing` and
`--background-compile`. Each step runs in
a child sfort process (so an error never ends the session), which compiles the
buffer, restores the values kept from the previous step, runs the new
statements and saves the values again. Open files and pointer associations to
arrays are not kept between lines, and a READ from standard input should not
be used at the prompt.

## Compiling to an executable

`sfort --compile program.f90 -o prog` builds an executable: sfort checks the
program as it would to run it, writes Fortran from its syntax tree, and
gfortran compiles that. `--emit-fortran` writes the Fortran instead
(`-o file`, or standard output).

Since sfort implements Fortran 2023 features that gfortran does not have
yet, this also makes them usable with gfortran today:
[docs/showcase.md](docs/showcase.md) shows examples (conditional
expressions on arrays, enumeration types, TYPEOF, multiple subscripts, the
AT edit descriptor, TOKENIZE and SPLIT), each with gfortran's errors on the
original and the Fortran sfort writes for it. `python tools/showcase.py`
regenerates the page from `examples/showcase`, checking every claim on it.
It also translates gfortran's extension intrinsics that have a standard
equivalent (`IARGC`, `GETARG`, `CALL EXIT`, `AND`, `LSHIFT`, ...):
[docs/gnu-extensions.md](docs/gnu-extensions.md) lists them all, with the
standard Fortran for each.

- The compiler is gfortran, or the one given by `--fc name` or the
  `SFORT_FC` environment variable; `SFORT_FC_FLAGS` gives its options
  (default `-O2 -ffp-contract=off`; for ifx and ifort `/O2 /fp:precise` on
  Windows, `-O2 -fp-model=precise` elsewhere). sfort adds what the program
  needs by compiler: for gfortran lines of any length and
  `-fcoarray=single`, for ifx and ifort `/Qcoarray:single`
  (`-coarray=single`), whose coarray programs need Intel MPI's run-time
  library; `-finit-local-zero` and `-fno-automatic` become ifx's
  `/Qinit:zero /Qinit:arrays` and `/Qsave`. ifx is checked by
  `run_tests.py --backend fortran --fc ifx`; flang and others get no
  options of sfort's own. The build directory is under the native modules'
  cache.
- `--keep-generated` also keeps the generated source, as `prog.sfort.f90`.
- C sources (`file.c`) given with the Fortran ones are compiled and linked
  with the program, which calls their functions through BIND(C)
  interfaces: `sfort --compile main.f90 util.c -o prog`. The C compiler is
  gcc, or the one given by `--cc name` or `SFORT_CC`; `SFORT_CC_FLAGS`
  gives its options (default `-O2`). Object files and libraries (`file.o`,
  `lib.a`, `-Ldir`, `-lname`) are linked as given. The executable is named
  after the first Fortran file. Without `--compile`, a C source is an
  error: sfort cannot call C functions when it runs a program itself.
- `sfort --c-interfaces util.c -o util_c.f90` writes those interfaces: a
  module (`util_c`, or `--module-name`) of BIND(C) interfaces to the
  functions of a C source or header file, BIND(C) derived types for its
  structures and enumerators for its enumerations. The file is
  preprocessed with the C compiler, and only its own declarations are
  read, not those of the headers it includes. `const T *` arguments become
  `intent(in)` arrays, `const char *` a C string (`character(kind=c_char)
  :: s(*)`, passed with `//c_null_char`), `void *`, pointers to structures
  the file does not define and pointer results `type(c_ptr)`, function
  pointers `type(c_funptr)`. C does not say whether a non-const pointer is
  an array or one value the function sets: such an argument becomes an
  array, with a comment beginning "check" that says what to change if it
  is one value. Variadic functions, unions and bit-fields have no
  interoperable Fortran form: they are left out, listed in a comment with
  the reason. Then `sfort --compile util_c.f90 main.f90 util.c` builds the
  program.
- Procedures and modules that nothing in the program refers to are left out
  of the generated Fortran, and so are the named constants, variables and
  derived types of a kept module that nothing kept names (not those in
  COMMON, EQUIVALENCE, NAMELIST or DATA, or BIND(C)), so that code the
  program never uses cannot keep it from compiling; and the local variables
  and named constants of the main program, procedures and BLOCK constructs
  that nothing refers to (those `-Wunused` and `-Wunused-parameter`
  report), and variables named only by DATA, with their DATA sets. A
  comment after the
  header says how many were left out; `--verbose` names them. A procedure counts as used when its name appears in code that
  is kept, including type-bound procedures, USE lists and actual arguments,
  or when a reference to a generic interface (a function, a CALL, an
  operator) resolves to it: a specific no reference selects is left out of
  its interface, and an interface left with none goes too. Where the
  specific is not known (an ASSIGNMENT(=) interface, a unit copied as
  written), every specific is kept. `--keep-unused` keeps everything.
- `--keep-goto` writes GO TO statements, arithmetic IFs and computed GO TOs
  as they are, rather than as the DO, IF and SELECT CASE constructs they
  form.
- `--keep-common` writes COMMON blocks as they are. By default a block that
  every unit lays out alike (objects of the same types and constant shapes
  and lengths, in order) becomes a module, `common_NAME`, which each unit
  uses, renaming the objects to its own names; the values BLOCK DATA gives
  them become the module's initializers. A library's blocks (no main
  program, or `--library-module`) stay COMMON, shared with its users.
- `--keep-external` writes external procedures as they are. By default they
  become the procedures of one module, named after the first file with
  `_procs` (`--module-name NAME` names it otherwise), so that every call has
  an explicit interface that gfortran checks; the units outside it USE the
  procedures they call, and their EXTERNAL statements and type
  declarations of them go. A procedure stays external where a call passes
  it arguments that only an implicit interface allows (a different number,
  type or kind, a scalar for an array other than an array element, an
  array for a scalar, a procedure for a variable or the reverse; also a
  caller passing on its own EXTERNAL dummy that way), where a
  module or a unit copied as written refers to it, or where it has an
  interface body. `--verbose` lists those it keeps external and why.
  Callers compiled apart from the translation must then USE the module,
  or the translation be made with `--keep-external` or `--interfaces`.
- A library (a file of procedures without a main program) becomes a module
  of all its procedures with `sfort --emit-fortran --keep-unused
  --module-name lib_mod lib.f90`; then `sfort --emit-fortran
  --library-module lib_mod=lib.f90 lib.f90 test.f90` writes the programs
  using it, which USE `lib_mod` for its procedures, leaving it out. The
  two can be built apart, as the library and the test program of an fpm
  package. A library that calls a subroutine its user supplies, by name
  (asa113 calls CRSWAP), needs `--allow-undefined`: the call compiles as
  one of an external procedure, declared EXTERNAL in `lib_mod`, and the
  program's procedure the library calls stays external, so the two link.
- `--interfaces` keeps the external procedures external, as written, and
  writes a module of interfaces for them instead (`<file>_interfaces`, or
  `--module-name`), which every unit calling them USEs. Their names and
  calls are unchanged, so code compiled apart (old drivers, other
  programs) still links with them, while calls in the translation are
  checked. Each interface body declares the dummies as the procedure
  does, with the named constants they use, and declares a dummy procedure
  EXTERNAL where the procedure only calls it or gives it a type. The same
  procedures get no interface as stay out of the module, and also one
  whose dummy has a bound, length or kind from a variable of its own (in
  COMMON), which an interface body cannot declare.
- `--intents=none|sure|all` chooses the INTENTs the backend gives dummy
  arguments that have none. `sure` gives INTENT(IN) to one nothing may
  change, INTENT(OUT) to one always assigned before any use, and
  INTENT(INOUT) to one every call changes. `all` (the default) also gives
  an external procedure's dummy changed only on some paths (an array
  filled in a loop, an error flag) INTENT(INOUT), unless a call in the
  translation passes it a constant, an expression or the variable of a DO
  loop running there; a caller compiled with the result that passes it a
  constant is then an error, as it is if the procedure changes it. Only
  where the files have a main program: a library's users' calls are not
  seen, so there it is `sure`. `none` adds none.
- `--procedure-interfaces=none|passed|all|functions` chooses the dummy procedures
  declared `procedure(name)` with an abstract interface rather than
  EXTERNAL, which lets a procedure with one be PURE. `passed` (the
  default) gives one to a dummy the translation passes only its own
  procedures, alike, called as they are declared; the interface is made
  from them, and a caller outside the translation must pass a procedure
  that matches it. `all` also gives one to a dummy nothing in the
  translation reaches (a library's entry point), PURE and assumed from how
  it is called: the procedures its users pass must then be PURE, have an
  explicit interface, and match it, INTENTs included. `functions` (for a
  library) gives one to such a dummy that is not PURE: a function's
  arguments INTENT(IN), a subroutine's IN where what the library passes
  cannot change, else INOUT; CHARACTER arguments of the constant length
  the calls pass (`character(len=1)`); arrays only where every call passes
  a whole explicit-shape array whose bounds are passed too (`a2(a1)` for
  `x(n)`), since the procedure a user passes may declare it `x(2)` and an
  interface must give its shape. Others keep EXTERNAL. With
  `--callback-shape=assumed`, an array passed without its bounds
  (`call f(t, y, dy)` with `y(n)`) is assumed shape in the interface,
  `y(:)`, and the program's procedures passed to it declare theirs so: the
  library's users must then write theirs that way too. It is not done
  where the library passes the dummy on to another without the same
  interface, since a procedure taking assumed-shape arrays must not be
  called through an implicit one. `none` keeps EXTERNAL.
- Each translated program, module and external procedure has `implicit
  none (type, external)` (F2018), including a unit that relied on sfort's
  default of no implicit typing in free form, and declares EXTERNAL each
  procedure it calls that has no interface there (one kept external, one
  outside the translation, a dummy procedure without an abstract
  interface), so that a misspelled procedure name in the translation, or
  in later changes to it, is a compile-time error. The exception is a
  procedure that references a dummy function: gfortran wrongly rejects
  that under IMPLICIT NONE (EXTERNAL) (see
  [docs/compiler-bugs.md](docs/compiler-bugs.md)), so it gets plain
  `implicit none`. `--implicit-none=type` writes plain `implicit none`
  everywhere, for compilers without F2018.
- The generated source is tidied as a person would write it:
  - modules are PRIVATE by default, with PUBLIC for what other units need:
    for a module of the source everything it declares or imports by USE
    ONLY (not a module with a USE without ONLY, whose names cannot be
    listed); for the modules sfort makes (of procedures, of COMMON, of
    interfaces) the names other units' USE statements take, or, for the
    procedures of a library (`--keep-unused`), all. `--no-private` leaves
    them PUBLIC by default;
  - IMPLICIT NONE is written once in the module of procedures, not in each;
  - declarations of the same type and attributes are joined, up to 100
    columns, also with others between them where the later one refers to
    nothing declared between; not across a comment, nor where one has a
    comment on its line, nor a type's components;
  - a procedure's dummy arguments are declared first, in the order of the
    argument list, after what their declarations refer to (`n` before
    `a(n)`, a named constant used in a bound); the comments describing
    the procedure come before all its declarations;
  - named constants that several procedures and programs define alike
    (name, type, attributes and value, the value naming only intrinsics
    and `dp`) are listed by `--verbose`, with each definition and where it
    is; with `--share-constants` each is defined once, in a module
    `sfort_constants` those units USE (for a name defined several ways, the
    definition most units have);
  - a variable or named constant of a program or procedure with the name
    of an intrinsic function (`sum`, `index`, `max`), which hides it, is
    listed by `--verbose`; with `--rename-intrinsic-names` it is renamed
    `sum_` (not a type keyword such as `real` or `kind`, a name in
    EXTERNAL, INTRINSIC or NAMELIST, one the unit writes as `name=` inside
    parentheses, such as a READ's `size=`, nor a dummy of a library);
  - a function without RESULT gets one, `function f(x) result(f_res)`
    (`f_res2` if the source has `f_res`), its name as the result renamed
    in its body, the type of its prefix declared after the dummies on a
    line of its own; a RESULT of the source keeps its name.
    `--keep-function-results` leaves functions as written;
  - a RETURN just before END is left out;
  - three or more assignments to consecutive elements of an array become
    one assignment to the section, `a(1:3) = 0` or
    `a(1:3) = [x, y, z]` (converted to the array's type and kind), where
    that does the same: no value refers to the array or calls a procedure
    of the program, no comment is among them, and nothing branches to a
    later one. `--keep-element-assignments` writes them one by one;
  - `.not.` of a relation is written as the opposite relation where that
    is exact: `.not. (x == y)` as `x /= y`, and `<`, `<=`, `>`, `>=` of
    INTEGER or CHARACTER (not REAL, where a NaN makes both false), with
    De Morgan's laws for a whole condition of such relations;
  - a REAL constant starting with its decimal point gets a 0: `.123` as
    `0.123`; a DOUBLE PRECISION one has the kind `dp`: `1.5d-3` as
    `1.5e-3_dp`, and `kind(1d0)` is `dp` (not in a unit with a `dp` of its
    own); where the source names the kind itself, such as
    `rk = kind(1.0d+00)` or `wp = real64`, that name: `1.0d+00` as
    `1.0_rk` (the definition `kind(1.0d+00)` as written);
  - specific names of intrinsics, obsolescent, are written as their
    generics: `float(i)` as `real(i)`, `dsqrt` as `sqrt`, `amax1` as `max`,
    `amax0(i, j)` as `real(max(i, j))`; `--keep-specific-names` keeps them;
  - a signed operand after a relational or logical operator has no
    parentheses: `x < -37.0`;
  - a product at the top of a statement's expression with a factor in
    parentheses or a function reference has blanks around its `*` and `/`,
    `r = b * (1.0 + gam1(b)) * exp(b*log(z))`; products of names and
    numbers, products inside a sum, an argument or a subscript, and a
    relation's operands stay tight (`--tight-products`: all tight);
  - with `--newunit`, a free-unit search (a subroutine that sets its
    argument from an INQUIRE (UNIT=, OPENED=) loop, as Burkardt's
    `get_unit`) called just to open a file is left out, and the OPEN given
    `newunit=`: `open (newunit=iunit, file=name)`; not where the unit's
    value is used before the OPEN. A search no longer called is left out;
  - an IF construct with no ELSE whose body is one statement, written or
    made from `IF (c) GO TO`, becomes an IF statement, `if (n == 0) return`,
    where it fits on a line (`--keep-if-constructs` to not); not when the
    body has a comment line, another IF statement or a construct;
  - successive IF constructs with no ELSE that test the same condition,
    which nothing in the procedure changes (dummies that are INTENT(IN) or
    that nothing changes, constants and intrinsics), become one IF
    construct of their blocks (`-Wrepeated-if` reports them in the source);
  - a relation with a literal on the left, `0.0d0 < m`, is turned round,
    `m > 0.0_dp`, except in a range, `0.0 < t .and. t < 1.0`
    (`--keep-relations` to not);
  - with `--assumed-shape`, an explicit-shape dummy of rank 1, `x(n)`,
    becomes `x(:)` where every call in the program passes an array of rank 1
    (not an element) and the procedure uses only its elements and bounded
    sections (`-Wcould-be-assumed-shape` reports them in the source);
  - with `--assumed-shape-wrappers`, a module `<module>_as` follows the
    module of procedures (a library's too), changing nothing in it: for
    `total(n, x, s)` with `x(n)`, a wrapper `total_as(x, s)` taking `x(:)`
    and calling `total(size(x), x, s)`, and a generic interface `total` of
    both forms, so that new code can `use <module>_as` and write
    `call total(x, s)`; arrays of rank 2 with a leading dimension too, and
    arrays sharing a bound are checked to agree in size;
  - a constant format in a WRITE, PRINT or READ has adjacent alike data edit
    descriptors joined under one repeat count, `'(i6,f8.3,f8.3)'` as
    `'(i6,2f8.3)'`; for output whose items each take one descriptor, the
    descriptors output stops before are left out, so three reals written
    with `'(i6,4f20.10)'` get `'(i6, 3f20.10)'`; each comma is followed by
    a blank, `'(2x, a30, g15.6, i8)'`;
  - a statement function (obsolescent) becomes an internal function of
    its unit, PURE unless it calls a procedure in a unit that is not, its
    dummies INTENT(IN); its declarations in the unit go, and so do its
    dummies' where the unit uses those names for nothing else. Not in an
    internal procedure, which cannot have internal procedures
    (`--keep-statement-functions` keeps them all);
  - `--error-stop` writes a STOP outside the main program as ERROR STOP
    (F2008), which ends the program as an error (a nonzero exit status) and
    may be in a pure procedure (F2018). The constant text a PRINT or WRITE
    to the standard output writes just before a STOP without a code
    becomes its code, `error stop 'singular matrix'`, so that such a
    procedure may be found pure; `--verbose` lists each STOP changed, for
    the user to check that none is a normal end;
  - `--simple=comment` adds `! could be simple` to the first statement of
    each external procedure that could be SIMPLE (F2023): pure, using no
    variable of a module, host or COMMON (named constants it may), and
    calling only simple procedures. No compiler accepts SIMPLE yet (ifx
    2025 and gfortran reject it); `--verbose` says why others could not
    be, as `it uses the COMMON variable c`;
  - `--no-comments` leaves out the source's comments, whole lines and
    trailing ones, but not directives such as `!$omp` and `!dir$`;
  - with `--sentence-case-comments`, a comment in capitals only is written
    in sentence case (`! The number of terms.`), a sentence going on across
    the lines of a paragraph; names and acronyms lose their capitals too;
  - a comment line of only `!` (an F77 `C` line), or with no letter or
    digit (`!--------`), becomes a blank line between two paragraphs of
    comments, and is left out elsewhere; `--keep-rule-comments` keeps the
    second kind.
- The kind of DOUBLE PRECISION is written `dp`, a named constant
  `kind(1.0d0)` of a module `sfort_kinds` the generated source starts
  with: DOUBLE PRECISION, REAL*8 and REAL(8) become `real(kind=dp)`,
  DOUBLE COMPLEX and COMPLEX*16 `complex(kind=dp)`, DBLE(x)
  `real(x, kind=dp)` and DCMPLX(x, y) `cmplx(x, y, kind=dp)` (REAL(8) is
  taken to be DOUBLE PRECISION, as it is in gfortran and ifx). A unit that
  has its own `dp` gets `sfort_dp`; a kind constant the source already has
  (such as `wp = kind(1.0d0)`) is used as is. Literals such as `1.0d0`
  stay. `--double-precision=keep` writes them as the source does.
- `--elemental` (or `--elemental=pure`) declares PURE ELEMENTAL each
  external procedure that is PURE and may be ELEMENTAL, so that it can be
  called on whole arrays; `--elemental=impure` also declares IMPURE
  ELEMENTAL those that are not PURE. A procedure qualifies when its
  dummies and result are scalars (not POINTER or ALLOCATABLE, no dummy
  procedures), no dummy is in a bound or length of its declarations, it is
  not recursive, and every reference to it passes scalars and calls it
  (an elemental procedure cannot be an actual argument). Only in the
  module of procedures (not with `--interfaces` or for procedures kept
  external), since an elemental procedure needs an explicit interface.
  Off by default: ELEMENTAL keeps later code from passing the procedure
  as an argument. `--verbose` gives the reason for each left out.
- `--no-pure` declares no procedure PURE that is not so in the source. By
  default an external procedure is declared PURE where it may be: its
  dummies have INTENT (declared or inferred; a function's all IN) and none
  is a procedure; it saves nothing (DATA that becomes named constants is
  fine); it defines no COMMON or module variable; it does no external I/O,
  STOP or pointer work and has no internal procedures; and every procedure
  it calls is pure, with an explicit interface where it is called (so, with
  `--keep-external`, only procedures that call none of the file's).
  `--verbose` says what keeps each of the others from being PURE.
- `--specifics` writes each reference to a generic procedure or operator of a
  module as a reference to the specific procedure it resolves to:
  `halve(7)` becomes `half_int(7)`, `.twice. 4` becomes `twice_int(4)`,
  `a + b` becomes `add_vec(a, b)`. The specifics referenced from outside
  their module are made PUBLIC there and added to USE ONLY lists, and a
  generic interface with no reference left is omitted. A reference stays
  generic where the unit reaches the generic only through another module,
  the generic has specifics of another module, or the specific is not known
  (ASSIGNMENT(=), units copied as written); its interface is then kept. A
  specific made PUBLIC can clash with a name of a unit that USEs its module
  without ONLY.
- The comments of the source are kept: whole-line comments (and directives
  such as `!$omp`) before the statement they precede, trailing comments at the
  end of their statement's first line. A comment between continuation lines
  moves after its statement, and one on an END line (`end if ! ...`) is lost.
- `--verbose` lists the units (main program, procedures, modules) that were
  translated, and those copied as written, with the reason.

Some features gfortran lacks, or gets wrong, are translated into Fortran it
handles, so `sfort --compile` builds programs that gfortran cannot:

- enumeration types (F2023: `enumeration type`, `next`, `previous`, `huge`,
  `int`, comparisons, SELECT CASE), as derived types with generic
  procedures in a generated module;
- VALUE arrays (F2008), which gfortran rejects, as INTENT(IN) dummies with
  local copies;
- structure constructors given an unallocated ALLOCATABLE variable for an
  ALLOCATABLE component (where gfortran and ifx crash), as the constructor
  without it and an assignment if it is allocated;
- parameterized derived types (on which gfortran 17 often crashes), as one
  ordinary derived type per set of parameter values (`matrix_8_2_3`), with
  the values in place of the parameters.

The backend translates most of what sfort supports, including modules,
derived types, generic interfaces and defined operators, ALLOCATABLE and
POINTER variables, DO CONCURRENT, FORALL and BLOCK. A unit with something it
does not translate yet (type-bound procedures, interface bodies,
IEEE_ARITHMETIC, ...) is copied from the source text as
written, so every program sfort accepts can be compiled. This is the first
step towards a compiler: the generated code runs at gfortran's speed, and
the same typed tree is meant to feed C or LLVM backends later
([docs/backend-options.md](docs/backend-options.md)).

Old code comes out modernized: names typed implicitly (by IMPLICIT
statements, `--implicit-typing` or a file in fixed form) are declared, each
unit gets `implicit none`, IMPLICIT statements go, statement functions keep
their form with their names declared, a variable DATA initializes and
nothing changes becomes a named constant (with `--named-constants`, so does
one an initializer or an assignment at the start of the executable part
gives a constant value), and GO TOs that form loops and
branches become DO, IF and SELECT CASE constructs (`--keep-goto` keeps
them as written), COMMON blocks laid out alike in every unit become
modules (`--keep-common` keeps them), external procedures become the
procedures of one module (`--keep-external` keeps them), dummy arguments that nothing
changes are declared INTENT(IN), those always assigned before any use
INTENT(OUT), and those every call changes INTENT(INOUT). With fixed-form input, `sfort --emit-fortran old.f`
writes free-form Fortran; from
[examples/showcase/07_fortran77.f](examples/showcase/07_fortran77.f):

```fortran
      DIMENSION X(5)
      DATA X /1.0, 4.0, 9.0, 16.0, 25.0/
      ...
      IF (TOTAL - 20.0) 20, 30, 40
   20 WRITE (*, *) 'BELOW 20'
      GO TO 50
   30 WRITE (*, *) 'EXACTLY 20'
      GO TO 50
   40 WRITE (*, *) 'ABOVE 20'
   50 GO TO (60, 70), K
   60 WRITE (*, *) 'FIRST BRANCH'
      STOP
   70 WRITE (*, *) 'SECOND BRANCH'
      END
```

becomes

```fortran
    real, parameter :: x(5) = [1.0, 4.0, 9.0, 16.0, 25.0]
    ...
    if (total - 20.0 < 0) then
        write (*, *) 'BELOW 20'
    else if (total - 20.0 == 0) then
        write (*, *) 'EXACTLY 20'
    else
        write (*, *) 'ABOVE 20'
    end if
    select case (k)
    case default
        write (*, *) 'FIRST BRANCH'
        stop
    case (2)
        write (*, *) 'SECOND BRANCH'
    end select
end program legacy
```

## Modules compiled by gfortran

A program (or the REPL) can use a module of which there is only the module
file gfortran wrote (`name.mod`, format versions 15 and 16) and the compiled
code: give the module file's directory with `-I`, and the object or library
file (`-L`/`-l`, or the file):

```sh
sfort -I c:\stdlib\include main.f90 c:\stdlib\lib\libstdlib.a
sfort -I c:\stdlib\include c:\stdlib\lib\libstdlib.a       # the REPL, with stdlib
```

sfort reads the module file (gzip-compressed S-expressions) into a stub
module: its named constants with their values, its derived types, its
generic interfaces and the interfaces of its procedures, which type checking
and generic resolution use as for any module. Calls go, as for native
modules, through wrappers in a library that uses the real module and links
the object files; the library holds the wrappers of the procedures the
program calls, and is built once and cached. With `--compile`, gfortran
compiles the program against the real module and links the files directly.
With an ONLY list, the stub has only the names it gives, which keeps a big
module such as stdlib's quick to read.

For now a procedure can be called with arguments of the types native calls
take (INTEGER, REAL, COMPLEX and LOGICAL scalars and arrays, OPTIONAL ones);
one with CHARACTER, derived-type, ALLOCATABLE or POINTER arguments, or an
ALLOCATABLE result, is a run-time error when called. That is already about
45% of stdlib's procedures (`mean`, `var`, `median`, `linspace`, `sort`, ...).
Module variables are not reachable yet.

## Native modules

A module marked with a `!$sfort native` comment is compiled by gfortran into a
shared library, and sfort calls its procedures there instead of interpreting
them. gfortran treats the directive as a comment, so the file stays an
ordinary Fortran program.

```fortran
!$sfort native
module kernels
    implicit none
contains
    function poly_mean(n) result(r)
        integer, intent(in) :: n
        real(kind(1d0)) :: r
        ...
    end function poly_mean
end module kernels
```

How it works:
- The library is built on the first run and cached by a hash of its source,
  in `sfort_native` under the temporary directory, or in `SFORT_CACHE` if
  that is set. The first run takes about a second longer; later runs load
  the cached library.
- `SFORT_NATIVE_FC` sets the compiler (default `gfortran`) and
  `SFORT_NATIVE_FLAGS` its options (default `-O2 -ffp-contract=off`:
  without fused multiply-adds, which ARM processors would use, so that
  results equal gfortran's at `-O0`).
- `--verbose` reports on standard error the gfortran command run, or the
  cached library used.
- `--no-native` ignores the directives, so the same file runs fully
  interpreted. This is for comparing speed, or for having sfort's checks
  inside the module while debugging.
- The modules defined earlier in the file are compiled into the library too,
  so the native module may use them.
- A native procedure runs at compiled speed. For example, the
  `scalar_poly_loop` benchmark takes 1.0 s as a native function and 7.7 s
  interpreted.
- Results are those of the gfortran-compiled code.

What a native procedure may take, for now:
- INTEGER, REAL, COMPLEX and LOGICAL arguments of any kind, scalar or array
  of any rank (assumed-shape, explicit-shape or assumed-size), including
  OPTIONAL ones.
- A result that is a scalar of one of those types or an explicit-shape
  array.
- Calling a procedure whose interface is not supported (CHARACTER, derived
  type, ALLOCATABLE or POINTER arguments, procedure arguments) is a run-time
  error. Such procedures may still be used inside the module.

Limits:
- sfort does not check the native code itself; it checks only at each call.
  An INTENT(IN) argument must be defined, and afterwards the other arguments
  are defined.
- A native module cannot have variables, since the library would keep its
  own copy.
- The library has its own Fortran run-time state: its own random number
  generator and its own open units. Its output to standard output still
  appears in order.
- sfort parses the module's declarations but not its executable statements,
  so those may use any feature gfortran supports.
- Native modules are not available in the REPL yet.

## What is supported

- A main program, with or without a `program` statement.
- INCLUDE lines, `include 'file'`, nested to any depth. The file is looked
  for in the directory of the file that includes it, then in that of the
  source file given to sfort (where gfortran looks), then in the current
  directory. Messages name the included file and its line.
- The C preprocessor, as gfortran runs it: files named `.F90` (or `.F` and
  gfortran's other preprocessed suffixes), or every file with `-cpp`, go
  through `#if`/`#ifdef`/`#elif`/`#else`/`#endif`, `#define` and `#undef`
  (macros with and without arguments), `#include`, `#error` and `#warning`;
  `-DNAME[=VALUE]`, `-UNAME` and `-Idir` work as in gfortran. `__GFORTRAN__`
  and `__SFORT__` are defined. Line numbers in messages stay those of the
  file. As in gfortran, a file named by a Fortran INCLUDE line is not
  preprocessed (sfort reports a `#` line in it rather than ignoring it).
  `#line` sets the line and file that messages, `__LINE__`, `__FILE__` and
  SOURCE_LINE give; `/* */` comments in directives are removed; `#include
  NAME` takes the file name a macro gives.
- With `-std=f2028`, the preprocessor of the Fortran 2028 drafts (J3 papers
  25-142r2 and 25-176r3) instead, for every file: macros replaced as C 2023
  does it (rescanning, a macro not replaced in its own replacement), `#` making
  a Fortran character literal, `##`, variadic macros with `__VA_ARGS__` and
  `__VA_OPT__`, commas in `[ ]` and `{ }` not separating arguments, macro
  calls continued with `&` (their comments removed), INCLUDE files
  preprocessed with the same macros, `__STDF__` defined as 1, `>>` a logical
  shift. A macro redefined differently, `#undef` of a predefined macro, a
  character constant in `#if` and `#pragma STDF` are errors. Fixed form
  keeps gfortran's way, as the papers leave it to the processor.
- ISO_C_BINDING: the kinds of the C types (`real(c_double)`,
  `integer(c_int)`, ... with gfortran's values on the system), the special
  characters (`c_null_char`, ...) and `c_sizeof`, `logical(c_bool)`; `bind(c)` and
  `bind(c, name=...)` on types, variables and procedures. C functions can
  be called only from an executable built with `--compile`, which compiles
  C sources given with the program; sfort cannot call them when it runs a
  program itself.
- LOGICAL of kinds 1, 2, 4 and 8, with literals such as `.true._1`; an
  operation on two kinds gives the larger, as in gfortran.
- Standard conformance: `-std=f90`, `f95`, `f2003`, `f2008`, `f2018`,
  `f2023` or `f2028` (the draft of Fortran 2028, whose PROCEDURE_NAME,
  SOURCE_FILE and SOURCE_LINE of ISO_FORTRAN_ENV sfort has) makes a feature
  of a later standard an error ("DO CONCURRENT is
  Fortran 2008, not allowed with -std=f2003"), as it makes extensions
  (REAL*8, DOUBLE COMPLEX) and features deleted by then (the arithmetic IF
  from Fortran 2018), and obsolescent ones warnings; lines longer than 132
  characters (10000 from Fortran 2023) are errors too. The checks cover
  statements and constructs, attributes, intrinsic procedures and modules,
  I/O specifiers, edit descriptors in constant formats, array constructors in
  [ ], deferred length, assumed rank, conditional expressions, ALLOCATABLE
  dummies and components, structure constructors with keywords, and more;
  not yet every rule of each standard. Without `-std` (or with
  `-std=legacy`) nothing is checked; `-std=legacy` also gives gfortran
  `-std=legacy` when `--compile` builds the translation, in which every unit
  is in one file, so that gfortran accepts arguments that old code passes
  across units without matching their dummies. `tools/std_compare.py` compares the
  verdicts with `gfortran -std=...` over the test programs.
- Fixed source form (FORTRAN 77): files named `.f`, `.for`, `.ftn`, `.f77`
  or `.fpp` (`.F` and the like are preprocessed first), or any file with
  `-ffixed-form`; `-ffixed-line-length-n` (72 by default, or `none`). Comment
  lines, labels, continuation lines (also inside strings and tokens) and
  tab-format lines are read as gfortran reads them; text past the line
  length is ignored. Program units in fixed-form files have implicit typing
  by default, as old code needs (IMPLICIT NONE still applies). Blanks are
  significant, as in free form, so code written `DO10I=1,N` or with blanks
  inside names is not supported; blanks between the digits of a number
  (`.70710 67811 86547 D0`) are ignored. `--dep` finds the modules of fixed-form
  files, not yet their external procedures.
- From FORTRAN 77 and old code: IMPLICIT statements, such as
  `implicit double precision (a-h, o-z)`, which give implicit typing to
  their scope (and the procedures inside it) without `--implicit-typing`;
  sized types (`real*8`, `integer*4`, `complex*16`, `logical*1`, also as
  function types); statement functions (`f(x) = x**2 + 1`, not CHARACTER).
- `implicit none` is the default: every variable must be declared, and the
  error for an undeclared one says so. `--implicit-typing` restores the
  classic rule (I–N integer, otherwise REAL) for scopes without
  `implicit none`. `implicit none (type, external)` is also accepted: `()`
  and `(type)` mean `implicit none`, and with `(external)` an external
  procedure must be declared (`external`, its type, or an interface block)
  before it is called; `(external)` alone leaves the typing rule as it was.
- Scalar `integer`, `integer(8)`, `real`, `real(8)`, `double precision`,
  `complex`, `complex(8)`, `double complex` and `logical` variables, with
  kind selectors given by constant expressions
  (`kind(1.0d0)`, `selected_real_kind(15)`, named constants), PARAMETER
  constants and initializers.
- Attribute statements: `dimension a(n)`, `allocatable :: b(:)`,
  `parameter (n = 10, pi = 3.14159)`, `save` (alone, for every local, or with
  a list), `intent(in) :: x`, `optional`, `target` and `intrinsic`. They may
  come before or after the type declaration and are merged into it, so
  `real :: x` followed by `dimension x(n)` declares an array whose shape uses
  constants defined in between.
- DATA statements: `data i, j /1, 2/, x /3*0.5/`, `data counts /n*0/`,
  `data (grid(k, k), k = 1, 3) /3*1.0/`, for scalars, whole arrays, array
  elements with constant subscripts and implied-DO lists, also in procedures
  (where the variables keep their values, as with SAVE) and among the
  executable statements. Elements not given a value are zero, as in gfortran.
- Expressions with full Fortran precedence and mixed-kind rules: arithmetic,
  `**` (integer, real-to-integer and real powers), relational operators in both
  spellings, `.not.`, `.and.`, `.or.`, `.eqv.`, `.neqv.`. Literals with
  `d` exponents and kind suffixes such as `1.0_dp` and `7_8`.
- Assignment, block IF / ELSE IF / ELSE, logical IF, counted DO (with any step,
  including zero-trip and negative), DO WHILE, bare DO, EXIT, CYCLE,
  CONTINUE, STOP and ERROR STOP with codes or messages.
- Construct names on IF, DO, SELECT CASE, SELECT TYPE, BLOCK and ASSOCIATE
  constructs (`check: if (...) then` ... `end if check`). `exit name` leaves
  any of them; an unnamed EXIT leaves the innermost DO loop, and CYCLE
  needs a DO.
- BLOCK constructs with their own declarations (which may shadow outer
  names; locals are undefined on each entry and allocatable ones are
  deallocated on leaving), and ASSOCIATE: a name for a variable or component
  is an alias; for an array element, section or substring it is a copy made
  with the subscripts evaluated on entry and copied back on leaving; for an
  expression it is a value that cannot be changed.
- Statement labels: labeled DO loops (`do 10 i = 1, n` ... `10 continue`,
  ending on any statement, loops sharing one terminal statement, and
  `10 end do`), `go to 10`, computed `go to (10, 20, 30) k`, arithmetic
  `if (x) 10, 20, 30`, labels on END DO (which continues the loop), END IF,
  END SELECT and END, and `end=`, `err=` and `eor=` in READ and WRITE. A
  branch into a DO, IF or SELECT CASE block from outside it is an error, as
  the standard says.
- SELECT CASE on INTEGER, CHARACTER or LOGICAL expressions, with values,
  ranges (`lo:hi`, `:hi`, `lo:`), lists and CASE DEFAULT.
  Case values must be constants, and overlapping cases are reported at
  compile time.
- `print *` and `write (*,*)`, laid out exactly as gfortran's list-directed
  output, and formatted output with the format as a string:
  `print "(2f8.4)", x, y`, `write (*, '(a, i0)') 'n = ', n`. Data edits
  `I B O Z F E EN ES D G L A` (including `I0`, `F0.d`, `G0`), strings, `X`,
  `T`, `TL`, `TR`, `/`, `:`, `kP`, `S`, `SP`, `SS`, rounding (`RN`, `RZ`, ...)
  and decimal (`DC`, `DP`) modes, repeat counts, nested groups, `*(...)` and
  format reversion. Output matches gfortran byte for byte. Formats are checked
  at compile time; an item whose type does not suit its edit is a runtime
  error.
- FORMAT statements, referred to by label: `write (*, 10) n`, `print 10, x`,
  `read (line, fmt=20) a, b` with `10 format ('n = ', i0)`. A FORMAT may come
  before or after the statements that use it, and its labels are local to
  its procedure. Hollerith constants (`5Hhello`) are not supported.
- Numeric intrinsics: `abs`, `mod`, `modulo`, `sign`, `dim`, `dprod`, `min`,
  `max`, `sqrt`, `exp`, `log`, `log10`, `sin`, `cos`, `tan`, `asin`, `acos`,
  `atan` (one or two arguments), `atan2`, `sinh`, `cosh`, `tanh`, `asinh`,
  `acosh`, `atanh`, `erf`, `erfc`, `erfc_scaled`, `gamma`, `log_gamma`,
  `hypot`, `bessel_j0`, `bessel_j1`, `bessel_jn`, `bessel_y0`, `bessel_y1`,
  `bessel_yn`, `aint`, `anint`, `int`, `nint`, `floor`, `ceiling`, `real`,
  `dble`, `float`, `sngl`, and the specific names of older code (`iabs`,
  `dsqrt`, `amax1`, `idnint`, ...), each for its own argument type.
- The floating-point model: `fraction`, `exponent`, `scale`, `set_exponent`,
  `nearest`, `spacing`, `rrspacing`; and the inquiries `huge`, `tiny`,
  `epsilon`, `digits`, `precision`, `range`, `radix`, `maxexponent`,
  `minexponent`, `bit_size`, `kind`, `selected_int_kind` and
  `selected_real_kind`.
- Bit intrinsics: `iand`, `ior`, `ieor`, `not`, `btest`, `ibset`, `ibclr`,
  `ibits`, `ishft`, `ishftc`, `shiftl`, `shiftr`, `shifta`, `dshiftl`,
  `dshiftr`, `maskl`, `maskr`, `merge_bits`, `popcnt`, `poppar`, `leadz`,
  `trailz`, `bge`, `bgt`, `ble`, `blt`, and the subroutine `mvbits`, on both
  INTEGER kinds. A shift or bit position out of range is a run-time error.
- With constant arguments, as in `erf(0.5d0)`, gfortran computes some
  functions while compiling, correctly rounded, where sfort calls the run-time
  library as compiled code does for variables; the last digit can differ.
- CALL of the intrinsic subroutines `random_number`, `random_seed` (with
  `size=`, `put=` or `get=`), `cpu_time`, `system_clock` and
  `date_and_time`, with arguments given by position or keyword. They call the
  host compiler's own routines, so a seed given with `put=` produces the same
  numbers as in gfortran. Without one, gfortran seeds its generator
  differently on each run, so random values are not reproducible, under sfort
  or under gfortran.
- The command line and environment: `command_argument_count()`,
  `get_command_argument`, `get_command`, `get_environment_variable`, the GNU
  extension `getcwd`, and `execute_command_line` (which always waits for the
  command). The program's arguments are those after `--` on sfort's command
  line, and its name (argument 0) is that of the first source file. The GNU
  extension `isnan` is also supported.

### Arrays

- Arrays of any rank up to 15: explicit shape with constant bounds
  (`x(n)`, `a(0:n, 3)`, the `dimension` attribute) and `allocatable`
  arrays with `allocate`, `deallocate` (both with `stat=`) and `allocated`.
- Elements, sections with triplets (`x(2:n:2)`, `a(:, j)`) and vector
  subscripts (`x([1, 5, 3])`), in expressions and as assignment targets.
- Whole-array expressions with scalars broadcast, and the elemental
  intrinsics above applied to arrays. Assignment to an allocatable array
  allocates or reallocates it to the shape of the value.
- Array constructors `[...]` and `(/ ... /)`, with implied-DO and type
  specifications such as `[real(8) :: 1, 2]` and `[integer ::]`.
- PARAMETER arrays, including implied shape (`p(*) = [...]`), and initialized
  arrays. Their values are computed at compile time, so they can be used in
  constant expressions, as in `size(p)` or `p(2)`.
- `print` of arrays and of implied-DO lists such as `(x(i), i = 1, n)`.
- Array intrinsics: `size`, `lbound`, `ubound`, `shape`, `sum`, `product`,
  `maxval`, `minval` (with `dim` and `mask`), `count`, `any`, `all` (with
  `dim`), `maxloc`, `minloc`, `findloc` (with `mask` and `back`, and `dim`
  for rank 1), `dot_product`, `matmul`, `transpose`, `reshape`, `merge`,
  `pack` (with `vector`), `unpack`, `spread`, `cshift` and `eoshift` (with a
  scalar shift). `norm2` (with or without `dim`), computed as gfortran
  computes it, so results agree to the last bit.
- `transfer` (with `size`), of INTEGER, REAL, COMPLEX, LOGICAL and CHARACTER
  values: the bytes are those gfortran's compiled code would hold, so bit
  patterns and round trips match it. Not of derived types yet.
- BOZ literal constants (`z'ff'`, `b'101'`, `o'17'`) as DATA values for
  INTEGER variables, as arguments of `int`, `real`, `dble` and `cmplx`,
  whose results have the constant's bits, and as arguments of `iand`, `ior`,
  `ieor`, `bge`, `bgt`, `ble`, `blt`, `dshiftl`, `dshiftr` and `merge_bits`,
  where they take the kind of the other argument.
- The VOLATILE and CONTIGUOUS attributes and statements, with the standard's
  checks (both have no effect on how sfort runs a program), and
  `is_contiguous`, which gives gfortran's answers, also for assumed-shape
  dummies whose actual arguments were sections with strides.
- `enum, bind(c)` ... `end enum` with `enumerator` statements, whose
  enumerators are INTEGER named constants, and Fortran 2023 enumeration
  types (`enumeration type :: colour`), with their constructor, comparisons,
  INT, HUGE, NEXT, PREVIOUS, SELECT CASE and formatted I/O.
- The intrinsic module IEEE_ARITHMETIC: `ieee_value`, `ieee_class` and the
  `ieee_class_type` constants (compared with `==` and `/=`), `ieee_is_nan`,
  `ieee_is_finite`, `ieee_is_negative`, `ieee_is_normal`, `ieee_signbit`,
  `ieee_unordered`, `ieee_copy_sign`, `ieee_next_after`, `ieee_logb`,
  `ieee_scalb`, `ieee_rem`, `ieee_rint`, `ieee_fma`, `ieee_max_num` and
  `ieee_min_num` (and their `_mag` forms), Fortran 2023's `ieee_max`,
  `ieee_min`, `ieee_max_mag` and `ieee_min_mag`, the `ieee_quiet_*` and
  `ieee_signaling_*` comparisons, the `ieee_support_*` inquiries and
  `ieee_selected_real_kind`, elemental where the standard says so, with
  gfortran's results (the VM computes them with gfortran's own module).
  Not yet: rounding and underflow modes, and IEEE_EXCEPTIONS.
- Derived types without components (`type :: t; end type t`), for example
  as base types with type-bound procedures.
- `storage_size` of intrinsic types, CHARACTER values and derived types
  (laid out as gfortran lays them out: components in order at multiples of
  their alignment), with `kind`; not of types with ALLOCATABLE or POINTER
  components. `merge` (with a scalar mask) and `pack` also take
  structures.
- WHERE statements and constructs with ELSEWHERE (mask) and ELSEWHERE; each
  mask is evaluated once, before the assignments it controls.
- FORALL statements and constructs (`forall (i = 1:n, j = 1:m, mask) ...`),
  with strides, masks, nested FORALL and construct names. Each assignment is
  done for all index values, with every value computed before any is
  assigned (or, when the right side uses its target only as the element
  being assigned, as in `x(i)%c = f(x(i)%c)`, element by element). The
  index variables are local to the FORALL, and the header may give their
  type (`forall (integer(8) :: i = 1:n)`). Not yet: an
  assignment to an array section that its right side also uses, and WHERE
  or pointer assignment inside a FORALL.
- DO CONCURRENT (`do concurrent (integer :: i = 1:n, j = 1:m, mask)`),
  with the locality specifiers LOCAL, LOCAL_INIT, SHARED, DEFAULT (NONE)
  and REDUCE (`reduce(+: s)`, and `*`, `.and.`, `.or.`, `.eqv.`, `.neqv.`,
  `max`, `min`, `iand`, `ior`, `ieor`). Iterations run in order, as gfortran
  runs them without OpenMP, so results agree; the indices are local to the
  construct, the bounds are evaluated once, and a LOCAL variable is new and
  undefined in every iteration. The standard's restrictions are checked:
  no RETURN, STOP, or EXIT or GO TO out of the construct, no impure
  procedure references, and every variable named under DEFAULT (NONE).
  Not yet: LOCAL arrays of derived type, and in a main program LOCAL arrays
  and CHARACTER variables without constant bounds and length.
- `random_number` fills an array, an element or a section.

### Derived types

- Type definitions in modules, programs and procedures, with components of
  intrinsic type (including CHARACTER of constant length), constant-shape
  array components, components of other derived types, and constant default
  values. `public` and `private` apply to type names.
- PRIVATE components (`integer, private :: n`, or a `private` statement
  among the components, with `public` ones excepted), usable only in the
  module that defines the type: outside it, referring to one, giving one in
  a structure constructor, or reading or writing an object that has one is
  an error, as in gfortran. A `sequence` statement is accepted.
- Derived-type PARAMETERs and variables with initial values, such as
  `type(point), parameter :: origin = point(0.0, 0.0)` and
  `type(label), save :: tag = label('start', 1)`: structure constructors of
  constant expressions, nested constructors and default values. As for any
  variable, an initial value implies SAVE. Not yet for arrays of derived
  type or for extended types.
- Scalars and arrays of derived type, including allocatable arrays;
  component references at any depth (`tri%v(2)%x`, `pts(:)%x`, `p%name(1:3)`),
  which work wherever a variable does, including array expressions such as
  `sum(ps%mass * ps%pos(1))`.
- Structure assignment, structure constructors with keyword components and
  defaults (`point(y=1.0, x=0.0)`), structure arguments (all intents, scalars
  and assumed-shape arrays) and function results, PRINT and READ of a
  structure.

- Array constructors of structures in assignments to rank-1 arrays:
  `w = [vec2(1., 0.), vec2(0., 2.)]`, with implied DOs and whole arrays as
  items, `path = [p0, (vec2(i, i*i), i = 1, 4), others]` (an allocatable
  target takes the size). Whole arrays of structures are input and output
  items, element by element.
- ALLOCATABLE array components (`real, allocatable :: x(:)`) and
  deferred-length CHARACTER components (`character(:), allocatable :: name`).
  They start unallocated; ALLOCATE, DEALLOCATE, ALLOCATED, assignment with
  reallocation and MOVE_ALLOC apply. Assigning a structure copies them
  (keeping the source's allocation status and any undefined elements), a
  constructor may give or omit them, and they pass through arguments and
  function results. A structure with such components cannot be an I/O item,
  as in gfortran.
- ALLOCATABLE array components of derived type (`type(date), allocatable ::
  xx(:)`), and ALLOCATABLE array components in arrays of structures, where
  each element has an array of its own size: `dt%dd(i)%xx(j)%day`, with
  `dd(:)` itself an ALLOCATABLE component. ALLOCATE, DEALLOCATE, ALLOCATED,
  SIZE, assignment with reallocation and passing to procedures work on them,
  and copies of the structures are deep. Not yet: a third level of such
  nesting, sections such as `a(2:3)%x`, and these components in implied DO
  loops or DO WHILE conditions.
- Type-bound procedures: `procedure :: area => circle_area`, with `pass`,
  `pass(arg)` and `nopass`, called as `x%area()` and `call x%scale(2.0)`,
  also on array elements and nested components, and from other modules even
  when the procedure itself is PRIVATE. The passed-object dummy is declared
  `class(t)`.

- Type extension: `type, extends(shape) :: circle`, with the parent's
  components (`c%x`, and `c%shape` as a whole), constructors in component
  order (`circle(1., 2., 'disk', 2.5)`, or `circle(shape=s, r=2.5)`),
  inherited and overriding bindings, several levels deep.
- Polymorphism: `class(shape)` dummies, `class(shape), allocatable` and
  `class(shape), pointer` variables and pointer components. A type-bound
  call on a polymorphic object calls the procedure of its dynamic type.
  `allocate (circle :: s)`, `allocate (s, source=circle(...))`, assignment
  of a value of an extension (`s = circle(...)`), ABSTRACT types with
  DEFERRED bindings and ABSTRACT INTERFACEs (with IMPORT), and SELECT TYPE
  with TYPE IS, CLASS IS and CLASS DEFAULT (and an associate name).
  A non-polymorphic object passed to a CLASS dummy is copied in and out.
  Assigning one polymorphic value to another (`y = x`) and
  `allocate (y, source=x)` copy the object, whatever its dynamic type.
- GENERIC bindings: `generic :: norm => norm_1, norm_p`,
  `generic :: operator(+) => add_vec, add_real` and
  `generic :: assignment(=) => assign_real`, resolved by the arguments; a
  type-bound operator on a polymorphic operand is dispatched.
- ALLOCATABLE scalar components of derived type, `type(tree), allocatable
  :: left, right` (recursive types) and `class(animal), allocatable :: pet`,
  copied deeply on assignment.
- Unlimited polymorphism: `class(*)` dummies, ALLOCATABLE and POINTER
  variables and ALLOCATABLE components, holding intrinsic values or
  structures (`x = 7`, `x = 'text'`, `allocate (x, source=p)`,
  `allocate (point :: x)`), with SELECT TYPE guards for intrinsic types
  (`type is (integer)`, `type is (real(kind(1.0d0)))`,
  `type is (character(*))`). An actual passed to a CLASS(*) dummy is
  copied in and out.

- Arrays of polymorphic objects: `class(shape), allocatable :: s(:)`, with
  `allocate (circle :: s(n))`, `allocate (s(0:1), source=square(...))`,
  `s(i)%area()` dispatched, `select type (x => s(i))`, SIZE, LBOUND, UBOUND
  and ALLOCATED, and `class(shape), intent(in) :: list(:)` dummies, which
  take a CLASS array or an array of a type (copied in and out).
- ALLOCATABLE scalars of derived type, `type(t), allocatable :: x`, with
  ALLOCATE (STAT=, SOURCE=), DEALLOCATE, ALLOCATED and assignment, which
  allocates.
- ALLOCATABLE scalars of intrinsic type (`integer, allocatable :: n`,
  `real(dp), allocatable :: x`), as local, module and main-program
  variables, dummy arguments (INTENT(OUT) ones are deallocated on entry) and
  function results: ALLOCATE (STAT=, SOURCE=, MOLD=, ERRMSG=), DEALLOCATE,
  ALLOCATED, MOVE_ALLOC and assignment, which allocates. Using one that is
  not allocated is a run-time error that says so. They may also be
  components (`integer, allocatable :: age` in a type), also in arrays of
  structures (`list(i)%age`, one element at a time, as for ALLOCATABLE
  array components): constructors allocate them (or leave them
  unallocated when given an unallocated variable, as the standard says,
  where gfortran and ifx crash), and structure assignment copies them.
- Typed ALLOCATE with an intrinsic type: `allocate (character(len=n) :: s)`
  for deferred-length scalars and arrays, `allocate (real(dp) :: x)`.
  SOURCE= and MOLD= also give an array its shape (`allocate (a, source=b)`),
  ERRMSG= gets gfortran's messages, and MOVE_ALLOC takes STAT= and ERRMSG=.
- FINAL subroutines: `final :: release, release_all`, for scalars, arrays
  (the FINAL subroutine of the array's rank, or an ELEMENTAL one) and
  polymorphic objects (by dynamic type). As in gfortran, an object is
  finalized by DEALLOCATE, when its procedure returns (locals, the last
  declared first) or its BLOCK ends, on entry as an INTENT(OUT) argument,
  as the target of an assignment, and after the statement that used it as
  a function result; its type's FINAL subroutine runs first, then those of
  its components, then its parent's. Variables of the main program are not
  finalized. Recursive types (a list whose nodes own the next one) work.
- Parameterized derived types (F2003) with constant parameters:
  `type :: matrix(k, n)` with `integer, kind :: k = 8` and
  `integer, len :: n`, declared as `type(matrix(8, 3))` or
  `type(matrix(n=3))` (defaults filled in), as variables, arrays,
  components and dummy arguments, with type parameter inquiries (`x%n`) and
  structure constructors (`matrix(8, 3)(a, 'tag')`). Each set of values is a
  type of its own. A dummy argument may assume its LEN parameters,
  `type(matrix(8, *))`: one procedure then takes objects of any size, its
  components taking their shapes and lengths from the actual argument. A
  local variable (or array) of a procedure may have LEN values known only at
  run time, `type(matrix(8, n))` with `n` an argument: its components are
  sized on entry, as automatic arrays are.
  (gfortran 17 crashes on several of these programs; ifx agrees with sfort.)

Derived types also have: default values for array components
(`real :: r(3) = [1., 2., 3.]`); initial values for arrays of structures,
including PARAMETER tables (`type(elem), parameter :: table(3) =
[elem(1, 'H'), ...]`); ALLOCATE with MOLD= of a structure; array
constructors with a type-spec (`list = [t ::]`, then `list = [list, t(k)]`);
and LBOUND and UBOUND of a component of an element (`a(2)%k`) give the
component's declared bounds. ALLOCATE with a polymorphic MOLD= gives the new
object the mold's dynamic type (and its default values); SIZE, SHAPE and the
bounds take array constructors of structures. Pointers to intrinsic types take bounds:
`q(0:) => a` and `p(1:2, 1:3) => a`.

Not yet: CLASS arrays
of rank above 1, assignment to a whole CLASS array, SELECT TYPE of a whole
CLASS array, arrays of CLASS(*), CLASS(*) function results, parameterized
types with deferred parameters (`:`, with ALLOCATE), their type-bound
procedures and extension,
array constructors of structures outside assignments, input and output of
sections of arrays of structures.

### Pointers

- Pointers to scalars and arrays of intrinsic types: `real, pointer ::
  p(:)`, `p => a` (a TARGET or another pointer), `p => a(2:5)` and other
  contiguous sections (`m(:, j)`), `s => x`, `s => a(i)`, `p => null()`,
  `nullify`, `allocate (p(n))`, `allocate (s)`, `deallocate`,
  `associated (p)` and `associated (p, target)`, and `=> null()`
  initialization. A pointer is then used like the variable it points to.
- Pointer components of intrinsic types (`real, pointer :: data(:) =>
  null()`), copied by association when a structure is assigned, and
  pointer dummy arguments.
- Pointers to derived types, for linked lists and trees: `type(node),
  pointer :: next => null()` components (also of the type being defined),
  `allocate (p)`, `p => p%next`, `p%next%value`, `associated`, pointer
  dummies, recursion over trees, and objects passed to ordinary dummies of
  the type or copied with `=`.
- As in gfortran, a target needs the TARGET attribute, and pointers and
  targets must agree in type and rank. Using a disassociated pointer is
  reported at run time.

- Arrays of pointers to derived types, `type(quote), pointer :: p(:)`,
  pointing to an array of structures, a contiguous section (`p =>
  x(i1:i2)`) or an ALLOCATABLE component (`p => v%dd(i)%xx`); `p(i)%c`,
  `p%c`, `size(p)`, passing `p` as an argument, `associated(p)` and
  `nullify(p)`. Not yet for types with ALLOCATABLE or POINTER components.

Not yet: pointers to non-contiguous sections (with strides), bounds
remapping (`p(1:n) => t`), pointer function results, scalar pointers to
derived-type variables (only to objects allocated through pointers). DEALLOCATE of an object
of derived type does not free its memory.

### Input

- `read *, items`, `read (*, *) items`, `read (5, fmt) items` and
  `read (unit=*, fmt=..., iostat=ios) items` from standard input, and internal
  READ from a CHARACTER variable: `read (line, *) n, x`.
- List-directed input follows the standard: values separated by blanks,
  commas or line ends, items spanning lines, null values (`,,`) that leave an
  item unchanged, repeat counts (`3*1.5`), `/` to end the input, quoted or
  unquoted strings.
- Formatted input with the same edit descriptors as output, including `X`,
  `T`, `/`, BN and BZ, and format reversion.
- Items may be variables, array elements, whole arrays, sections and
  implied-DO lists such as `read *, n, (a(i), i = 1, n)`.
- Values are converted by the host compiler's own READ, so they are accepted
  and rejected exactly as by gfortran. `iostat=` is negative at end of file
  and positive for a bad value; without it these stop the program with a
  message. `is_iostat_end`, `is_iostat_eor`, and `iostat_end` and
  `iostat_eor` from `iso_fortran_env`.

### Files

- `open` with `unit=` (or the unit first, without the keyword) or
  `newunit=`, `file=`, `status=` (`old`, `new`, `replace`, `scratch`,
  `unknown`), `action=`, `position=` (`asis`, `rewind`, `append`),
  `form=` (`formatted`, `unformatted`) and `access=` (`sequential`,
  `stream`); `close` with `status='keep'` or `'delete'`.
- Unformatted I/O, `write (u) items` and `read (u) items`, on stream files
  and sequential files. The files are laid out as gfortran writes them: a
  sequential record has its length in 4 bytes before and after it, so files
  written by sfort and by gfortran programs can be read by either. Reading
  past the end of a record is an error (IOSTAT 5016), as in gfortran.
- `read (u, fmt) items` and `write (u, fmt) items` on any unit, list-directed
  or formatted, with `iostat=` and `iomsg=`.
- Non-advancing I/O with an explicit format: `write (..., advance='no')`, and
  `read (u, '(a)', advance='no', size=n, iostat=ios) buf`, which continues in
  the same record on the next READ of the unit. A field that runs past the
  end of the record is the end-of-record condition (`iostat` = `iostat_eor`,
  `is_iostat_eor`): the item gets the blank-padded field and the record ends.
  SIZE= counts characters as gfortran does (including those skipped by `X`).
- IOMSG= gets gfortran's message text ("End of file", "Bad integer for item
  3 in list input", ...). Reading again after the end of a file is an error
  (IOSTAT 5001) until REWIND or BACKSPACE, as in gfortran.
- `inquire` by `file=` or unit, with `exist=`, `opened=`, `number=`,
  `name=`, `action=`, `form=`, `access=`, `position=`, `read=`, `write=`,
  `readwrite=`, `sequential=`, `direct=`, `formatted=`, `unformatted=`,
  `stream=`, `size=`, `pos=` and `recl=`; `rewind`, `backspace`, `endfile`
  and `flush`, as in `rewind (u)` or `rewind u`. All of these and OPEN and
  CLOSE take `iostat=`, `iomsg=` and `err=label`. OPEN takes `recl=` (with
  `file=`).
- Units are those of the host's runtime library, so IOSTAT= values, IOMSG=
  messages, NEWUNIT= numbers and the files written are exactly gfortran's.
  As in gfortran, writing to a unit that is not open creates `fort.N`.
- A function called in an output list may do I/O on another unit, such as
  writing to a log file; on the same unit it is an error.

Not yet: direct-access files, `pad=`,
`delim=` and other OPEN specifiers, `pad='no'`, specifier variables that are
array elements or components.

### COMPLEX

- `complex`, `complex(kind=8)`, `double complex`: scalars, arrays
  (allocatable too), PARAMETERs, derived-type components, arguments and
  results. Constants `(1.0, 2.0)` (parts must be constants; the kind is the
  larger kind of the parts).
- Arithmetic with the usual promotion (INTEGER and REAL operands become
  COMPLEX of the larger kind), `**` with INTEGER, REAL or COMPLEX exponents,
  `==` and `/=` (ordering is an error, as in gfortran). COMPLEX(4) is
  computed in single precision, as by gfortran, so results agree to the bit.
- `real`, `aimag`, `conjg`, `abs`, `cmplx` (default kind unless `kind=` is
  given, as the standard says), `dble`, `int`, `dcmplx`, `dimag`, `dconjg`,
  `sqrt`, `exp`, `log`, `sin`, `cos`, `tan`, `asin`, `acos`, `atan`, `sinh`,
  `cosh`, `tanh`, `kind`, `precision`, `range`; all elemental.
- `sum`, `product`, `dot_product` (which conjugates its first argument) and
  `matmul` of COMPLEX arrays, and the array intrinsics that move elements.
- List-directed output `(1.00000000,2.00000000)` exactly as gfortran lays
  it out, formatted output with two edit descriptors per value, and
  list-directed input of `(re, im)` (also across lines and with repeat
  counts) and formatted input.

### Characters

- `character(len=n)`, `character(n)`, `character*n` and `character` scalars
  and arrays; `character(len=*)` PARAMETERs and dummy arguments;
  `character(len=:), allocatable` (deferred length), which takes the length of
  each value assigned. Lengths may depend on arguments in procedures, as in
  `character(len=len(s)) :: t`. Assignment pads with blanks or truncates.
- Substrings `s(i:j)`, `s(:j)`, `a(k)(i:j)`, in expressions and as targets,
  and of constants, as in `'0123456789'(d:d)`;
  concatenation `//`; comparisons, with the shorter operand padded with blanks.
- `len`, `len_trim`, `trim`, `adjustl`, `adjustr`, `index`, `scan`, `verify`
  (with `back`), `repeat`, `achar`, `char`, `iachar`, `ichar`, `lge`, `lgt`,
  `lle`, `llt`, `new_line`. The elemental ones apply to arrays.
- CHARACTER arguments and results of functions and subroutines, CHARACTER
  array constructors such as `[character(len=4) :: 'a', 'bb']`.
- Internal WRITE, as in `write (buf, '(i0)') n`, also from pure procedures
  and from functions called in an output list. Formats may be CHARACTER
  expressions evaluated at run time: `print fmt, x`, `print '(' // f // ')', x`.
- `write (0, ...)` or `write (error_unit, ...)` writes to standard error.

### Modules and procedures

Procedures are module procedures, internal procedures (after `contains`
in the main program or in a module procedure) and external procedures
(outside any module or program, before or after the program). Functions
and subroutines may have `intent(in)`, `intent(out)` and `intent(inout)`
arguments, except that those of a `pure` or `elemental` function must be
`intent(in)`. An argument without INTENT is INTENT(IN) for a function; for
a subroutine it is passed in and out when the actual argument is a
variable, and only in otherwise. A procedure that is not `pure` (or `elemental`) may
print, stop, call `random_number` and call other impure procedures; a pure
one may not.

Conditional expressions (F2023), `(x > 0 ? x : 0.0)` and nested ones,
evaluate only the chosen alternative; the alternatives may be arrays (of
different shapes) and CHARACTER values of different lengths. As actual
arguments of a CALL, a conditional argument may choose between variables (for
INTENT(OUT) or INTENT(INOUT) dummies) or give `.nil.` to leave an OPTIONAL
argument out: `call bump((a < 0 ? x : y), (a < 0 ? 5.0 : .nil.))`. gfortran
17 supports only the scalar expressions, and crashes on some of those;
`sfort --compile` writes them all as IF constructs.

MAXLOC, MINLOC and FINDLOC take DIM= for arrays of any rank; RESHAPE takes
PAD= and ORDER=; CSHIFT and EOSHIFT take arrays of shifts and boundaries;
WHERE constructs nest; BESSEL_JN and BESSEL_YN have their three-argument
forms; and OUT_OF_RANGE (F2018) is supported (with the standard's answers in
two cases where gfortran 17 is wrong).

Coarrays run on one image, as gfortran's `-fcoarray=single` runs them:
coarray declarations (`real :: a(n)[*]`, `[0:1, 2:*]`, ALLOCATABLE, dummies,
module variables), coindexed objects (`x[1]`, which is `x`; a constant image
index other than 1 is an error), THIS_IMAGE, NUM_IMAGES, the cobounds and
other inquiries, SYNC ALL, SYNC IMAGES, SYNC MEMORY, CRITICAL and the
collectives (CO_SUM, ...), LOCK and UNLOCK, EVENT POST, EVENT WAIT and
EVENT_QUERY. Not yet: more than one image and teams.

NAMELIST groups are written and read as gfortran does
(`namelist /cfg/ n, x, s` then `write (u, nml=cfg)` or `read (u, nml=cfg)`):
output with repeat counts and gfortran's line breaks; input by name in any
order, with elements, sections, structure components, repeat counts, null
values and comments. Arrays of derived type are not namelist objects yet.

The connection modes DECIMAL=, SIGN=, ROUND=, DELIM=, PAD=, BLANK= and
(F2023) LEADING_ZERO= work in OPEN, READ, WRITE and INQUIRE, for formatted
and list-directed I/O: `write (*, *, decimal='comma', sign='plus') x`, or
`open (u, file=f, delim='quote')`.

Other Fortran 2023 features, which gfortran 17 lacks: BOZ constants assigned
to (or initializing) INTEGER and REAL entities and in typed array
constructors; TYPEOF and CLASSOF declarations; the RANK clause
(`real, rank(2), allocatable :: a`); array bounds given as arrays
(`real :: a([1,1]:[2,3])`, `allocate (b(lo:hi))`); multiple subscripts
(`a(@v)`, `a(@lo:hi)`); SIMPLE procedures; and the AT, LZ, LZS and LZP
edit descriptors. Their expected outputs were checked with rfortran or ifx
where those have the feature.

Fortran 2023's other intrinsics: the degree and half-revolution
trigonometric functions (`sind`, `acosd`, `atan2d`, `sinpi`, `atan2pi`, ...;
constant arguments are folded correctly rounded, as gfortran folds them,
and all are correctly rounded at run time too, computed in extended
precision (quadruple near ties) without the C library's `sinpi` and the
like; `fpm build --flag "-DSFORT_LIBM_PI"` uses
gfortran's intrinsics, which call them, instead),
`selected_logical_kind` and ISO_FORTRAN_ENV's `logical8` ... `logical64`
and `real16`, and the subroutines `split` and `tokenize`
(`call tokenize(line, ',;', tokens, separators)` or
`call tokenize(line, ',;', first, last)`).

Assumed-rank dummy arguments (F2018), `real, intent(in) :: x(..)`, take
scalars and arrays of any rank. They can be asked their RANK, SIZE, SHAPE and
bounds, passed on to other assumed-rank dummies, and used through SELECT
RANK, in whose `rank (n)` blocks they have that rank (`rank (0)`: a
scalar). ALLOCATABLE, POINTER and derived-type ones are not supported yet.

Submodules (F2008) implement procedures that a module declares by
interface bodies with the MODULE prefix: `module procedure f ... end
procedure` (with the interface of the declaration) or a full `module
function f(x)`. Submodules may be nested (`submodule (m:parent) child`),
in other files, after the main program, and may use modules that use their
ancestor, which is what they are for. sfort merges each submodule into its
module, its declarations and other procedures staying PRIVATE.

- External procedures are called by name from any program unit, as with an
  implicit interface; they may USE modules, and module procedures may call
  them. As in Fortran, a calling scope must give an external function's type
  (`real :: f`, `real, external :: f`, or its implicit type), and an
  INTERFACE block is required to call one with assumed-shape, OPTIONAL or
  ALLOCATABLE arguments, an array result or keyword arguments. Interface
  bodies are checked against the procedure's definition, which must be
  part of the program. `external` statements and attributes are accepted.
- Generic interfaces: `interface norm` with `module procedure` lists or
  interface bodies (for external procedures), also with the same name as
  one of its procedures, extended by a second interface block or merged
  from several modules. A module may extend a generic name or operator that
  it imports, and a generic name may extend an intrinsic (`interface
  repeat` adds specifics to REPEAT). A call is resolved at compile time to the specific
  whose arguments match in type, kind and rank (keyword and optional
  arguments included; an elemental specific takes arrays). Defined
  operators: `interface operator(+)` (and the other intrinsic operators,
  unary or binary) for operands of derived type, and new operators such as
  `.dot.`; defined assignment: `interface assignment(=)`. They can be named
  in PUBLIC, PRIVATE and USE ONLY lists, as `operator(+)`.
- Explicit-shape and assumed-size dummy arrays, `x(n)`, `a(n, m)`, `k(0:n-1)`,
  `x(*)`, `a(n, *)`, with bounds that may use the other arguments. As in
  Fortran, the actual argument may have another rank or be an array element
  where the dummy starts (`call zero(v(6), 5)`); a dummy that needs more
  elements than the actual has is a runtime error.
- Modules come before the units that use them, earlier in the same file or
  in an earlier file. They may contain
  constants, variables (scalars, arrays, allocatable arrays, CHARACTER and
  derived types, with initial values) and, after `contains`, functions and
  subroutines. Module variables keep their values for the whole run. A
  `protected` variable can be changed only in its own module.
  `private` and `public` statements (alone, to set the default, or with a
  list of names) and attributes control what a USE imports. `use m`,
  `use m, only: a, b => c` and `use, intrinsic :: iso_fortran_env` (`int32`,
  `int64`, `real32`, `real64`, ...) are supported.
- Internal procedures see the variables, arguments, types and other internal
  procedures of their host (host association), may call each other in any
  order, and may themselves be recursive, pure or elemental. As the standard
  requires, an internal procedure cannot contain procedures, those of a pure
  procedure must be pure, a pure one cannot change its host's variables, and
  its name may not clash with an entity of the host.
- Function types may be given in the FUNCTION statement:
  `type(vec) function add(a, b)`, `character(len=len(s)) function upper(s)`,
  `real(dp) function f(x)`.
- ALLOCATABLE dummy arrays (`integer, allocatable, intent(inout) :: v(:)`),
  which may be allocated, reallocated or deallocated by the procedure;
  `intent(out)` ones are deallocated on entry. The actual argument must be an
  ALLOCATABLE array. `call move_alloc(from, to [, stat, errmsg])`.
- Dummy arrays may also be assumed-shape (`x(:)`, `a(:, :)`, `v(0:)`). The
  type and kind of an argument must match exactly, as the standard requires.
  Keyword arguments are allowed in calls.
- Results are scalars, explicit-shape arrays whose bounds may use the
  arguments (`r(size(x))`), or allocatable arrays.
- Locals may be scalars, automatic arrays (`tmp(size(x))`) and allocatable
  arrays. They are undefined at every entry, so a function that relies on a
  value from an earlier call is caught.
- `elemental` functions apply element by element to array arguments, and
  `elemental` subroutines are called for each element of their array
  arguments (of rank 1, for now). Elemental procedures may have arguments
  and results of derived type: arrays of structures, their sections of rank
  1 (`v(2:)`, `m(i, :)`, `v(idx)`), components such as `x%date`, and scalar
  structures alongside them, as in `all(v(2:) > v(:n-1))` with a defined
  elemental `>`. An elemental procedure is pure unless it
  is `impure elemental`, which may do I/O and change module variables; it
  is called for the elements in order.
- `call s(...)`, with keyword arguments. An `intent(out)` or `intent(inout)`
  argument must be a variable, an array element or an array section; whole
  arrays are passed without copying. An `intent(out)` argument is undefined
  on entry (a structure takes its default values), so reading it before
  setting it is caught. Passing one variable
  twice when an argument can change it is an error.
- Procedures can call each other in any order. A procedure that calls
  itself directly must be declared `recursive` (otherwise this is reported
  at compile time, as gfortran does); one that may call itself through
  others is compiled as recursive, as Fortran 2018 makes procedures by
  default. Recursion may nest up to a million calls deep. A function called in an output list may not itself
  do I/O on the same unit, as in Fortran (gfortran reports "Recursive I/O not
  allowed"). In a `pure` or (non-impure) `elemental` procedure,
  PRINT, READ and WRITE on units, OPEN and the other file statements, STOP
  (other than ERROR STOP), assignment to an `intent(in)` argument and calls
  of impure procedures are errors.

- `value` dummy arguments (`integer, value :: n`, or a `value :: n`
  statement): the procedure gets a copy that it may change, and the actual
  argument may be any expression. Scalars and arrays (explicit-shape or
  assumed-shape, not assumed-size) of intrinsic type (CHARACTER of a
  constant length, as gfortran requires) and of derived types without
  ALLOCATABLE or POINTER components; also OPTIONAL, and in PURE and
  ELEMENTAL procedures. VALUE arrays are Fortran 2008, which gfortran does
  not accept; ifx does.
- `optional` arguments and `present`, also for ALLOCATABLE arrays, derived
  types and the arguments of ELEMENTAL procedures. An absent argument can be
  passed on to another procedure's optional argument; using it otherwise is
  a runtime error.

- A local variable with SAVE, or with an initial value, in an impure
  procedure keeps its value between calls; in a recursive procedure it is
  shared by all the active calls.
- `(x)` as an actual argument passes a copy of `x`'s value (of any type,
  structures included), so `call s((x), x)` is allowed.
- A pure procedure may read module variables but not change them.
- Procedure arguments: a dummy declared `procedure(iface) :: f` (with an
  abstract interface or a procedure as the interface) or in an interface
  block takes a module, internal or other procedure, or another dummy
  procedure or procedure pointer, whose interface must match (as gfortran
  checks). OPTIONAL dummy procedures and `present` work.
- Dummy procedures with implicit interfaces, as in older code: declared
  `external f` or `real, external :: f`, or (for a subroutine) only called
  with `call f(...)`; with `--implicit-typing`, a dummy used as `f(x)` is a
  function of its implicit type. Any procedure may be passed; a call whose
  arguments do not match the procedure passed is a runtime error.
- Procedure pointers: `procedure(iface), pointer :: p => null()`, `p => f`,
  `p => q`, calls `p(x)` and `call p(x)`, `associated(p)`,
  `associated(p, f)`, NULLIFY, module procedure pointers, and pointer
  dummies (`procedure(iface), pointer, intent(out) :: p`). Calling a null
  pointer is a runtime error.
- Procedure pointer components: `procedure(iface), pointer, nopass :: f`,
  and PASS ones (the default), whose first argument is the object
  (`class(t)`): `obj%f(x)`, `obj%f => g`, ASSOCIATED and NULLIFY, copied
  with the structure.

Not yet: SAVE or initialized locals in recursive procedures, elemental
subroutines with arrays of rank above 1, assigned GO TO,
intrinsic procedures as actual arguments, procedures passed through an
implicit interface, dummy functions of derived type or CHARACTER with
implicit interfaces, PASS(name), procedure pointer function results.

### Not yet supported

Arrays: nested WHERE, array shifts for `cshift` and `eoshift`, `dim`
for `maxloc`, `minloc` and `findloc` on arrays of rank 2 or more, `pad` and
`order` for `reshape`.

Everything else is rejected with a message such as `COMMON statements are
not supported yet`. INTEGER has kinds 1, 2, 4 and 8; REAL kinds 4, 8 and 16
(quadruple precision, computed by gfortran's own real(16), so with its
results); COMPLEX kinds 4 and 8. `selected_real_kind` and `selected_int_kind`
return sfort's kinds (16 where gfortran has its extended precision, kind
10), and declaring a variable of a kind sfort lacks is an error that names
it (`REAL kind 10 (extended precision) is not supported`).

## Checked behaviour

- INTEGER overflow, division by zero, `mod(x, 0)`, a zero DO step and
  REAL-to-INTEGER conversions out of range are runtime errors, where compiled
  code would silently give wrong answers. With `-fwrapv`, INTEGER overflow
  wraps around (two's complement) as in gfortran `-fwrapv`, for programs such
  as hashes and random number generators that rely on it.
- Reading a variable or array element before it has a value is a runtime
  error.
- Array subscripts and sections out of bounds, arrays of different shapes in
  one expression or assignment, and use of an unallocated array are runtime
  errors that name the array, the index and the bounds.
- REAL arithmetic follows IEEE rules, as compiled code does: `1.0/0.0` is
  Infinity and `sqrt(-1.0)` is NaN. (The exceptions this signals are not
  recorded: IEEE_EXCEPTIONS is not supported yet.)
- A DO variable cannot be assigned inside its loop.

## Tests

```sh
python tests/run_tests.py            # uses the newest build under build/
python tests/run_tests.py -k loops   # only tests whose name contains "loops"
```

- `tests/programs/` holds valid programs. Each is compiled with gfortran, and
  sfort's standard output and exit status must match it byte for byte. A
  program `name.f90` that reads standard input gets the file `name.in`.
  Where older gfortran versions (such as CI's gfortran 14) get a program
  wrong, `name.out` holds the correct output, recorded from a newer gfortran,
  and the program's first comment says why.
- `tests/errors/` holds programs sfort must reject or stop with an error. Each
  file ends with `! EXPECT-EXIT:` and `! EXPECT-STDERR:` comments giving the
  expected exit status and first line of the error.
- `tests/multi/` holds programs of several files, one directory each. `ORDER`
  lists the files in compilation order. The output must match gfortran's,
  unless an `EXPECT` file gives the expected exit status and first line of
  the error (`EXIT:` and `STDERR:` lines). Each is also run as
  `sfort @ORDER`, which must give the same result. An `ARGS` file gives
  sfort's arguments instead, to test lists of files.
- Tests named `unsupported_*` in `tests/errors/` are forms that sfort
  rejects, listed in [docs/feature-status.md](docs/feature-status.md). The
  suite also checks that every test that page names exists, and that
  `docs/unsupported-features.md`, generated from it by
  `python tools/feature_status.py`, is up to date.
- `tests/repl/` holds REPL sessions: `name.in` is the input, and the session's
  standard output and error must equal `name.out` and `name.err`.

CI runs the suite on Linux, Windows and macOS.

Published codes sfort has been compared with gfortran on, such as the
programs of Numerical Recipes in Fortran 77 and 90, are listed with their
pass rates in [docs/tested-codes.md](docs/tested-codes.md).

Bugs that this testing turned up in gfortran, ifx and rfortran are listed,
with minimal reproducers, in [docs/compiler-bugs.md](docs/compiler-bugs.md).

`python tests/run_tests.py --backend fortran` runs the program tests through
the Fortran backend instead: each is built with `sfort --compile` and must
print what the gfortran-built original prints (or, for a test with a `.out`
file, what that holds: these are the programs gfortran cannot build as
written). It also counts the units
translated and copied, with the reasons for copying. A test with a
`! BACKEND-SKIP: reason` comment uses a feature that neither gfortran nor
the backend's translation has yet (IEEE_MAX); it is skipped and listed.

## Speed

On the author's Windows laptop, release builds, best of several runs (run
to run variation on this machine is large):

| Benchmark | sfort | ffort v0.49 |
|---|---|---|
| `bench/loop_mod.f90`: 2,000,000 iterations of `s = s + mod(i*j, 7)` | 0.22 s | 2.8 s |
| `bench/loop_real.f90`: 10,000,000 iterations of a REAL(8) recurrence | 0.36 s | not run |
| `bench/array_ops.f90`: ten passes of array arithmetic on 10^6 elements, and a 120 x 120 MATMUL | 0.48 s | not run |
| `bench/calls.f90`: 10^6 calls of a pure function and an elemental function on 10^6 elements | 0.32 s | not run |

Times include startup.

On [ofort's benchmarks](https://github.com/Beliavsky/ofort/tree/main/benchmarks)
(arrays of 10^7 to 5*10^7 elements, loops of 10^8 to 2.5*10^8 iterations),
best of 3, in seconds:

| Benchmark | sfort | ofort --fast | gfortran -O3 -march=native |
|---|---:|---:|---:|
| array_axpy | 0.90 | 0.84 | 1.27 |
| array_expr_assign | 0.91 | 0.52 | 0.78 |
| array_loop_assign | 0.78 | 0.16 | 0.22 |
| array_minmax | 0.92 | 0.80 | 0.70 |
| array_moments | 0.85 | 2.09 | 0.67 |
| array_product_reduction | 0.69 | 0.88 | 0.56 |
| scalar_affine_loop | 5.43 | 0.62 | 0.32 |
| scalar_dot_loop | 5.38 | 0.63 | 2.79 |
| scalar_random_sum_loop | 2.29 | 0.38 | 1.39 |
| scalar_poly_loop | 11.63 | 0.67 | 0.75 |
| scalar_recurrence | 3.56 | 0.55 | 0.32 |
| subroutine_loop | 1.19 | 0.18 | 0.10 |

Notes on the comparison:
- Array expressions and reductions run as vector loops (see
  [docs/DESIGN.md](docs/DESIGN.md)), close to compiled speed.
- Scalar loops are interpreted, at about 4 to 9 ns per bytecode instruction.
  `ofort --fast` replaces several of these loop shapes with C code; with
  `--no-specialize`, sfort is faster than ofort on all six scalar benchmarks.
- `python bench/compare.py --bench-dir DIR --ofort PATH` reruns this
  comparison on any directory of programs (see `--help`).
- sfort's results equal gfortran's without FMA contraction (`-O0`, or
  `-ffp-contract=off`). The benchmarks that use `random_number` differ from
  run to run in gfortran too.

## Documents

- [docs/DESIGN.md](docs/DESIGN.md): architecture, storage layout, checks and
  the measured gfortran output rules.
- [docs/ROADMAP.md](docs/ROADMAP.md): milestones.
- [docs/sfix.md](docs/sfix.md): sfix, built with sfort, which rewrites a
  source file in small ways (DO ... END DO, `::` in declarations) and keeps
  the rest as written.
- [docs/feature-status.md](docs/feature-status.md): a checklist of Fortran
  features and sfort's support for each, with the tests that cover it;
  [docs/unsupported-features.md](docs/unsupported-features.md) lists only
  those not supported or partly supported.

## License

MIT. See [LICENSE](LICENSE).
