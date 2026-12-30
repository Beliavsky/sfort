# Backend options for sfort

sfort compiles Fortran to bytecode and runs it on a VM whose output matches
gfortran's byte for byte. This note compares ways to give sfort a native
backend, and proposes a design that keeps the choice open. It summarizes a
discussion from December 2026.

## First: what is the backend for?

The right backend depends on the goal:

| Goal | Best route |
|---|---|
| Speed alone | Hand the source to gfortran and run the result (much as native modules already do). Nothing generated from bytecode will beat gfortran on the original source. |
| sfort's semantics at compiled speed: its run-time checks (undefined values, INTEGER overflow, ...), sfort-only features or extensions, a REPL that compiles code that runs hot | A typed IR that emits code calling sfort's runtime (see below). |
| Independence from gfortran | Real code generation: LIRIC, LLVM or sfort's own. Generating Fortran or C still needs a compiler to build it. |

## Options

### 1. Use ffc as a backend

[ffc](https://github.com/lazy-fortran/ffc) is a Fortran compiler written in
Fortran (MIT license, Copyright (c) 2025 Christopher Albert), in active
development by one main author. fortfront parses and type-checks; ffc lowers
fortfront's typed AST to native code through the LIRIC C library (its earlier
MLIR/LLVM path has been dropped).

Not recommended as sfort's backend:

- It lowers fortfront's typed AST, not sfort's AST or bytecode, so reusing it
  means replacing sfort's frontend or rewriting ffc's lowering for sfort's
  data structures.
- Its accepted subset is narrower than sfort's in places (pointer components,
  for example), and its support contract lists known wrong results. sfort's
  exact match with gfortran would be at risk.
- It has its own C runtime and ABI, while sfort's exact output comes from the
  VM's own I/O and checks.
- It needs fortfront beside it, LIRIC built with CMake and Ninja, its own
  build driver and shell scripts, with no documented Windows build.
- It has no library interface (only its command line) and changes quickly.

Useful as a reference: its notes on the runtime ABI and its lowering of array
descriptors and type-bound dispatch. Code copied from it must keep its
copyright and MIT license notice (for example in a `THIRD_PARTY_NOTICES` file
and a comment in the source).

### 2. Call LIRIC directly

sfort could call LIRIC's C API from Fortran through `iso_c_binding` to emit
native code from a typed IR, with the generated code calling sfort's runtime.
This is the route to independence from gfortran. Unknown so far: whether
LIRIC builds on Windows, whether it depends on LLVM, and how stable its C API
is. Check these first.

### 3. Generate Fortran (or C) and compile it with gfortran

Fortran to bytecode to Fortran is partly circular, but the generated code is a
small, low-level subset, essentially portable assembly, and gfortran only
allocates registers and emits machine code.

- Generated from the final bytecode (values in shared bank arrays, GOTOs
  between positions), it would be several times faster than the interpreter
  but well short of native gfortran, since gfortran could not keep values in
  registers or optimize much.
- Generated from a typed IR made before storage is assigned to banks, locals
  are real locals and arrays real arrays, so gfortran can optimize again;
  runtime calls remain only where sfort's behavior differs from gfortran's.
- Fortran is a natural target: sfort's runtime is Fortran modules that the
  generated code can `use`, and gfortran is already required. C helps only if
  gfortran should not be needed at run time.

This is the cheapest way to get compiled speed with sfort's semantics, and it
tests the design below before committing to a code-generation library.

## Proposed design: a backend that can be switched out

Fix two boundaries, the typed IR and the runtime interface, so that the
emitted language is a replaceable last step.

1. **The IR is the boundary.** Lower canonicalized ASTs into a typed,
   target-neutral IR: typed locals, temporaries and arrays, basic blocks,
   branches, calls, element loops and runtime calls, with explicit operations
   (an array section is a descriptor operation, not `a(i:j)` text). The IR is
   data that can be dumped, verified and tested. An IR interpreter or
   verifier, compared with the VM on the test suite, shows the IR is right
   before any backend exists.
2. **Each backend is a separate module with one interface**, for example
   `emit_program(ir, out)` in `sf_emit_fortran` and later `sf_emit_c` or
   `sf_emit_liric`, chosen by a driver flag (`--backend=...`). Backends
   translate IR operations one to one; anything a backend cannot express
   becomes a runtime call, not a special case in the IR.
3. **The runtime is a stable ABI.** Move what compiled code needs out of
   `sf_vm` into a runtime module (say `sf_rt`) with `bind(c)` interfaces and
   plain arguments (integers, reals, `c_ptr`, descriptor structs):
   - formatted and list-directed I/O;
   - checks (bounds, overflow, undefined values);
   - boxes for ALLOCATABLE components;
   - descriptors, allocation and finalization dispatch;
   - intrinsics whose results must match gfortran's exactly.

   Generated Fortran, generated C, LIRIC and the bytecode VM then share one
   implementation of the behavior that must match gfortran. This decides
   whether a later switch is cheap: a Fortran-only runtime (module procedures
   with assumed-shape arguments) cannot be called from C or LIRIC.
4. **Semantic choices are made in lowering, not in emitters.** Checked or
   unchecked arithmetic, undefined-value tracking and copy-in/copy-out become
   explicit IR operations or flags, so an emitter cannot change behavior.
5. **Tests at each layer.** AST to IR: IR dumps and IR-interpreter output
   against gfortran. IR to backend: the whole suite per backend
   (`run_tests.py --backend ...`), each required to match gfortran exactly.
   Runtime: unit tests of the ABI routines.

### Order of work

1. Extract the runtime ABI from `sf_vm` and have the VM call it. No visible
   change, but it is the foundation.
2. Define the IR, lower to it from the compiler, and add a verifier and dump.
3. Write the Fortran emitter for a small subset (scalars, arrays, DO, IF,
   calls, PRINT), run in a test mode beside the VM.
4. Grow coverage until the backend passes the suite, then add a second
   emitter (C, or LIRIC if it fits) to prove the boundary holds.

### Main risk

Cost, not design: the compiler emits bytecode directly from AST nodes in many
places, so an IR touches most of the code generator. It can be done
incrementally, lowering to IR first only for procedures within a supported
subset and falling back to bytecode for the rest.

## Revised plan after reading the code (December 2026)

A second discussion (outside the repository) recommended the same overall
shape: generate Fortran first, behind an IR that C or LLVM backends can share.
Reading sfort's code changed three points of the plan above.

- **Not from the bytecode.** By the time bytecode exists, structures are
  split into leaf variables, ALLOCATABLE components of arrays of structures
  are boxes and windows, ALLOCATABLE scalars are one-element arrays, values
  live in shared banks and DO CONCURRENT is plain loops. Fortran printed from
  that has no derived types and no real locals.
- **Before canonicalization.** The compiler's canonicalization (`canon_tree`)
  is where structures become leaves, so the high-level IR is the parsed tree
  itself, annotated by a typing pass that runs before it. A lowering to a
  low-level IR (loops, descriptors, runtime calls) for C or LLVM comes later,
  from that typed tree.
- **Copy what is not translated yet.** Since the target is Fortran, a unit the
  typing pass cannot handle yet is copied from the source text as written.
  Every program sfort accepts compiles from the start, and the translated
  share grows one construct at a time.

## Status: the Fortran backend, phase 1 (implemented)

- `sf_typing` annotates every expression of the parsed tree with its type,
  kind and rank (`ann`), keeping per-scope symbol tables of its own (modules
  and USE, host association, derived types and components, named constants
  for kinds, generic interfaces and defined operators resolved by the
  specific procedure the argument types select). It marks each unit (main
  program, external or module procedure, module specification part) as
  translatable or not, with the reason.
- `sf_emit_fortran` prints the translated units from the tree and copies the
  others. It only prints: decisions belong to the typing pass, so another
  emitter can replace it.
- The driver: `--emit-fortran`, `--compile` (gfortran, or `--fc`/`SFORT_FC`;
  flags from `SFORT_FC_FLAGS`, defaults and fixed flags by the compiler's
  family, `fc_family`: gfortran, intel, flang, other), `--keep-generated`, `--dump-types`. The
  program is first compiled to bytecode as usual, so errors are sfort's; the
  backend's tree is a second parse, made after that compilation, since
  compiling rewrites the tree it compiles.
- `python tests/run_tests.py --backend fortran` builds every program test with
  `sfort --compile` and compares the output with the gfortran-built original
  (both without optimization, since the math library can differ in the last
  bit between -O0 and -O2). It also tallies translated and copied units and
  the reasons for copying.

First result: all 240 program tests (those gfortran can compile) give
gfortran's output; about 620 units are translated and about 80 copied. The
main reasons for copying, in order: type-bound procedures, interface bodies,
IEEE_ARITHMETIC, typed ALLOCATE of derived types, implicit typing.

Then: features gfortran lacks, translated into ones it has (the backend's
first value beyond running gfortran on the source): enumeration types (F2023),
VALUE arrays, and structure constructors given unallocated ALLOCATABLE
variables (where gfortran and ifx crash). `run_tests.py --backend fortran`
also runs the tests whose expected output is a `.out` file, since gfortran
cannot build them: all 249 program tests now pass this way.

Parameterized derived types with constant parameters, on which gfortran 17
often crashes, are written as one derived type per instance.

Next: type-bound procedures and CLASS dispatch, interface bodies and
abstract interfaces, ASSOCIATE and SELECT TYPE, implicit typing; then
features gfortran lacks, translated into ones it has (the backend's own
value beyond the interpreter); then a lowering to a low-level IR and a C
emitter.
