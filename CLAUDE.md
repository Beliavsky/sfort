# Working on sfort

sfort is a Fortran interpreter written in Fortran: lexer, parser, a compiler
to bytecode, and a VM that runs it. `docs/DESIGN.md` explains the
architecture (read its Pipeline, Storage, Arrays, Functions and Derived types
sections before changing the compiler). This file is the practical guide:
how to build, test and make the common kinds of change.

## Build and test

```sh
fpm build                                                 # debug build, for development
fpm build --profile release --flag -ffp-contract=off      # release build
python tests/run_tests.py                                 # the whole suite (about 5 minutes on 8 threads)
python tests/run_tests.py -k name                         # tests whose name contains "name"
python tests/run_tests.py -j 1                            # one test at a time (default: one per processor)
python tests/run_tests.py --backend fortran --fc ifx      # the backend's translations built with ifx (ifx on PATH)
```

- `run_tests.py` uses the newest `sfort.exe` under `build/`; `--sfort PATH`
  picks one. gfortran is the oracle: a program test passes when sfort's
  output and exit status match the gfortran-built program's byte for byte.
- Don't rebuild while the suite is running: it runs the executable being
  replaced, and the run breaks.
- `sfort` with no file argument starts the REPL and waits for input. In
  scripts always give a file (and `< /dev/null`).
- Developer options: `--dump` (the bytecode), `--dump-types` (the type of
  each expression, for the Fortran backend), `--check` (compile only).
- gfortran is on PATH; ifx and other compilers are useful second opinions
  when gfortran itself is wrong (see `docs/compiler-bugs.md`).

## Where things are

| File | What it holds |
|---|---|
| `src/sf_lexer.f90`, `sf_parser.f90`, `sf_ast.f90` | Tokens, recursive-descent parser, the syntax tree (node kinds and fields are described in `sf_ast.f90`) |
| `src/sf_compiler.f90` | The compiler's types, state, and an interface for every compiler procedure |
| `src/sf_compiler_*.f90` | The compiler's procedures, in submodules by topic (units, procedures, symbols, statements, blocks_and_types, finalization, references, references_expressions, arrays, intrinsics, concurrent, coarrays, ieee) |
| `src/sf_bytecode.f90` | Op codes, the instruction format, `emit`, and code tables (`CF_*`, `BI_*`, `S_*`, ...) |
| `src/sf_vm.f90` | The VM: the dispatch loop and run-time checks |
| `src/sf_typing.f90`, `sf_emit_fortran.f90` | The Fortran backend (`--compile`): types of the parsed tree, Fortran source from it |
| `src/sf_std.f90` | `-std=` checks: the standard each intrinsic and feature belongs to |
| `src/sf_gnu.f90` | gfortran's extension intrinsics rewritten into their standard equivalents (see `docs/gnu-extensions.md`) |
| `src/sf_driver.f90` | Command line, reading and joining source files |
| `sfix/` | sfix, a second executable: source rewrites that keep the file as written (`docs/sfix.md`); tests in `tests/sfix/` |
| `tools/` | `compare_manifests.py` (compare sfort with gfortran on published code), `bug_checks_warnings.py` (which warnings point at fortran-bug-checks' planted bugs), `feature_status.py`, `ford_comments.py`, `stale_refs.py` |

To find which submodule implements a compiler procedure, grep for
`module .*function NAME\|module .*subroutine NAME` in `src/sf_compiler_*.f90`:
`sf_compiler.f90` holds only its interface. Adding a compiler procedure, or
changing its arguments, means editing that interface too.

## Conventions to know

- **Instructions** are `emit(op, d, a, b, c, k, line, col)`: `d` is the
  destination, `a`, `b`, `c` operands, `k` usually a kind. Operands are
  *slot* numbers (scalars, in a bank per type: INTEGER, REAL, LOGICAL,
  CHARACTER, COMPLEX) or *array* numbers (`prog%arrays`, `arrs` in the VM),
  depending on the op. The comment at each op's `case` in `sf_vm.f90` says
  which.
- **The syntax tree grows while compiling**, so procedures take node indices
  as `integer, value`; never keep a reference such as `nodes(n)%a` across a
  call that may add nodes. That includes the target of an assignment:
  `nodes(n)%a = new_node(...)` may store into the array the call freed, so
  write `call set_a(n, new_node(...))` (setters in `sf_ast.f90`), or compute
  the value into a variable first. The same holds for `syms`, `procs`,
  `prog%arrays` and the other tables that grow; `tools/stale_refs.py`
  (run by the test suite) finds such assignments.
- **Derived-type variables are split into leaves**: each component path is a
  hidden variable named `x%comp%sub` (see DESIGN.md, Derived types). Other
  generated names: `$heap#dt` (the heap of CLASS objects of type dt), `name$h`
  (the handle of a CLASS object in that heap), `name$pv` (the value of a
  dummy procedure); names starting with `$` are never user names.
- **CHARACTER arrays** have a length per array (`clen`), or `-1` for
  deferred length; a deferred-length scalar is a slot with `cdeferred` set.
- **Errors**: `call error('message')` at compile time reports at the current
  position (`call locate(node)` sets it); `call fail('message')` in the VM is
  a run-time error. Messages follow gfortran's where there is one.
- **Line endings**: most sources are CRLF in the working copy, but some (such
  as `src/sf_bytecode.f90`) are LF. Keep each file's own: a script that edits
  sources should detect `\r\n` per file.
- **Comments** follow FORD: `!>` before a module, procedure, type, interface
  or module-level declaration describes it; `!!` after a declaration
  describes it. `python tools/ford_comments.py` marks plain `!` comments in
  those places; `ford ford.md` builds the documentation in `build/ford`.
  Describe what a procedure does and why, including the Fortran rule it
  implements, not how.

## Common changes

**A new intrinsic procedure**
1. Compile it in `src/sf_compiler_intrinsics.f90` (the `select case` on the
   name); an elemental one also goes in the lists of
   `is_elemental` (`sf_compiler_arrays.f90`), an array one in
   `is_array_intrinsic`.
2. If it needs a new VM operation, add a code to an existing table where one
   fits (`CF_*` for CHARACTER functions, `BI_*` for bit functions, `S_*` for
   others) rather than a new op.
3. Its standard: `intrinsic_year` in `sf_std.f90`.
4. Its result type for the Fortran backend: `sf_typing.f90`.

**A new op code**
1. Add it to `src/sf_bytecode.f90` with the next free number. The VM sends
   ranges of ops to helper routines (`case (OP_CMOV:OP_ACLEN)` goes to
   `char_op`, and so on): a new op must not fall inside a range unless that
   helper handles it.
2. Handle it in the dispatch loop of `sf_vm.f90`, with a comment saying what
   `d`, `a`, `b`, `c`, `k` are.

**A new statement or syntax**: parse it in `sf_parser.f90` (adding a node
kind in `sf_ast.f90`, described there), compile it in the submodule for its
topic, and check `sf_typing.f90`/`sf_emit_fortran.f90` for the backend and
`sf_std.f90` for `-std=` checks.

**Every change** comes with tests:
- `tests/programs/name.f90`: a program whose output must match gfortran's.
  Where gfortran is wrong, `name.out` holds the right output (checked with
  another compiler) and the program's first comment says why.
  `! EMIT-CONTAINS: text` and `! EMIT-LACKS: text` lines at its end check
  what the Fortran backend writes (`--emit-fortran`).
- `tests/errors/name.f90`: a program sfort must reject, ending with
  `! EXPECT-EXIT:` and `! EXPECT-STDERR:` comments.
- `tests/multi/NAME/`: programs of several files (`ORDER` lists them; a
  `LIBRARY` file also tests the backend writing library files as modules,
  `--library-module`).

and with documentation:
- `docs/feature-status.md`: the feature's row (status, notes, test names).
  Then run `python tools/feature_status.py` to regenerate
  `docs/unsupported-features.md`; the suite checks it is current.
- `docs/DESIGN.md` for a change in how something works.
- `docs/tested-codes.md` for results on published code, and
  `docs/code-bugs.md` (with a reproducer in `docs/code-bugs/`) for a bug
  found in that code.

Run the whole suite before calling a change done.

## Testing on published code

`python tools/compare_manifests.py DIR` runs each program listed in
`DIR/*_files.txt` (sources in compilation order) with gfortran and sfort and
compares them. Long simulations: test a scratch copy with fewer iterations,
never the user's own sources. A difference may be a bug in the code being
tested (sfort's run-time checks find some); confirm with
`gfortran -fcheck=all` before changing sfort, and record it in
`docs/code-bugs.md`.

## Versions and releases

The version is in `fpm.toml`; `src/sf_build_info.f90` is generated from it
by `tools/stamp_build.py` (`--reset` writes it as committed, `--check`, run
by the test suite, verifies that). A stamped build adds the git commit and
date to `sfort --version` and COMPILER_VERSION(): run
`python tools/stamp_build.py` before `fpm build` and
`python tools/stamp_build.py --reset` after it.

To release: change the version in `fpm.toml`, run
`python tools/stamp_build.py --reset`, write the release notes in
`docs/release-notes/vX.Y.Z.md` (what changed for users since the last tag,
from `git log`), commit them, then tag and push the tag
(`git tag v0.2.1`, `git push origin v0.2.1`). `.github/workflows/release.yml`
builds sfort and sfix on Windows, Linux and macOS (without the GCC runtime
libraries), runs the test suite on them, and publishes them as a GitHub
release with those notes; run by hand, it only builds and tests them.

## Commits

The user makes the commits: give the `git add` and `git commit` commands
instead of running them. Commit messages describe the change in one line, as
in `git log`; no Co-Authored-By or other attribution lines.
