# Other languages in a branch of sfort

sfort stays in Fortran. This note is about a branch that would allow other
languages where they do something Fortran cannot, or does poorly; the
rule would be to keep everything in Fortran unless another language is
clearly better. The core (parser, compiler, VM semantics, backend) would
stay Fortran: that is where sfort's value is, and Fortran does it well.

Written 2026-12-21.

## 1. C, as a thin layer at the edges

fpm builds C sources beside Fortran, and ISO_C_BINDING keeps the boundary
simple.

- **Calls of compiled libraries from interpreted code.** `dlopen` and
  libffi would let a program running in sfort call LAPACK, BLAS or any
  compiled Fortran or C library: interpreted code with native kernels, and
  existing libraries used without interpreting them. Fortran cannot make a
  call whose signature is known only at run time; C with libffi can. The
  biggest gain of the list.
- **The VM's dispatch loop.** GCC's labels as values (computed goto) give
  threaded dispatch, often 20-50% faster than a `select case` loop in
  interpreters. Worth a timed trial on one hot path first.
- **The REPL's terminal.** Line editing, history and completion need raw
  terminal input, which Fortran cannot do; a small C library such as
  linenoise is a few hundred lines.
- **Signals and recovery.** SIGFPE or a stack overflow turned into an sfort
  run-time error, unwinding to the REPL prompt (`setjmp`/`longjmp`), is
  possible only from C.

## 2. A JIT, later, also through C

Hot loops compiled to machine code at run time: MIR (a small C JIT) or
libgccjit, less work than LLVM (C++). A large project; `--compile` already
covers much of the need through gfortran, so only if interactive speed
becomes the bottleneck.

## 3. TypeScript, only as a thin editor client

A language server would reuse sfort's parser and type information, so the
server can be Fortran, speaking JSON-RPC; the VS Code extension that starts
it must be TypeScript, but only about a hundred lines.

## 4. Python stays where it is

Tests and tools (`tests/run_tests.py`, `tools/`): the right choice there,
and not part of sfort itself.

## Not worth it

- C++, apart from LLVM if a JIT ever needed it.
- Rust: safety for code that would be a few hundred lines of C, at the
  cost of a second toolchain.
- JavaScript or WebAssembly for a browser playground: it depends on
  compiling Fortran to WebAssembly, still immature.

## The cost

A second compiler in the build and on CI (on Windows, MinGW's gcc, which
comes with gfortran, so cheap). Each C part kept small, behind an
ISO_C_BINDING interface, with a pure-Fortran fallback where possible, so
that sfort still builds and runs without it.

First step if the branch is made: libffi calls of compiled libraries.
