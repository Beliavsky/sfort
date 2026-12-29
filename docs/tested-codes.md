# Codes sfort has been tested on

Published code sfort has been run on, beyond its own test suite
(`tests/`). Each program is built with gfortran and run, then run with
sfort, and the two runs are compared: standard output, exit status, and the
files each writes. The comparison is done by
[`tools/compare_manifests.py`](../tools/compare_manifests.py), on one
manifest per program (a file listing its sources in compilation order).
"Pass" means sfort's run matches gfortran's exactly. Programs gfortran
cannot build, or whose output varies from run to run, are not counted.

| Code | Programs | Pass | Pass with options | Date |
|---|---:|---:|---:|---|
| Numerical Recipes in Fortran 77 | 255 | 235 (92.2%) | 241 (94.5%) with `-fwrapv --complex-as-real` | 2026-12-10 |
| Numerical Recipes in Fortran 90 | 182 | 139 (76.4%) | 162 (89.0%) with `-fwrapv` (for gfortran too) | 2026-12-10 |
| [amiller-statistics](https://github.com/Beliavsky/amiller-statistics) | 11 | 11 (100%) | | 2026-12-11 |
| [amiller-geometry](https://github.com/Beliavsky/amiller-geometry) | 3 | 3 (100%) | | 2026-12-11 |
| [amiller-polynomial-zeros](https://github.com/Beliavsky/amiller-polynomial-zeros) | 4 | 0 (0%): REAL kind 16 | | 2026-12-11 |
| [AutoregressiveStochasticVolatility](https://github.com/Beliavsky/AutoregressiveStochasticVolatility) | 1 | 1 (100%) | | 2026-12-11 |
| [Calc](https://github.com/Beliavsky/Calc) | 4 | 4 (100%) | | 2026-12-11 |
| [ChangePoint](https://github.com/Beliavsky/ChangePoint) | 1 | 1 (100%) | | 2026-12-11 |
| [Changepoint-Library](https://github.com/Beliavsky/Changepoint-Library) | 206 | 206 (100%), after fixes to errors sfort found | | 2026-12-11 |
| [DataFrame](https://github.com/Beliavsky/DataFrame) | 27 | 26 (96.3%): ELEMENTAL functions with structure results on arrays | | 2026-12-11 |
| [fftpack](https://github.com/fortran-lang/fftpack) | 11 | 0 (0%): bugs in the code | | 2026-12-13 |
| [hs-sort](https://github.com/ivan-pi/hs-sort) (test-drive tests) | 1 | 1 (100%) | | 2026-12-13 |
| [minpack](https://github.com/fortran-lang/minpack) | 11 | 11 (100%) | | 2026-12-13 |
| [Containers and generic programming](https://beliavsky.github.io/Fortran-code-on-GitHub/#containers-and-generic-programming) (63 projects) | 105 | 19 (18.1%): see [the list of problems](#containers-and-generic-programming) | | 2026-12-11 |
| [urbanjost's packages](https://github.com/urbanjost) (16 of them) | 296 | 115 (38.9%): see [the list of problems](#urbanjosts-packages) | | 2026-12-12 |
| [John Burkardt's Fortran 90 codes](https://github.com/Beliavsky/Burkardt-Fortran-90-codes) | 855 (747 comparable) | 587 (78.6%): see [the list of problems](#john-burkardts-fortran-90-codes) | 638 of 758 (84.2%) with `-finit-local-zero -fno-automatic`, 2026-12-29 | 2026-12-19 |
| [ofort's benchmarks](https://github.com/Beliavsky/ofort/tree/main/benchmarks) | 12 | timed, not compared | | see the [README](../README.md#speed) |

## Numerical Recipes

W. H. Press, S. A. Teukolsky, W. T. Vetterling and B. P. Flannery,
*Numerical Recipes in Fortran 77: The Art of Scientific Computing* (2nd
ed., 1992) and *Numerical Recipes in Fortran 90: The Art of Parallel
Scientific Computing* (1996), Cambridge University Press. The programs
tested are the books' example drivers (`xname.for`, `xname.f90`), each with
the recipes it calls, and in Fortran 90 the modules `nrtype`, `nrutil` and
`nr`.

The code is proprietary and is not distributed with sfort. With a copy,
the comparison can be repeated:

```
python tools/nr77_manifests.py NR/f77 scratch/nr77
python tools/compare_manifests.py scratch/nr77
python tools/nr90_manifests.py NR/f90 scratch/nr90
python tools/compare_manifests.py scratch/nr90
```

where `NR/f77` and `NR/f90` hold the distribution's `recipes`, `examples`
and `data` directories. The manifest scripts copy those into the scratch
directory and write a manifest per example driver, listing the recipes it
needs.

Options:
- `-fwrapv` (both books): the random number generators (`ran_state` in
  Fortran 90, `psdes` in Fortran 77) rely on INTEGER arithmetic wrapping
  around on overflow, which sfort otherwise reports as an error. gfortran
  needs `-fwrapv` too (`--gfortran-flags=-fwrapv`): without it, its
  optimizer removes the wraparound that `ran_init` tests for.
- `--complex-as-real` (Fortran 77): `convlv`, `correl`, `rlft3`, `twofft`
  and `hypgeo` pass COMPLEX arrays where REAL ones are expected.

Some failures are errors in the books' code that sfort reports and gfortran
does not check, such as a dummy array larger than its actual argument
(`hqr` called by `zrhqr`) or a subroutine declared REAL and passed as a
procedure (`mrqmin`). In Fortran 77, most of the rest are EQUIVALENCE of
objects of different types or of arrays with each other, which sfort does
not support. In Fortran 90 they are mostly calls without the explicit
interface that an assumed-shape dummy requires, and actual arguments passed
twice where the procedure can change one of them.

## John Burkardt's Fortran 90 codes

[Burkardt-Fortran-90-codes](https://github.com/Beliavsky/Burkardt-Fortran-90-codes)
(commit `76692c2`) is a copy of John Burkardt's
[collection](https://people.sc.fsu.edu/~jburkardt/f_src/f_src.html): about
850 libraries, each with a test program in a directory `NAME_test`, which
build them with shell scripts. [`tools/burkardt_manifests.py`](../tools/burkardt_manifests.py)
writes a manifest for each test program from its script (the libraries it
links, in reverse link order, then its sources), and for each library that is
itself a program; programs that need software from outside the collection
(MPI, OpenMP, DISLIN, C sources) are skipped. Programs that call TIMESTAMP,
which older versions of r8lib had, get the collection's timestamp library.
`compare_manifests.py` fixes random seeds and clocks (CPU_TIME,
SYSTEM_CLOCK and DATE_AND_TIME), so that the timings and dates the programs
print are the same in both runs.

Of 855 programs, 747 are comparable; of those 587 pass (78.6%, on
2026-12-19; 585 match gfortran's output line for line). Fixing the clocks
made 62 more programs comparable, whose output had varied only in
timings, and sfort's run-time checks stop most of those. The others:
- sfort reports a run-time error in 62. Each is a bug in the code (see
  [code-bugs.md](code-bugs.md)): 33 that `gfortran -fcheck=all -ftrapv
  -finit-real=snan` also finds (subscripts out of bounds, unallocated
  arrays, INTEGER overflow, REAL variables used before they are set), and
  INTEGER variables used before they are set, dummy arrays longer than
  their actual arguments, INTEGERs written with A. One, quality_test, was
  sfort's: a procedure argument called with an array of another rank
  (fixed);
- sfort rejects 68 at compile time: about 50 bugs in the code (calls with
  an argument too many, arrays for scalars and scalars for arrays,
  arguments of the wrong type, aliasing in calls of `s_cat`, branches into
  blocks, references to procedures that do not exist), the rest sfort's
  limits: alternate returns, `REC=` in READ and WRITE, functions with
  `len=*` results, REAL kind 10, Hollerith constants in free form;
- 26 take sfort more than the time limit, as an interpreter;
- 4 differ: three formats without commas, on which gfortran stops (sfort
  now stops too), and an interactive program reading past the end of its
  input;
- gfortran cannot build 79 (most need modules from outside the collection),
  8 give different output in different gfortran runs, 14 take gfortran more
  than the time limit, 7 crash under gfortran.

On 2026-12-29, with `-finit-local-zero -fno-automatic` given to both
sfort and gfortran (locals start as zero and keep their values between
calls, as old compilers did), 638 of 758 comparable programs pass (84.2%;
results_manifests_finit). None that passed before fails. 25 that stopped
at variables used before they are set now match gfortran; 19 that timed out
before pass, from sfort's changes since 2026-12-19, not the options. Past
the unset variables sfort finds bugs further on: test_nint and test_con
pass dummy arrays longer than their actual arguments, and polyominoes'
unset `mq`, made 0, empties `q`, whose index gfortran `-fcheck=all` also
reports (code-bugs.md). kmeans, walker_sample and pyramid_felippa_rule still
stop, since memory from ALLOCATE is not given a value; qr_solve and
test_zero differ in rounding.

## amiller-statistics

[amiller-statistics](https://github.com/Beliavsky/amiller-statistics) (commit
`b3ae8b3`) is an fpm package of Alan Miller's statistical routines: updating
least squares (`lsq`), subset selection, logistic and ridge regression,
nonnegative least squares, and running means, variances and medians. The
programs tested are its 10 tests (`test/`, which check their results and
print `PASS`) and its example (`example/simple_regression.f90`). Each
program's manifest lists `src/lsq.f90`, the other module of `src/` it uses,
if any, and the program; for example `test_subset_files.txt`:

```
amiller-statistics/src/lsq.f90
amiller-statistics/src/find_sub.f90
amiller-statistics/test/test_subset.f90
```

## amiller-geometry

[amiller-geometry](https://github.com/Beliavsky/amiller-geometry) (commit
`2cfac7f`) packages Alan Miller's 2-D convex hull routine: the external
subroutine `envelope` (`src/envelope.f90`) and a module with its interface
and a wrapper, `convex_hull` (`src/amiller_geometry.f90`). The programs
tested are its 2 tests (`test/`, which check their results and print
`PASS`) and its example (`example/convex_hull_example.f90`). Each
program's manifest lists the two sources of `src/` and the program; for
example `test_envelope_files.txt`:

```
amiller-geometry/src/envelope.f90
amiller-geometry/src/amiller_geometry.f90
amiller-geometry/test/test_envelope.f90
```

## amiller-polynomial-zeros

[amiller-polynomial-zeros](https://github.com/Beliavsky/amiller-polynomial-zeros)
(commit `b5521b3`) is Dario Bini's Aberth method for the zeros of a
polynomial, in Alan Miller's quadruple-precision adaptation. It depends on
[amiller-quad-precision](https://github.com/Beliavsky/amiller-quad-precision)
(commit `4bc2b1f`). The programs tested are its 3 tests (`test/`) and its
example (`example/poly20.f90`), each with the manifest

```
amiller-quad-precision/src/quadruple_precision.f90
amiller-quad-precision/src/quad_prec_complex.f90
amiller-polynomial-zeros/src/poly_zeroes.f90
amiller-polynomial-zeros/test/test_quadratic.f90
```

(the program last). gfortran builds and runs all 4. sfort rejects all 4:
`quadruple_precision` declares its numbers `REAL(real128)`, and sfort has
REAL kinds 4 and 8 only.

## AutoregressiveStochasticVolatility

[AutoregressiveStochasticVolatility](https://github.com/Beliavsky/AutoregressiveStochasticVolatility)
(commit `ef163fc`) simulates returns from an autoregressive log stochastic
volatility model with correlated innovations, fits the model ignoring the
correlation, and estimates the log volatility with a Kalman smoother. Its
Fortran is one program, `fortran/xarsv_smooth.f90` (754 lines in 7 files),
with the manifest of `fortran/compile.bat`:

```
fortran/kind.f90
fortran/constants.f90
fortran/random.f90
fortran/statistics.f90
fortran/arsv.f90
fortran/arsv_smooth.f90
fortran/xarsv_smooth.f90
```

It was run at full size, 2 sets of 10⁶ returns, with its seeds fixed by
`compare_manifests.py`. sfort's output equals gfortran's; sfort took 116 s,
the gfortran build 1.6 s.

## Calc

[Calc](https://github.com/Beliavsky/Calc) (commit `56694c9`) is an
interactive statistics interpreter, with probability distributions,
time-series models and GARCH fitting: 32,000 lines in 15 files. The programs
tested are the four its Makefiles build: `tests` (`Makefile_tests`),
`xgarch_sim`, `xgarch_sim_nonnormal` and the interpreter `xinterpret`
(`Makefile`), which with empty standard input reads no commands and writes
the empty session to `code.fi`. Each manifest lists the sources in the
Makefile's order, for example `xgarch_sim_files.txt`:

```
Calc/kind.f90
Calc/util.f90
Calc/gnuplot.f90
Calc/constants.f90
Calc/qsort.f90
Calc/random.f90
Calc/stats.f90
Calc/garch.f90
Calc/xgarch_sim.f90
```

`xgarch_sim` was run with `n = 2500` in place of 25000 observations, to keep
sfort's run short. sfort is slow to compile Calc: `sfort --check` of
`xinterpret` takes 145 seconds (see [ROADMAP.md](ROADMAP.md)).

## ChangePoint

[ChangePoint](https://github.com/Beliavsky/ChangePoint) (commit `c0b0c89`)
finds the split of a series into two parts with different means and tests
it with a permutation test. Its one program, `xsplit_data.f90`, has the
manifest of `compile.bat`:

```
ChangePoint/kind.f90
ChangePoint/random.f90
ChangePoint/split_data.f90
ChangePoint/xsplit_data.f90
```

sfort found an error in the previous commit (`9e3cf6f`) that gfortran does
not report: `compute_test_stats` declared `k`, `xmeans` and `mse`
INTENT(OUT) but read them on entry ("variable "k" is used before it is
defined"), and overwrote them in its permutation loop. With them INTENT(IN)
and the loop given variables of its own (`c0b0c89`), sfort's output equals
gfortran's.

## Changepoint-Library

[Changepoint-Library](https://github.com/Beliavsky/Changepoint-Library)
(commit `bb54cb1`, which has the fixes below) implements changepoint detection methods from R and
Python packages (PELT, binary segmentation, CROPS, BOCPD, CLaSP, RuLSIF,
strucchange and others): 238 files, 35,800 lines, with 206 programs. A
manifest per program was made from its USE statements.

All 206 compile with sfort after four fixes to sfort: parenthesized
structures `(x)` as values; an element of a variable passed to an
INTENT(IN) dummy beside the whole variable; ELEMENTAL type-bound
procedures called on arrays of objects (`d%to_str()`), with CLASS dummies;
and MATMUL with TRANSPOSE of a variable as an argument, which gfortran's
library gets as a view and sums in another order.

sfort then stopped with run-time errors in 9 programs, errors gfortran does
not report (its `-fcheck=all` reports those that are out-of-bounds
references). They were fixed in the library: MERGE and `.or.`/`.and.`
expressions that evaluate an element 0 or -1 (Fortran evaluates all their
operands, and does not short-circuit), arrays one element short, a dummy
`sz(:)` given an array `sz(0:n)` (so every element was read one place
off), and simulations given 1-based regime starts that the simulation
routines take as 0-based, which left elements undefined. With the fixes,
all 206 programs give gfortran's output. Seven of them take long under
sfort and were run with smaller sizes (`n`, segment lengths, replications
or intervals); `xcosts_mean_variance` differs only in lines reporting
elapsed time.

## DataFrame

[DataFrame](https://github.com/Beliavsky/DataFrame) (commit `1bd819f`) is
a data frame library: a table of REAL values with CHARACTER or date row
labels, CSV input and output, indexing, alignment, missing values and
statistics. It has 27 programs in 40 files (8,600 lines). A manifest per
program was made from its USE statements; `xdataframe_all.f90` holds its
own modules, so its manifest is that file alone. The 12 lists in the repo's
`src_lists` agree.

26 pass. Seven use `table.f90`, whose type `Table` has a deferred-length
CHARACTER array component, `character(len=:), allocatable :: columns(:)`;
since sfort supports those, 6 of them pass. The seventh,
`xdataframe_stats`, is rejected: `df_ret**[1,2]` applies an ELEMENTAL
operator with a structure result to an array, which sfort does not support
yet.

## fftpack

[fftpack](https://github.com/fortran-lang/fftpack) (commit `0fffe7c`) is a
module of interfaces, its submodules, and 50 external procedures from the
original FFTPACK (60 files). Each of its 6 tests and 5 examples was a
manifest of `src/rk.f90`, `src/fftpack.f90`, the other sources, and for the
tests [test-drive](https://github.com/fortran-lang/test-drive)'s
`src/testdrive.F90` (commit `791484a`), then the program.

None runs in sfort:

- The 6 tests stopped in test-drive, which sfort now runs (see
  [hs-sort](#hs-sort)); they now stop at the bugs in fftpack below.
- The 5 examples stop at bugs in fftpack (see [code-bugs.md](code-bugs.md)):
  the module's interface bodies declare 16 external procedures PURE that
  are not, with COMPLEX arguments where the procedures have REAL and other
  INTENTs. With PURE added to those definitions and `--complex-as-real`,
  they stop at the original FFTPACK's aliasing of arguments (the same work
  array passed as an INTENT(IN) and an INTENT(OUT) argument of `passb`),
  which sfort rejects. gfortran builds each file separately and sees none
  of these.

## hs-sort

[hs-sort](https://github.com/ivan-pi/hs-sort) (commit `48fc166`), sorting
routines in FORTRAN 77: its test program, built from its sources (three of
them fixed form), its test module and
[test-drive](https://github.com/fortran-lang/test-drive)'s
`src/testdrive.F90` (commit `791484a`), gives gfortran's output (3 tests
passed). test-drive needed ALLOCATABLE scalar dummies of derived type,
defaults of components given by structure constructors, OPTIONAL dummies
passed on to ones without INTENT(IN), unallocated actual arguments of
OPTIONAL dummies (absent), procedure pointer components of dummies and of
array elements passed as procedures; all added on 2026-12-13.

## MATH77

[MATH77](https://netlib.org/math/), Caltech/JPL's FORTRAN 77 library (512
routines in fixed form, and 248 demonstration drivers in `demo/`), from the
copy in `public_domain/github/math77`. Each driver was a manifest of the
library routines gfortran links into it (from a link map) and the driver.
Of the 248 (2026-12-16; one timed out in gfortran), 172 give gfortran's
output, 60 are rejected and 15 stop with a run-time error:

- 37 stop at `character*(*) A, B*n` (DMATP, DPRPL, DPLOT): CHARACTER
  entities of different lengths in one declaration with `*`, not
  supported then (supported since 2026-12-21, `char_entity_lengths_star`).
- 14 stop at a bug in DERF and SERF, which pass one variable for two
  dummies that are both assigned (see [code-bugs.md](code-bugs.md)).
- 6 stop at DATA for an object of a COMMON block that EQUIVALENCE lays an
  array over (the drivers of DIVA), 2 at EQUIVALENCE of arrays with each
  other (the driver of DILUPM), 1 at EQUIVALENCE of COMPLEX with REAL (the
  driver of CWOFZ): not supported yet.
- 13 stop at a call through a dummy procedure in DDASLX and SDASLX ("the
  procedure passed as DDASF does not match the arguments of this call"),
  not yet studied; 2 (DRDDASL7, DRSDASL7) at `RWORK(1)`, read before
  anything defines it, which looks like a bug in those drivers.

Supporting EQUIVALENCE with objects of COMMON blocks (MESS, DMESS and SMESS
lay an array over the scalars of `/CMESSI/` and index it; DINTM lays one
over `/DINTC/`), of CHARACTER variables, and CHARACTER objects in COMMON
took the passes from 144 to 172, with these, found on the way:

- a COMMON block named in several COMMON statements of a unit restarted
  its positions at each;
- a constant CHARACTER length of an array in a procedure was computed at
  run time;
- a DO variable that EQUIVALENCE shares storage with, a READ into a
  substring (`READ (SUNIT) BUF(5:LBUF)`), a CHARACTER scalar for an
  assumed-length CHARACTER array dummy (`CALL DMESS(MACT, 'T = $F$E',
  ...)` with `TEXT(*)*(*)`), and blanks inside an edit descriptor of a
  run-time format (`E13. 7E2`) were rejected; a statement function's
  argument with a subscript that EQUIVALENCE shares storage with was
  rejected.

Testing it found nine bugs in sfort, fixed on 2026-12-16:

- blanks between the digits of a number in fixed form (`.70710 67811
  86547 D0`), and before its exponent (`... 007 D+2`);
- a quote in column 72 continued by a quote, a doubled quote (also `'it'&`
  `&'s'` in free form);
- a whole array and an element of it as arguments of one call (`CALL
  DHTGEN(..., A(I,1), ..., A, ...)`) rejected as aliasing;
- a dummy passed on to a subroutine or function that only reads it counted
  as changed, so `CALL IERM1('DFMIN', MODE, ..., MODE, ...)` and `CALL
  DG7LIT(..., P, P, ...)` were rejected as aliasing;
- an array element passed through a dummy procedure with an implicit
  interface to an array dummy (`CALL DCALCR(N, P, X, NF, V(R1))`) was a
  run-time error;
- an arithmetic IF as the statement of a logical IF (`IF (K .EQ. 0) IF
  (E) 10, 20, 30`) and an array named END (`END(1) = BINIT`) were
  rejected;
- the Fortran backend dropped the blank at the end of a piece of a long
  CHARACTER literal it split across lines.

## NSWC library

The [NSWC Library of Mathematics Subroutines](https://github.com/Beliavsky/nswc)
(`nswc.f`, 1062 procedures in 106,000 lines of fixed form, with INTENT
added), with the test driver `xnswc.f` (179 checks of about 110 procedures
against values computed with mpmath). For tracking, both were split in
`c:\fortran\nswc_split` (see its README): a file per procedure, a program
per topic of the driver (16), manifests for `tools/compare_manifests.py`, and
`check_units.py`, which compiles each procedure with what it calls.

On 2026-12-17, sfort compiled 1052 of the 1062 procedures: it rejected 3
calls that pass one variable for two arguments, one of which the procedure
may define (DCFACT's `CALL CDIVID(1.D0, 0.D0, PR, PI, PR, PI)`, which the
standard forbids; INTRC1 and BLKTR1, which it allows there, but sfort cannot
tell), and 7 procedures call those. 15 of the 16 driver programs gave
gfortran's output; the driver of LLSQ and HFTI stopped at a bug in HFTI,
also found by `gfortran -fcheck=all`. With nswc.f then fixed (HFTI's
element past the end of its array, DCFACT's aliasing, BLKTR1's scalar for
array dummies; see [code-bugs.md](code-bugs.md)), sfort compiles all 1062
procedures, and the 16 driver programs give gfortran's output. So does
`sfort nswc.f xnswc.f`, the whole library and driver as one program, in 30
seconds (gfortran builds it in 30 seconds; sfort took 8 minutes until
2026-12-17, see below).

The original, `nswc_orig.f` (115,000 lines, no INTENT, which gfortran
compiles with `-std=legacy`), needed sfort to accept more FORTRAN 66 and 77
(on 2026-12-17): Hollerith edit descriptors in FORMAT statements
(`50H THE INITIAL APPROXIMATION ...`), ASSIGN and the assigned GO TO (48 and
16 of them), local variables named as external procedures elsewhere in the
file (KM, RK, F1), an implicitly typed scalar in EQUIVALENCE, a function
changing an implicitly typed dummy (QSUBA's RELERR, which sfort had taken to
be INTENT(IN)), and a function passed on to a subroutine that does not use
it (IEGS to ITERT). It then stops at the bugs nswc.f fixes: the two in
[code-bugs.md](code-bugs.md) found this way (INTRC1 passes one variable to
TVAL for two arguments it may define; COMPB gives PPADD the same storage as
a REAL and a COMPLEX array), BLKTR1's, and HFTI's at run time. With those
fixed in a scratch copy as in nswc.f, `sfort nswc_orig.f xnswc.f` prints
what gfortran's build prints, in 24 seconds. The Fortran backend translates
all of that copy (every procedure, none copied as written), and the 16
driver programs linked with the result print what they print with the
original. With every procedure in one file gfortran checks calls across
procedures: the translation first had 22 mismatches the original's
separate units hide. 14 were functions passed through an EXTERNAL dummy
without a type (QAGI1's F, QUAD's F), which the translation declared
without one, so a subroutine's under IMPLICIT NONE; such a dummy now gets
the type of the procedure it reaches (`typed_external_dummies`). The other
8 are the code's, both in [code-bugs.md](code-bugs.md): IEGS and LEAVE
pass the function RHFCN to ITERT's REAL dummy, which it never uses, and
DCBCRT passes 2 elements for DQDCRT's ZR(3) and ZI(3). So the result
compiles with `-std=legacy`, not without; `sfort -std=legacy --compile`
passes that on, and builds a driver with the library in one step.
Since 2026-12-18 the translation puts the procedures in one module,
`nswc_orig_procs`, so that every call has an explicit interface: all but
ITERT, which stays external because IEGS and LEAVE pass it a procedure.
gfortran compiles the whole library so with `-std=legacy` (without it,
DQDCRT's 2 errors remain), and each of the 16 drivers, translated and
built with the library in one step (`sfort -std=legacy --compile x.f
checks.f nswc_orig.f`), prints what it prints with the original
(`--keep-external` gives the earlier translation, which drivers compiled
apart link with). With `--interfaces` the procedures stay external and a
module, `nswc_orig_interfaces`, gives interfaces for all but ITERT: the
library compiles with `-std=legacy`, and the 16 drivers, compiled apart and
unchanged, link with it and print what they print with the original.
910 of its procedures are declared PURE (97 until dummies changed only
on some paths got INTENT(INOUT), no call in the library passing one a
constant; 644 until arrays DATA gives element by element, as IPMPAR's
machine constants and the series coefficients of DPDAW, became named
constants). Of the others, 93 have a dummy procedure, 18 change a COMMON
variable, 16 call one that is not pure, 11 are functions that change a
dummy, 9 keep values from DATA in a variable, 2 do I/O and 1 STOP. Few
dummy procedures get an abstract interface (7, with 4 interfaces): most
are entry points' (QAGI's F), which only the library's users reach, and
FISHPACK passes REAL arrays to the COMPLEX ones of the procedures it
passes. With `--procedure-interfaces=all` 22 dummies get one, from 17
interfaces, 13 of them assumed, and 919 procedures are PURE; the library
still compiles. With `--elemental=impure`, 194 procedures are PURE ELEMENTAL
and 23 IMPURE ELEMENTAL; of the rest, 759 have an array dummy, 83 a dummy
procedure, and 2 are passed as arguments. The 16 drivers, translated with
the library in one step, print what they print with the original. Compiling it took 200 seconds
until a table of the file's procedures replaced the scan of all of them
for each name that the analysis of which dummies a call may change met
(nswc.f: 30 to 20 seconds).

The Fortran backend translates the whole library at once, all 1062
procedures in under a minute (it took 15 to 20 minutes until 2026-12-17):
every procedure translated (until 2026-12-17 the 53 with COMMON were
copied as written). 12 of its 14 COMMON blocks become modules the
procedures USE; /DEBDF1/ (laid out three ways) and /COMDIF/ (an
EQUIVALENCE over it in ADCOMP) stay COMMON. gfortran compiles the
result, and the 16 driver programs linked with it print exactly what they
print with the original (179 checks). The source declares the INTENT of
most dummy arguments; for those without one the backend adds about 360
INTENT(IN), 116 INTENT(INOUT) and a few INTENT(OUT) declarations. 1988 GO TOs remain in the
procedures (1832 of them in the 1009 translated before COMMON was; 3180
before, on 2026-12-17, blocks
reached by one GO TO were moved there, small blocks ending with RETURN or
STOP copied to each GO TO reaching them, GO TOs leaving DO loops made
CYCLE and EXIT, and GO TOs where control goes next anyway left out); most
of those left jump forward past statements to a label several GO TOs
share.

Compared on 2026-12-21 with the repository's own modernization (Python
passes, `nswc_mod.f90`): the library alone (`--keep-unused --elemental`)
has 915 PURE procedures, 206 of them ELEMENTAL, against that version's
689 and 175; every procedure that version declares PURE is PURE in
sfort's too (the 9 it lists apart are statement functions, internal PURE
functions in both). The translation compiles with `-std=f2018` once the
backend stopped repeating an INTRINSIC statement the source has (DERFI's
`INTRINSIC ERF`, where the library defines its own ERF), and with
`--keep-external` the repository's 52 numerical tests
(`tools/validate_sources.py`, linked with `-ffpe-trap=invalid,zero,overflow`)
print exactly what they print with `nswc.f90`. Its COMMON blocks stay
COMMON (1103 obsolescence warnings), since a library without a main
program keeps them for its callers; that version makes them private
module variables.

Its size (1062 procedures, 106,000 lines) showed costs that grew with the
square of a program's size, fixed on 2026-12-17: looking a name up scanned
every symbol of the program (in the compiler and in the backend's typing),
each constant in a declaration ran the VM, which sets up storage for the
whole program compiled so far, walks of one procedure's statements cleared
marks for every node of the program, and the backend appended each line to
the text written so far.

Testing it found, fixed on 2026-12-16:

- one array passed twice, as whole array and element or as two elements, to
  array dummies with INTENT (`CALL H12(..., A(I,1), ..., A, ...)`, `CALL
  RFFTB1(N, R, WSAVE, WSAVE(N+1), ...)`, `CALL SCOPY(N, X, 0, X, 1)`) was
  rejected as aliasing, though the dummies share the actual's storage as in
  compiled code (22 procedures);
- a scalar for an INTENT(IN) dummy and for one without INTENT (`CALL
  HYBRD(FCN, N, ..., N, ...)`), and a dummy used in the subscripts of an
  array (`CABS1(A(N,N))` in CGEFA), were taken as aliasing that may change
  it (4).

Then, fixed on 2026-12-17:

- a dummy given only a type and referenced as a function (`REAL F`, then
  `F(X)`, in QXRRD, CPSC, BSRH, SEPDE) was taken as a scalar (6, and the
  units calling them);
- in fixed form, blanks between a REAL's exponent letter and its digits
  (`0.7745966692E 00`, QUAD), in an exponent split across a continuation line
  (PLEM), and between an operator's letters and its closing point
  (`L .EQ .NA`, SCHUR) were significant;
- EQUIVALENCE of arrays with each other, given values by DATA in pieces
  (ASJY);
- a reference to ERF or GAMMA that the unit does not declare took the
  library's function of that name instead of the intrinsic, as the standard
  has it (AERF, GRATIO, RCOMP);
- with the whole library: a variable in COMMON named like a function of the
  library (SI in FXSHFR) was taken as the function; a COMMON block laid out
  differently in different units (LSODE's /DEBDF1/: `RLS(218), ILS(33)` in
  the routines that save and restore it) was an error; a LOGICAL FUNCTION's
  base type was followed as a node of the syntax tree, which made a variable
  COS1 of SWPTST the function COS1 of another unit;
- the Fortran backend wrote SAVE for an external function declared with a
  variable that DATA gives a value (RKFS), and copied as written the units
  with typed dummy functions or dummy subroutines without EXTERNAL.

Writing the driver showed that gfortran takes `DOUBLE PRECISION DERF, DGAMMA`
without EXTERNAL as its own extension intrinsics, not the program's
functions of those names; sfort takes the program's. So does DRCOMP's
DGAMMA in nswc.f itself, compiled by gfortran.

## minpack

[minpack](https://github.com/fortran-lang/minpack) (commit `c0b5aea`), the
modernized MINPACK for nonlinear equations and nonlinear least squares, is
one module, `src/minpack.f90` (3832 lines). Each of its 6 tests and 5
examples was a manifest of that module and the program
(`src/minpack_capi.f90`, the C interface, and the C test are left out):

```
src/minpack.f90
test/test_hybrd.f90
```

All 11 give gfortran's output byte for byte. The tests, which run each
solver on the standard set of problems from several starting points, take
11 to 15 s in sfort (0.4 s built by gfortran); the examples about 1 s.
`sfort -std=f2018 --check` accepts all of them, as gfortran does.

## Containers and generic programming

The projects of the [Containers and Generic Programming](https://beliavsky.github.io/Fortran-code-on-GitHub/#containers-and-generic-programming)
section of *Fortran code on GitHub*: 69 listed, 68 cloned (DataFort's
repository no longer exists) at their default branches on 2026-12-11.
DataFrame is reported above. Manifests were generated from the sources: one
per main program, with the files of the modules it uses (in dependency
order) and of the external procedures it calls. FIAT (pFUnit tests),
Fortran_competitive_library (fypp templates), fortran-list, array_range
and fstack (modules without a main program) have no program to run.

Of 391 programs in the other 63 projects, gfortran 17 builds and runs 105
the same way each time, and 72 of those pass with sfort: M_anything (24 of
26, all but the two `fid` programs, since REAL kind 16 on 2026-12-16),
rearrayfx (1 of 1), fortran_hash_table (2 of 3) and fortran-elements' `test_dict` (since
2026-12-13), multidim_loop_iterator (3 of 3), FMacro (1 of 1), fortran_vector of
Euler-37 (1 of 1; its `check`, which prints timings, takes minutes for its
quadratic `x=[x,i]` loop), fortranDF (2 of 2; `main` crashed sfort, a freed
component's storage reused with a stale rank, until 2026-12-14), M_flatten (7 of 7: `alt4` since
fixes of 2026-12-12, the other 6 since POINTER results that alias their
target, 2026-12-14), MAC (5 of 6 since 2026-12-14: type-bound calls in
array bounds, CLASS INTENT(OUT) dummies), yaftree (7 of 7 since
2026-12-14: CLASS(*) function results and pointers to objects, SAME_TYPE_AS,
procedure pointer component defaults, TRANSFER of CLASS(*), implied-shape
PARAMETER arrays of derived type, ASSOCIATE with arrays of derived type,
arrays of structures with CLASS(*) components, MOVE_ALLOC to CLASS(*)), VectorClass (1 of 1; RETURN in its main
program since 2026-12-14), mheap (1 of 1), quadtree-fortran (2 of 2 since 2026-12-14: an
ALLOCATABLE array component of the type's own type), flist's `linked_list_test` (since 2026-12-14: ALLOCATE of
an associated CLASS(*) pointer keeps the old target, finalization of
CLASS(*) objects by their dynamic type), farena (1 of 1 since 2026-12-14: SIZE(KIND=), and pointers
into the arena's ALLOCATABLE components, which CLASS dummies of a TARGET
variable passed whole now point into), fxarray's `test_Parallel_Kinds` (since 2026-12-14: the
handle of a module's TARGET variable held in a heap comes with it through
USE ONLY and a default PRIVATE), enumul (4 of 4; `openclose` and `readwrite` since 2026-12-14:
initial values from components of named constants, implied-shape arrays
with lower bounds), gFTL's two cmake probes (scalar POINTER
function results into a CLASS dummy's component, by 2026-12-14), and one or
two programs each of Fortran-Linked-List, list, collections and
ClassicalDataStructuresF95 (the last two and fortranDF's `main` since
fixes of 2026-12-12).

The other 33, by cause (the number of programs, and examples):

- Not supported yet:
  - COMPLEX kind 16 (1: PolyCon's `container_test`, which stopped at
    gfortran's BACKTRACE extension until 2026-12-14). (The 24 M_anything
    programs, whose module uses REAL kind 16 unless built by flang or
    NVIDIA's compiler, pass since 2026-12-16.)
  - C_LOC of a CLASS object (fortran-elements' `test_testobj`, which
    prints addresses). (M_flatten's 6, whose `flatten` returns a pointer
    to its argument that callers change it through, pass since
    2026-12-14.)
  - Pointers to elements of array components, `item_at => self%items(i)`
    (fortran-elements' `test_list`, whose CLASS(*) components of elements
    of an ALLOCATABLE array component work since 2026-12-14), arrays of
    CLASS(*) (2: any).
  - Defined input/output (1: flinkedlist; its
    other program, whose POINTER component names a type defined later,
    which works since 2026-12-14, stops at array results of a type with
    POINTER components).
  - Finalization of a function result in a specification expression (1:
    smart-pointers' `specification_expression_finalization`, which tests
    just that).
- Not errors in sfort:
  - fxarray `test_Topology` assigns a function result of 2 elements to an
    array of 3 (`mem_shape = topo%get_memory_shape()`): "array shapes do
    not conform: (3) and (2)". ifx `/check:all` reports the same; gfortran
    `-fcheck=all` misses it and reads past the result.
  - murmur3f and fdict's `crt_hash_basis` compute hashes with INTEGER
    overflow, which sfort reports; `-fwrapv` gives gfortran's wrapping.
    So does MAC's `Integer_Overflow_Happens`, whose check of a
    container's size relies on PRODUCT wrapping around (see
    [code-bugs.md](code-bugs.md)); with `-fwrapv` it matches. So do
    fortran_hash_table's `test_01` and fhash's 6 programs (FNV hashes):
    with `-fwrapv`, `test_01` and every fhash program match, except fhash's
    benchmark, which takes longer than the comparison allows under gfortran
    too. fhash needed, by 2026-12-15, pointers to components of structures
    (`data => node%value`), heaps for its table type (an ALLOCATABLE array
    component of nodes with CLASS and POINTER components), pointers to its
    table through a TARGET dummy (its iterator) and CLASS(*) pointers to
    INTEGER and CHARACTER variables through TARGET CLASS(*) dummies (its
    pointer mode): see
    [ROADMAP.md](ROADMAP.md#pointers-to-derived-type-components-done-for-fhash).
  - M_anything's `fid` programs print the compiler's version and options.
  - PolyCon's `stack` (which needed BACKTRACE, MOLD= for a CLASS component
    of an object in a heap and ALLOCATABLE CLASS function results, all
    since 2026-12-14) copies a container's storage before anything is
    stored in it (see [code-bugs.md](code-bugs.md)).
  - FTObjectLibrary has preprocessor lines in a `.f90` file (sfort
    needs `-cpp` or a `.F90` name).
  - Fortran-Linked-List's `test` and `Test_Program_2` read a length from
    standard input. Given one, they run since 2026-12-16, when sfort gained
    gfortran's RAND and SRAND (with gfortran's numbers; see
    [gnu-extensions.md](gnu-extensions.md)) and function results whose
    array component has CLASS(*) elements. `test` prints only CPU times,
    which differ from run to run. `Test_Program_2` takes `j = rand()*length`
    as an index, which is 0 for small numbers: sfort stops with "index 0 is
    outside the bounds", gfortran crashes (see [code-bugs.md](code-bugs.md)).

The 286 programs that cannot be compared need what the manifests do not
give: packages that fpm downloads (test-drive, fassert, M_framework,
M_strings, PENF, stdlib), MPI, HDF5 or Intel's IFPORT (fll, flit, fxarray,
FPL, M_hashkeys, maps and others); include files or modules generated by
the project's build (gFTL, FTL, formal, FortranTemplates); C sources (the
bindings of jordan4ibanez, enhanced-allocatables); or they are rejected by
gfortran 17 itself (pure functions with polymorphic allocatable results,
C_LOC of a polymorphic object, the F202Y syntax of Traits-for-Fortran).
The programs gfortran 17 builds but crashes on include smart-pointers'
other 2 (heap corruption); sfort runs their DEFERRED NOPASS bindings
since 2026-12-15 and stops at CLASS pointer components to types with
POINTER components.

## urbanjost's packages

Sixteen of John Urban's Fortran packages that are mostly free of C,
graphics and terminal code, cloned at their default branches on
2026-12-12: M_CLI2, M_LA, M_calculator, M_factor, M_fixedform, M_io,
M_isolatin, M_list, M_match, M_orderpack, M_overload, M_random, M_sets,
M_sort, M_strings and M_ucs4 (M_anything and M_flatten are reported
above). One manifest per main program (examples, tests and apps), from
`src/`; the copies of the sources under `docs/fpm-ford/` are left out.
M_strings needs `include/define_compiler.inc` beside its source.

Of 347 programs, gfortran 17 builds and runs 296 the same way each time
(most of the others are tests that need M_framework), and 224 pass:
M_overload 10 of 11 (since REAL kind 16, 2026-12-16; its `fid` prints the
compiler's version), M_CLI2 26 of 32, M_factor 5 of 5, M_io 24 of 31, M_match 4 of 4, M_list 8
of 9, M_orderpack 24 of 26, M_random 14 of 15, M_sort 7 of 8, M_strings 99
of 113 (since C pointers, 2026-12-13; 2 programs were not run), M_fixedform
2 of 4, and one of M_ucs4. Eight M_strings programs stop at sfort's
run-time checks, all for bugs in M_strings (see
[code-bugs.md](code-bugs.md)): INTEGER overflow in `demo_itri` and
`test_atoi`, substrings out of range in `demo_paragraph` and
`demo_percent_decode`, undefined variables in `demo_split2020` and
`demo_string_to_value`, an actual array too small in `demo_delim`, LEN of an
absent argument in `demo_notabs`. `gfortran_bug` prints differently because
gfortran is wrong (see [compiler-bugs.md](compiler-bugs.md)); sfort's output
is the one the program's comments give as right. Since a package's module is in all
its programs, one problem in it stops them all:

- Not supported yet:
  - POINTER components of deferred-length CHARACTER (M_fixedform's
    bootstrap `fpm.F90`; `prep.f90` has preprocessor lines in a `.f90`
    file).
- Added on 2026-12-14: namelist input of a whole structure, `dot=10,20,"green"`
  (M_CLI2's `demo11`); CHARACTER literals with a kind, `tfc_'\'`, components
  of a structure constant in another constant's value, and an `&` followed
  by `! ...` inside a literal, which is part of it (M_fixedform's bootstrap
  `fpm-man.f90` passes, `fpm.F90` stops at the gap above).
  - CHARACTER kind 4, ISO 10646 (14 of M_ucs4).
  - Calls of C functions through BIND(C) interfaces (M_io's `getchar` and
    `putchar`: 3 of M_io).
  - EQUIVALENCE of REAL(8) with LOGICAL (M_LA's 3, which stopped at REAL
    kind 16 until 2026-12-16, as M_overload's did).
  - EQUIVALENCE of CHARACTER variables (1 of M_strings).
  - M_ucs4: 12 programs stop at "unexpected text at end of statement,
    found a character literal" (not yet looked into).
- Added on 2026-12-12: INTEGER kinds 1 and 2 (which stopped 107 of
  M_strings and M_sort), KIND= of IACHAR and the other CHARACTER intrinsics
  (M_strings), and `type(real(kind=real32))` declarations (M_sort). Those
  programs now stop at the gaps above. Then dummy arrays of CLASS(*)
  (which stopped 30 of M_CLI2 and 7 of M_sort), with SELECT TYPE on them
  and generics with CLASS(*) dummies; an undefined actual for an
  INTENT(OUT) CLASS(*) dummy; STORAGE_SIZE of CLASS(*) by its dynamic
  type; INTENT(OUT) arguments of IMPURE ELEMENTAL functions; and
  ALLOCATE (s, MOLD=t) of a deferred-length string (M_strings). Then
  arrays of rank 2 passed to ELEMENTAL subroutines and substrings of array
  sections, `s(:)(:n)` (1 of M_sort each).
- Bugs in the code (see [code-bugs.md](code-bugs.md)): M_orderpack's
  `example/package.f90` prints elements that an INTENT(OUT) argument left
  undefined; M_io's `get_arg_character` references an absent OPTIONAL
  argument, and `demo_get_next_char` opens a unit never given a value.
- Not comparable: M_io's `demo_get_env` runs itself again with
  `execute_command_line`, and `demo_rd` loops at the end of its input
  (gfortran's build crashes there).
- Added on 2026-12-12 too: `SELECTED_CHAR_KIND` (which stopped 27 of
  M_orderpack). Then for M_io (which all 28 of its programs needed): POS=
  in unformatted READ and WRITE on streams; NEXTREC=, NAMED=, ENCODING=,
  PENDING= and ASYNCHRONOUS= in INQUIRE; a call of a BIND(C) function as a
  run-time error, reached only if it is executed; TYPE IS (real(real128))
  accepted as a branch never taken; and OPEN of a preconnected unit to
  change its modes, `open(unit=stdin, pad='yes')`.
- sfort bugs fixed on 2026-12-12:
  - M_orderpack: `real(kind(x)) :: y` in a procedure, KIND of a variable
    in a declaration, was rejected.
  - M_io: the kind of a function's result, `integer(kind=c_int) function
    f()`, could not name what the function's USE or IMPORT gives; and an
    absent OPTIONAL argument passed on to an OPTIONAL CLASS(*) dummy was
    read.
  - An interface body or function whose type has a keyword selector,
    `integer(kind=c_int) function f(...)`, was not recognized (M_io's
    interfaces to C functions).
- Copies without REAL kind 16, to see what stops them next (not the
  published code; the figures above stay as they are): M_strings without
  `c2s` and with `FLOAT128` undefined in `define_compiler.inc`, M_overload
  without `sign_real128`, M_LA without its `*_real128` procedures. With
  the fixes below, M_strings passes 98 of 109 and M_overload 9 of 10 (the
  other prints the compiler's version);
  M_LA's 3 stop at EQUIVALENCE of REAL(8) with LOGICAL (not supported).
  What remains: in M_strings, EQUIVALENCE of CHARACTER (1), INTEGER
  overflow (2), a timeout (`time_atoi`, 1), and an output difference in
  `gfortran_bug`, which tests a gfortran bug (1); six more are bugs in the
  code (see [code-bugs.md](code-bugs.md)): a dummy array larger than its
  actual, substrings outside their strings (one after a reallocation that
  gfortran wrongly leaves out, see [compiler-bugs.md](compiler-bugs.md)),
  and three variables used undefined.
  sfort bugs these copies found, fixed on 2026-12-12:
  - A RECURSIVE procedure with a CLASS(*) array dummy lost the dummy's
    CLASS(*) in its frame (105 of M_strings, in `str_one`).
  - `intrinsic :: abs` and `public :: abs` in a module: the intrinsic
    was "not an entity of the module" (9 of M_overload).
  - A type-bound function's result passed to a CLASS dummy, `p(s%upper())`,
    crashed sfort (M_strings' `demo_M_strings__oop`).
  - IOSTAT= of an internal WRITE that succeeds was left undefined, not 0
    (3 of M_strings).
  - A dummy without INTENT set only by NEWUNIT=, IOSTAT=, IOMSG=, SIZE=
    or an INQUIRE result was not passed back (M_strings' `demo_notabs`).
  - `z%re` was compiled as a call of REAL that the module's own generic
    REAL (for CLASS(*)) took (2 of M_overload).
  - `use iso_fortran_env, only: integer_kinds`: the F2008 arrays of kinds
    were missing (2 of M_overload).
  - Added: ELEMENTAL functions of CLASS(*) dummies called with arrays,
    `dble([.false., .true.])` (2 of M_overload).
  - Added (2026-12-13): Z editing of a CHARACTER output item, a gfortran
    extension (an error with `-std=`), in M_strings' `percent_encode`;
    IOSTAT= for an internal WRITE longer than its variable; CHARACTER
    arrays as internal files; LEN of an undefined array element or
    substring, which was "used before it is defined".
  - M_list: a component of an INTENT(IN) dummy, `self%key`, passed to an
    ALLOCATABLE dummy without INTENT was rejected; and ALLOCATE
    (character(len=n) :: x(m)) fixed the length of a deferred-length
    array, so that a later assignment could not change it.
  - M_calculator: `real, external :: c`, never referenced, was rejected.
  - M_match: `intrinsic char` in a procedure did not hide the module's
    constant CHAR.
  - An ALLOCATABLE `character(len=1)` array result had elements of length
    0, so TRANSFER to it as MOLD failed (M_sort's `swap_any`).
  - A format given at run time was replaced by the run-time format of a
    WRITE or READ in a function called in the output list (M_CLI2's
    `print all, ..., rget('x')`); sfort could crash.
- Not errors in sfort: M_calculator (7) reads `ierr` after passing it to
  the INTENT(OUT) dummy of `squeeze_`, which sets it only on an error, so
  it is undefined; M_list's `app/main.f90` takes SIZE of an unallocated
  array (both in [code-bugs.md](code-bugs.md)). M_random's `demo_random_kiss64` relies on INTEGER
  overflow wrapping (`-fwrapv`); the `fid` programs print the compiler's
  version; `demo_filedelete` and `demo_fileopen` depend on the files
  present. Five M_CLI2 programs (`demo16` and four tests) run themselves
  again with EXECUTE_COMMAND_LINE, taking their name from
  `get_command_argument(0)`, which under sfort is sfort itself, so the
  child waits in the REPL.

## fortran-bug-checks

[fortran-bug-checks](https://github.com/danielpuri1901/fortran-bug-checks)
(commit c4b9598) plants 390 bugs in a modern rewrite of ten SLATEC
routines and records which give a wrong output. Its deterministic checks
(the 17 boundary cases and the SLATEC quick checks test10, test12 and
test31) give the same call logs under sfort as under gfortran, once three
bugs in what they run are worked around (in [code-bugs.md](code-bugs.md)),
and once two false errors in sfort were fixed (an alias check that did not
follow USE, and assumed-size dummies ending inside their last column).
Its random tests and witness search draw other numbers under sfort, which
uses gfortran's own RANDOM_NUMBER: gfortran calls the function in
`irad = 2**pick(1, 4)` three times (a gfortran bug, in
[compiler-bugs.md](compiler-bugs.md)). With the call taken out of the
exponent, the random checks give gfortran's call logs.

[`tools/bug_checks_warnings.py`](../tools/bug_checks_warnings.py) counts the
warnings (`-Wextra`) in the procedure each patch changes, on 2026-12-28:

| Warning | Wrong output (185) | No difference (141) |
|---|---:|---:|
| conversion | 40 | 46 |
| shadow | 29 | 0 |
| maybe-uninitialized | 18 | 0 |
| implicit-save | 13 | 6 |
| integer-division | 4 | 4 |
| unused-but-set-variable | 4 | 0 |
| precision-loss | 3 | 1 |
| any | 84 | 54 |

gfortran `-Wall -Wextra -Wconversion` adds a warning anywhere for 56 of the
185. `-Wshadow` was added for the 29 "local copy" bugs (a procedure
declares its own `radix`, hiding the module's); no warning can catch the
78 changed limits (`<` for `<=`) or the 24 swapped module variables.
`-Wconversion` fires as often on harmless changes as on harmful ones.
At run time (bugs 1 to 114, the jobs above), sfort stops 11 of the 30 with
a wrong output with an INTEGER(2) overflow, which gfortran wraps silently;
7 of them escape the SLATEC quick checks.

## Adding a code

Any collection of programs can be compared this way. Write a manifest per
program, `name_files.txt`, listing its sources in compilation order, then
run `python tools/compare_manifests.py DIR` (see `--help`, including
`--sfort-flags` and `--gfortran-flags`).
