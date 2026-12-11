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

## Adding a code

Any collection of programs can be compared this way. Write a manifest per
program, `name_files.txt`, listing its sources in compilation order, then
run `python tools/compare_manifests.py DIR` (see `--help`, including
`--sfort-flags` and `--gfortran-flags`).
