# Burkardt's codes in single precision

How many of the Burkardt modules the backend writes (`tools/burkardt_modules.py`)
still build and give sensible results when their kind is made single
precision: a measure of how precision-generic they are, the first step of
the plan in `todo.md` ("Backend: precision-generic code"). The results are
not published and are not expected to match the double-precision output.

## Method

`tools/burkardt_single_precision.py MODULES WORK` builds each test with its
libraries twice with gfortran: as written, and with every
`kind(<literal with a d exponent>)` changed to an e exponent, so that
`rk = kind(1.0d+00)` becomes `kind(1.0e+00)` (and `dp` of `sfort_kinds`
too). Both are run, and their numbers compared to about 1e-3 relative.
This depends on the backend writing double-precision literals with the
kind's name (`1.0_rk`), and the largest, smallest normal and epsilon values
as `huge(1.0_rk)`, `tiny(1.0_rk)` and `epsilon(1.0_rk)` (2027-01-01).

## Results (2027-01-01, 559 tests)

| Result | Tests |
|---|---|
| Same output | 98 |
| Agrees to about 1e-3 | 165 |
| Differs in some numbers | 152 |
| Differs in layout (number of values or lines) | 43 |
| Single fails to build | 84 |
| Exit status differs | 9 |
| Single times out | 3 |
| Double fails to build | 3 |
| No test file | 2 |

263 tests run correctly in single precision.

**Fails to build (84).** 83 from a double-precision constant too large for
single. After the `huge` rewrite, the first such constant is:

- in 52 tests, r8lib's table of factorials up to 50! (`0.3041409320171338e65`),
  which single precision cannot hold: r8lib is double precision by purpose,
  so every test using it is out of reach, whatever its own code does;
- in 18, `frtbig = 2.25e76` of the log-gamma code (asa266 and its copies);
- the others sentinels chosen by the author: `8.988465674311579e307`
  (half the largest double, `d1mach`), `1.79e308`, `1.0e308`, `1.0e75`,
  `3.0e-78`.

These are values the author chose; the backend does not change them. The
remaining failure (polyominoes) is an INTEGER(8) constant, unrelated to
REAL.

**Differs (152) and differs in layout (43).** Mostly what single precision
does: about 7 digits, so iterations, long sums and Monte Carlo runs drift
beyond 1e-3, and iterative methods take a different number of steps. Not
yet sampled for hard-coded double precision (`dble(x)`, constants).

**Exit status differs (9), times out (3).** The ODE solvers
backward_euler, bdf2, midpoint, rk1_implicit, rk2_implicit, trapezoidal,
three_body_ode, and quadmom and hyper_2f1 stop with an error; beta_nc,
cvtp and sandia_cvt run past 120 s. Probably tolerances single precision
cannot meet (a Newton iteration's, in fsolve); not confirmed.

**Double fails to build (3).** fd1d_predator_prey, flame_exact and
logistic_exact: their tests are copied as written (the backend does not
translate interface bodies yet), so they call their libraries as external
procedures with no USE; the checker now links the library of the test's
name for them.

## Next

- A warning for REAL constants that overflow a smaller kind, so such
  sentinels are found without a single-precision build.
- Sample the differing tests for hard-coded double precision.
- `--real-kind`, then several precisions sharing an interface (`todo.md`).
