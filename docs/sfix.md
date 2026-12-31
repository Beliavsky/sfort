# sfix

sfix rewrites a Fortran source file in small, local ways and keeps the rest
of it as written: comments, layout, case, line endings, fixed or free form.
It is built with sfort (`fpm build` makes both) and shares its lexer and
parser.

```sh
sfix --all old.f -o new.f          # every transformation
sfix --enddo --verbose old.f       # one, saying what it did and did not do
```

The result goes to standard output, or to the file `-o` names; the source is
never changed in place. The form comes from the extension (`.f`, `.for`,
`.f77`, `.ftn` are fixed form), or `-ffixed-form` / `-ffree-form`. One file
is rewritten at a time; the files its INCLUDE lines name are not.

## Transformations

| Option | What it does |
|---|---|
| `--enddo` | DO loops ended by a labeled statement written with END DO |
| `--double-colon` | `::` in type declarations without it |
| `--intrinsic-keywords` | arguments of intrinsics such as DIM and KIND given by position written with their keywords |
| `--all` | all of them |

**`--enddo`.** `DO 10 I = 1, N ... 10 CONTINUE` becomes `DO I = 1, N ...
END DO`: the label goes from the DO statement (and the comma after it,
`DO 10, I = ...`), and the CONTINUE becomes END DO, written under its DO.
A loop ending on another statement (`10 A(I) = 0`, deleted in F2018) keeps
it and gets an END DO after it; loops sharing a label each get their own.
Where a GO TO inside the loop names the label, it stays on the END DO
(`10 END DO`: branching there goes on with the next iteration, as before).
A loop is left as written where a branch from outside it names its label,
or where loops sharing a label are branched to.

**`--double-colon`.** `REAL X, Y(10)` becomes `REAL :: X, Y(10)`, also in
derived types and interface bodies; `REAL*8 X` becomes `REAL*8 :: X`.

**`--intrinsic-keywords`.** `SUM(A, 1)` becomes `SUM(A, DIM=1)`,
`INT(X, 8)` becomes `INT(X, KIND=8)`, `INDEX(S, T, .TRUE.)` becomes
`INDEX(S, T, BACK=.TRUE.)`: the optional arguments that name what they are
(DIM, KIND, MASK, BACK, NCOPIES, BOUNDARY) and every argument after them,
in the keywords' case of the intrinsic's name. sfix types the file as
sfort's Fortran backend does, which tells an intrinsic from a function or
array of the same name, and a MASK given second (`SUM(X, M)`) from a DIM.
A file that uses modules of other files gets them with `--context FILE`
(free form, in the order of compilation; read, not changed): without them
the units using those modules cannot be typed, and their calls stay as
written. `--verbose` lists the units typing could not follow and why (as
ASSOCIATE). sfort's own sources were rewritten this way, with the other
sources as context: 961 calls; the 83 in units typing could not follow,
all of `REAL(X, DP)` and `INT(X, I8)` form, were done by hand.

## How it works

Each transformation walks sfort's syntax tree and proposes edits of the
text, at a line and column of the original, after checking that the text
there is what it expects (`sfix/sfix_passes.f90`). The edits come in groups,
one per loop or declaration, applied whole or not at all
(`sfix/sfix_edits.f90`): a group is dropped where a line it changes would
pass column 72 in fixed form (what follows column 72, such as sequence
numbers, keeps its columns: a line is padded or gives up blanks before it)
or column 132 in free form, or where a fixed-form line has a tab.
`--verbose` lists every group, and why one was not done.

## Tests

`tests/sfix/name.f90` (or `.f`) with its options in a first comment
(`! SFIX-OPTIONS: --enddo`, `C SFIX-OPTIONS:` in fixed form) and the exact
output in `name.expected`; where the file has a main program, the original
and the result are also built with gfortran and must print the same
(`python tests/run_tests.py -k sfix/`).

Checked on published code: the NSWC library (nswc_orig.f, about 100,000
lines of fixed form) rewritten with `--all` compiles, and the 16 drivers
linked with it print what they print with the original. 4204 of its 4206
labeled DO loops get END DO (2 share a label a GO TO names), and 2360 of
its 2406 declarations get `::` (46 lines would pass column 72).
