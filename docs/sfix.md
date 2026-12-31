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
| `--all` | all of them (but `--prune`) |
| `--prune` | external procedures that nothing reached from the main program names removed |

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

**`--prune`.** The external procedures nothing in the program can call
are removed, each with the comments and blank lines between it and the
unit before it (usually its description; for the file's first unit, those
from the last blank line, so a comment heading the file stays). Nothing
else changes. A procedure stays when a unit that stays names it anywhere:
in a CALL, a function reference, an argument, an EXTERNAL statement or an
interface body. That rule is conservative: a variable with a procedure's
name keeps it. The main program, modules and BLOCK DATA always stay, and
so do module procedures (a later stage may remove unused PRIVATE ones).
The program's other files are given with `--context FILE` (fixed or free
form by the extension, in the order of compilation); they count in what is
reached but are not changed, so to prune several files run sfix on each
with the others as context. Without a main program in any of the files it
stops with an error. `--list` writes `keep NAME lines A-B` or
`remove NAME lines A-B` for each procedure, and changes nothing.

```sh
sfix --prune --list --context xnswc.f nswc.f       # what would go
sfix --prune --context xnswc.f nswc.f -o small.f   # NSWC with what xnswc.f uses
```

NSWC (106,755 lines, 1062 procedures) pruned for its x_quad driver keeps 16
procedures in 3199 lines, in 1.5 s; pruned for its test program xnswc.f it
keeps 20,325 lines, and the program built with gfortran passes all 179 of
its checks. sfort itself compiles only the procedures a program reaches
with `--reached-only`, by the same rule.

## How it works

Each transformation walks sfort's syntax tree and proposes edits of the
text, at a line and column of the original, after checking that the text
there is what it expects (`sfix/sfix_passes.f90`). The edits come in groups,
one per loop or declaration, applied whole or not at all
(`sfix/sfix_edits.f90`): a group is dropped where a line it changes would
pass column 72 in fixed form (what follows column 72, such as sequence
numbers, keeps its columns: a line is padded or gives up blanks before it)
or column 132 in free form, or where a fixed-form line has a tab. A group
may also delete whole lines (`--prune`).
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
