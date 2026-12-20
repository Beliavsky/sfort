# To do

Work decided on but not started.

## Copies carry "not yet set" instead of failing

sfort stops a program at the first reference to an undefined variable or
element. An assignment that copies an array whole, of which only some
elements were set, is such a reference, though the elements not set are
never used afterwards. Four of John Burkardt's programs stop there:
`linpack_bench` (`ALU(1:lda,1:n) = A(1:lda,1:n)`, row `lda` = n + 1 never
set), `hankel_cholesky`, `codepack` and `hypergeometric` (see
[code-bugs.md](code-bugs.md)). The standard forbids the reference (F2018
19.6.6), but gfortran and ifx do not check it, and the copies are harmless.

The idea: a plain copy (an assignment whose expression is only a variable,
element or section, and argument passing) copies each element's undefined
state along with its value, as valgrind does, and the error is reported
only when an undefined value is used in an operation, printed, or tested.
Points to settle first:
- how the VM records undefined elements, and what the copy ops (`OP_AMOVE`,
  section copies, `OP_MOVX`) would cost to carry it;
- whether this is the default or an option (`--lenient-undefined`), since
  it reports some bugs later, further from their cause;
- the same for scalars (`k = i` with `i` undefined, as in asa205's swap).

Proposed 2026-12-19, after the Burkardt comparison of that date.
