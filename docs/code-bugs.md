# Bugs found in published code

sfort checks at run time what compilers usually leave unchecked: undefined
variables, unallocated arrays, shapes that do not conform, INTEGER overflow.
Running published code (see [tested-codes.md](tested-codes.md)) these checks
find bugs in the code itself. Each is listed here with the place in the code,
the rule it breaks, a minimal reproducer in [code-bugs/](code-bugs/), and what
gfortran and sfort do. Before a difference is put down to the code, it is
confirmed with the standard, and with `gfortran -fcheck=all` or ifx
`/check:all` where they detect it.

Bugs in compilers are in [compiler-bugs.md](compiler-bugs.md).

| Code | Where | Bug | Rule | Reproducer | gfortran | gfortran `-fcheck=all` | sfort |
|---|---|---|---|---|---|---|---|
| [M_calculator](https://github.com/urbanjost/M_calculator) (commit b6bbc08) | `src/M_calculator.f90:347`, in `expression_`; the same at 1854 in `pows_`'s caller | `squeeze_` assigns its INTENT(OUT) argument `ier` only when it finds an error, and the caller then tests `ierr`, which it had set to 1 before the call. Every expression is affected, so all 7 programs stop | An INTENT(OUT) dummy becomes undefined on entry, and so does its actual argument (F2018 8.5.10, 19.6.6) | [m_calculator_intent_out_undefined.f90](code-bugs/m_calculator_intent_out_undefined.f90) | keeps the old value: `ok 1` | not detected | `variable "ierr" is used before it is defined` |
| [M_list](https://github.com/urbanjost/M_list) (commit c783653) | `app/main.f90:21`, in `update` | `end=size(arr)` before anything has allocated `arr` (the value is not used) | The argument of SIZE must not be an unallocated allocatable (F2018 16.9.180) | [m_list_size_unallocated.f90](code-bugs/m_list_size_unallocated.f90) | `0` | `Allocatable argument 'arr' is not allocated` | `array "arr" is not allocated` |

A fix for M_calculator: set `ier=0` at the start of `squeeze_` (and of the
other procedures that assign an INTENT(OUT) `ier` only on an error). For
M_list's program: compute `end` after the test `allocated(arr)`, or allocate
`arr` with zero size at the start.
