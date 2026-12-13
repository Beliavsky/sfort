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
| [M_orderpack](https://github.com/urbanjost/M_orderpack) (commit 9696eee) | `example/package.f90:104`, after `call rinpar(ii,indx,par)` (and the same after `prank_special`) | RINPAR ranks the `par` lowest values and assigns only `indx(1:par)`, its INTENT(OUT) argument; the program prints all of `indx`, expecting the -99 it stored before the call in the rest | An INTENT(OUT) dummy becomes undefined on entry, and so does its actual argument (F2018 8.5.10, 19.6.6) | [m_orderpack_intent_out_partial.f90](code-bugs/m_orderpack_intent_out_partial.f90) | keeps the old values: `-99` | not detected | `array element "indx(9)" is used before it is defined` |
| [M_io](https://github.com/urbanjost/M_io) (commit 8e5f7e8) | `src/M_io.F90:4304`, in `get_arg_character` | When the command argument is blank, `arg=default` is executed without testing `present(default)` (`demo_expand_env` runs it) | An absent OPTIONAL dummy must not be referenced (F2018 15.5.2.12) | [m_io_absent_default.f90](code-bugs/m_io_absent_default.f90) | a blank result: `[]` | not detected | `OPTIONAL argument "default" is not present` |
| [M_io](https://github.com/urbanjost/M_io) (commit 8e5f7e8) | `example/demo_get_next_char.f90:11` | `open(unit=fd, ...)` with `fd` never given a value (`newunit=fd` was probably meant) | A variable must be defined when it is referenced (F2018 19.6.6) | [m_io_unit_undefined.f90](code-bugs/m_io_unit_undefined.f90) | opens some unit: `0` | not detected | `variable "fd" is used before it is defined` |
| [M_list](https://github.com/urbanjost/M_list) (commit c783653) | `app/main.f90:21`, in `update` | `end=size(arr)` before anything has allocated `arr` (the value is not used) | The argument of SIZE must not be an unallocated allocatable (F2018 16.9.180) | [m_list_size_unallocated.f90](code-bugs/m_list_size_unallocated.f90) | `0` | `Allocatable argument 'arr' is not allocated` | `array "arr" is not allocated` |
| [M_strings](https://github.com/urbanjost/M_strings) (commit 928e157) | `example/demo_split2020.f90:60` | The STEP-form loop `do while (p < len(string))` tests `p` before anything has given it a value | A variable must be defined when it is referenced (F2018 19.6.6) | [m_strings_split2020_p.f90](code-bugs/m_strings_split2020_p.f90) | happens to start at `0` | not detected | `variable "p" is used before it is defined` |
| [M_strings](https://github.com/urbanjost/M_strings) (commit 928e157) | `src/M_strings.F90:7382`, in `a2d` | A string such as `'oFF'` is read with an O edit descriptor; the READ fails (`ierr` is set) and the undefined `intg` is converted anyway (`demo_string_to_value` runs it) | A variable must be defined when it is referenced (F2018 19.6.6); a failed READ leaves its items undefined (12.11.2) | [m_strings_read_failed.f90](code-bugs/m_strings_read_failed.f90) | a garbage value, different each build | not detected | `variable "intg" is used before it is defined` |
| [M_strings](https://github.com/urbanjost/M_strings) (commit 928e157) | `src/M_strings.F90:5608`, in `notabs` | `lenout=len(outstr)` with the OPTIONAL `outstr` absent (`demo_notabs` calls `notabs(string,lgth=iout)`) | An absent OPTIONAL dummy must not be referenced (F2018 15.5.2.12) | [m_strings_len_absent.f90](code-bugs/m_strings_len_absent.f90) | `0`, so the demo prints `*notabs* output string overflow` | not detected | not detected; in the ELEMENTAL call another length, so the output differs |

A fix for M_calculator: set `ier=0` at the start of `squeeze_` (and of the
other procedures that assign an INTENT(OUT) `ier` only on an error). For
M_list's program: compute `end` after the test `allocated(arr)`, or allocate
`arr` with zero size at the start. For M_io: `if(arg.eq.''.and.present(default))arg=default`, and
`newunit=fd` in the example. For M_orderpack's example: print only
`indx(1:par)`, or give the rank routines INTENT(INOUT) arguments if
callers may rely on the other elements. For M_strings: `p = 0` before the loop in the example, and
`valu=dble(intg)` only when `ierr == 0` in `a2d`, and in `notabs` take `lenout` from
`outstr` only when it is present.
