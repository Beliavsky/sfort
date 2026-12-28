# Bugs found in other compilers

Testing sfort against gfortran (and checking with ifx, rfortran and LFortran
where gfortran lacks a feature or gets it wrong) turns up bugs in those compilers. Each is listed
here with a minimal reproducer in [compiler-bugs/](compiler-bugs/), what the
standard requires, what each compiler does, and what sfort does. Where a bug
has been reported to the compiler's developers, the report is linked.

[Accuracy of the math functions](#accuracy-of-the-math-functions) is
different: the standard leaves the accuracy of an intrinsic function such as
GAMMA or TANPI to the processor, so a result that is not correctly rounded
is a matter of quality, not a bug, and it often depends on the system's C
library rather than on the compiler.

sfort matches gfortran's output byte for byte as a rule, including
processor-dependent choices and harmless quirks. Where gfortran is wrong,
sfort gives the standard's answer, and the test keeps its expected output in
a `.out` file (with `! BACKEND-SKIP:` when `sfort --compile`, which uses
gfortran, would get it wrong too).

Versions: gfortran 17.0.0 20261220 (experimental) and 16.2.0, ifx 2025.0, rfortran
(current build), LFortran 0.71.0. Checked on Windows.

The lfortran 0.71 column is a second opinion on each case, from 2026-12-27.
LFortran by default neither reallocates an allocatable variable on
assignment (it stops: "Array ... is not allocated") nor accepts implicit
interfaces, which the standard requires; "with `--realloc-lhs-arrays`" or
"with `--implicit-interface`" marks a case that needs the option for that
reason only. The bugs it has that were not yet reported are written up for
its developers in [lfortran_bugs_20261227.md](lfortran_bugs_20261227.md),
and those found by running the test suite's programs through it and by
compiling sfort with it in
[lfortran_bugs_20261227_suite.md](lfortran_bugs_20261227_suite.md).

## gfortran 17

| Bug | Reproducer | Expected | gfortran 17 | ifx 2025 | lfortran 0.71 | sfort |
|---|---|---|---|---|---|---|
| OUT_OF_RANGE of a REAL(4) variable for INTEGER(8) is always true at run time | [gfortran_out_of_range_real4.f90](compiler-bugs/gfortran_out_of_range_real4.f90) | `F F T` | `T T T` | `F F T` | as expected | `F F T` |
| OUT_OF_RANGE(2147483647.4d0, 1, .true.) is true when the program also has an OUT_OF_RANGE of a REAL(4) variable | [gfortran_out_of_range_round_constant.f90](compiler-bugs/gfortran_out_of_range_round_constant.f90) | `F F` | `T F` | `F F` | as expected | `F F` |
| A FORALL assignment to a derived-type component whose value reads the component of another element (`forall (i = 2:3) s(i)%a = s(i - 1)%a + 1000`) is done element by element, as a DO loop, not with every value evaluated first (F2018 10.2.4.2.3); right for plain arrays. Test: forall_component_overlap (its output in the `.out` file) | [gfortran_ifx_forall_component_overlap.f90](compiler-bugs/gfortran_ifx_forall_component_overlap.f90) | `... 1002 1020 1200` | `... 2001 2010 2100` | `... 2001 2010 2100` | as expected (0.66 was wrong) | `... 1002 1020 1200` |
| `print *, (a < 0 ? -a : a)` (an F2023 conditional expression) crashes the program | [gfortran_conditional_print.f90](compiler-bugs/gfortran_conditional_print.f90) | `2.00000000` | SIGSEGV | no conditional expressions | as expected | `2.00000000` |
| A structure constructor given an unallocated ALLOCATABLE variable for an ALLOCATABLE component (F2008 4.5.10: the component is unallocated) | [gfortran_ifx_constructor_unallocated.f90](compiler-bugs/gfortran_ifx_constructor_unallocated.f90) | `F` | SIGSEGV | `T` (wrong) | as expected | `F` |
| A deferred-length CHARACTER pointer array associated with a section, `q => a(2:3)`, stores `q(1)` into `a(1)` (also in 16.2) | [gfortran_deferred_char_pointer_section.f90](compiler-bugs/gfortran_deferred_char_pointer_section.f90) | `abXYef` | `XYcdef` | `abXYef` | as expected, with `--realloc-lhs-arrays` | `abXYef` |
| A KIND type parameter in the kind of a component with a default value: "Cannot convert INTEGER(4) to INTEGER(0)" | [gfortran_pdt_kind_default.f90](compiler-bugs/gfortran_pdt_kind_default.f90) | `7 2 4` | compile error | `7 2 4` | as expected | `7 2 4` |
| Namelist output with DELIM='NONE' writes ",," at each line break (read back, a null value) and no separator after a CHARACTER value | [gfortran_namelist_delim_none.f90](compiler-bugs/gfortran_namelist_delim_none.f90) | separators once; values separated | `5          ,,` and `S=abc` | | as expected (on one line) | as gfortran (byte for byte) |
| With -std=f2003, an unlimited format item `*( )` (Fortran 2008) is accepted | [gfortran_std_unlimited_format.f90](compiler-bugs/gfortran_std_unlimited_format.f90) | an error | `1 2 3` | | no Fortran 2003 mode (`--std` is `lf`, `f23` or `legacy`) | an error |
| A character constant in #if (`#if 'A' == 65`) crashes the compiler | [gfortran_cpp_char_constant.F90](compiler-bugs/gfortran_cpp_char_constant.F90) | `yes` | internal compiler error | | an error: "token ''A'' is not valid in preprocessor expressions" | `yes` |
| A section of a deferred-length CHARACTER array in an output list, `s(4:6)`, writes the first elements, `s(1:3)` (also in 16.2; M_strings' `example/gfortran_bug.f90`) | [gfortran_deferred_char_section_output.f90](compiler-bugs/gfortran_deferred_char_section_output.f90) | `abc` `def` `f` | `abc` `abc` `a` | `abc` `def` `f` | as expected, with `--realloc-lhs-arrays` | `abc` `def` `f` |
| An object of a type whose array POINTER component is initialized with an array target, `real, pointer :: row(:) => table` (F2008), crashes the program (also in 16.2). Test: pointer_component_init_target | [gfortran_pointer_component_init_array.f90](compiler-bugs/gfortran_pointer_component_init_array.f90) | `4 3.00000000` | SIGSEGV | `4 3.000000` | crash (access violation); the compiler aborts on a similar program, [#18262](https://github.com/lfortran/lfortran/issues/18262) | `4 3.00000000` |
| With -fcoarray=single, EVENT_QUERY gives a garbage count after EVENT POST | [gfortran_event_count.f90](compiler-bugs/gfortran_event_count.f90) | `1` | a garbage value such as `32759` | `1` | not supported (no EVENT_TYPE) | `1` |
| With -fcoarray=single, LOCK of a lock the image already holds is not the error STAT_LOCKED | [gfortran_lock_twice.f90](compiler-bugs/gfortran_lock_twice.f90) | `T` | `F` | `T` | not supported (syntax error) | `T` |
| With -fcoarray=single, CRITICAL (STAT=st) leaves st undefined (with no error it must be 0) | [gfortran_critical_stat.f90](compiler-bugs/gfortran_critical_stat.f90) | `0` | `-1` (unchanged) | | CRITICAL not supported: internal compiler error, "visit_Critical() not implemented" ([#12396](https://github.com/lfortran/lfortran/issues/12396)) | `0` |
| An array pointer initialized with an array target (F2008: `real, pointer :: pt(:) => table`) gives a program that prints nothing for the pointer, as if it were of size zero (the 20261129 build and 16.2 crash); a scalar pointer so initialized works | [gfortran_pointer_init_array.f90](compiler-bugs/gfortran_pointer_init_array.f90) | `1.0 2.0 3.0 4.0` | an empty line | `1.0 2.0 3.0 4.0` | as expected | `1.0 2.0 3.0 4.0` |
| Assigning a scalar of another length to an allocated deferred-length CHARACTER array (`p = ' '` after `allocate (character(len=10) :: p(2))`) keeps the old length; the array must be reallocated with the length of the scalar (F2018 10.2.1.3). gfortran 16.2 too. M_strings' `paragraph` relies on it (see [code-bugs.md](code-bugs.md)) | [gfortran_deferred_length_scalar_assign.f90](compiler-bugs/gfortran_deferred_length_scalar_assign.f90) | `1` | `10` | `1` | `10` (also with `--realloc-lhs-arrays`) | `1` |
| ASSOCIATE with a function result that is an array of a type with a CLASS(*) component, then SELECT TYPE on `items(1)%key`, crashes the compiler (16.2 too) | [gfortran_associate_class_star_component.f90](compiler-bugs/gfortran_associate_class_star_component.f90) | `42` | internal compiler error | `42` | as expected | `42` |
| The ALLOCATABLE CLASS result of a function passed to a procedure, `call show(make(3))`, is not finalized (F2018 7.5.6.3: after the statement). 16.2 too. Test: class_alloc_result_final | [gfortran_final_result_actual.f90](compiler-bugs/gfortran_final_result_actual.f90) | `show 3`, `final 3`, `end` | `show 3`, `end` | as expected | `final 3`, `show 3`, `end`: finalized before the call | as expected |
| A deferred-length CHARACTER array component copied into a deferred-length array, `c = b%columns`, then `c(3) = 'abcdefgh'`: the copy's elements all become the first (not with a plain array as the source). 16.2 too. Test: deferred_char_array_component | [gfortran_deferred_char_component_copy.f90](compiler-bugs/gfortran_deferred_char_component_copy.f90) | `4 3 [longs   abcd]` | `4 3 [longlonglong]` | as expected | as expected, with `--realloc-lhs-arrays` | as expected |
| A deferred-length array assigned a zero-size constructor, `s = [character(len=5) ::]`, gets length 0, not 5 (F2018 10.2.1.3). 16.2 too. Test: zero_size_char_length | [gfortran_zero_size_char_length.f90](compiler-bugs/gfortran_zero_size_char_length.f90) | `0 5` | `0 0` | `0 5` | as expected, with `--realloc-lhs-arrays` | `0 5` |
| The extension DTIME (function or subroutine form) stops the program with SIGSEGV on Windows (MinGW-w64); 16.2 works. Test: gnu_dtime | [gfortran_dtime_crash.f90](compiler-bugs/gfortran_dtime_crash.f90) | `T T T` | SIGSEGV | not tried | no DTIME (a gfortran extension) | `T T T` |
| Under IMPLICIT NONE (EXTERNAL) in the procedure itself, a reference to a dummy function that has the EXTERNAL attribute or an interface: "Dummy procedure 'f' at (1) requires an EXTERNAL attribute" (also in 16.2; a CALL of a dummy subroutine is accepted) | [gfortran_implicit_none_external_dummy.f90](compiler-bugs/gfortran_implicit_none_external_dummy.f90) | `6.0` | error | `6.0` | as expected, with `--implicit-interface` | `6.0`; the backend writes plain IMPLICIT NONE in a procedure that references a dummy function |
| FINDLOC of a named constant REAL array for an INTEGER value, folded as it compiles, finds nothing: `findloc(rp, 7, dim=2)` gives `0 0` (for a variable, or for the value 7.0, `2 1`); VALUE need only be in type conformance with ARRAY as for == (F2018 16.9.80). 16.2 too. Found by `sfort --compile --named-constants` on location_dim | [gfortran_findloc_constant_mixed.f90](compiler-bugs/gfortran_findloc_constant_mixed.f90) | `2 1` on each line | `0 0` on lines 2 and 4 | refuses the INTEGER value | as expected | `2 1` on each line |
| An integer power with a function reference as the exponent calls the function three times for `2**f()` (four for `4**f()` and `(-2)**f()`); also in 16.2. fortran-bug-checks' witness search (`irad = 2**pick(1, 4)`) draws three random numbers there, so it picks other inputs under sfort | [gfortran_power_call_repeated.f90](compiler-bugs/gfortran_power_call_repeated.f90) | `4 1` | `16 3` | `4 1` | as expected | `4 1` |

Larger programs that gfortran 17 fails on, kept as tests with `.out` files:

- [pdt_kinds.f90](../tests/programs/pdt_kinds.f90): an internal compiler
  error for `matrix(rows=4, cols=1, k=4)` and for LEN of a CHARACTER
  component whose length is a LEN parameter, and "Cannot convert
  TYPE(matrix) to TYPE(PDTmatrix_4)" for a component of a parameterized type.
- [class_star_component_array_result.f90](../tests/programs/class_star_component_array_result.f90):
  the internal compiler error for ASSOCIATE above.
- [pdt_constructors.f90](../tests/programs/pdt_constructors.f90) and
  [alloc_constructor_unallocated_args.f90](../tests/programs/alloc_constructor_unallocated_args.f90):
  the bugs above in context.

## gfortran 16

gfortran 16.2.0 (MinGW-W64 build by Brecht Sanders), the version CI used.

| Bug | Reproducer | Expected | gfortran 16.2 | gfortran 17 | lfortran 0.71 | sfort |
|---|---|---|---|---|---|---|
| A structure constructor given the result of a CHARACTER(:), ALLOCATABLE function called with an assumed-length dummy argument (`x = string_t(f(d))`) crashes the compiler: "internal compiler error: in expand_expr_real_1, at expr.cc:11648". It broke CI's build of sfort in four places (`with_sep` in [src/sf_driver.f90](../src/sf_driver.f90), `native_wrapper` in [src/sf_compiler_units.f90](../src/sf_compiler_units.f90)), which now assign the result to a variable first | [gfortran16_constructor_deferred_result.f90](compiler-bugs/gfortran16_constructor_deferred_result.f90) | `a/` | internal compiler error | `a/` | as expected | `a/` |
| A function with a side effect giving a FORALL limit is called once per statement of the FORALL and once more, not once (F2018 10.2.4.2.2: the limits are evaluated before the first statement). Also on CI's gfortran 16, on Windows and Linux. Test: forall_limits_once (its output in the `.out` file) | [gfortran_ifx_forall_limit_function.f90](compiler-bugs/gfortran_ifx_forall_limit_function.f90) | `3 4 3 4 1` | `6 8 9 12 3` | `3 4 3 4 1` | rejects the FORALL index with a type, `forall (integer :: i = ...)`: "Variable 'i' is not declared" ([#21660](https://github.com/lfortran/lfortran/issues/21660)) | `3 4 3 4 1` |
| A typed array constructor whose CHARACTER length is a variable, `[character(len=n) :: 'a', 'bcdef']`, is rejected: "Error: size of variable 'A.0' is too large" (also on CI's Linux gfortran 16) | [constructor_char_len_runtime.f90](../tests/programs/constructor_char_len_runtime.f90) (its output in the `.out` file) | `[a  bcd]` | compile error | `[a  bcd]` | compiler crash, "std::exception: bad array new length", with two or more elements | `[a  bcd]` |

## Accuracy of the math functions

Not bugs. The standard defines the value of an intrinsic function such as
GAMMA or TANPI as "a processor-dependent approximation" to the mathematical
function, so a result that is an ulp or two off conforms. gfortran calls the
system's C library for most of these functions where it has them, and its
own library (libgfortran) otherwise, so the results depend on the system as
much as on gfortran. sfort gives the correctly rounded values below on every
system; the tests that depend on them keep their output in `.out` files.

| Function | Reproducer | Correctly rounded | Where it is less accurate | Where it is correctly rounded | lfortran 0.71 | sfort |
|---|---|---|---|---|---|---|
| REAL(4) GAMMA, from glibc's `tgammaf`: up to two ulps off, `gamma(2.5)` 1.32934058, and `gamma(4.0)` not exactly 6. Tests: gamma_real4, backend_f77_dummies | [glibc_gamma_real4.f90](compiler-bugs/glibc_gamma_real4.f90) | `1.32934034 1.00000000` | Linux (glibc; CI's Ubuntu, gfortran 16): `1.32934058 1.00000012` | Windows (MinGW-w64) | correctly rounded | correctly rounded |
| TANPI and ASINPI of REAL(8) at run time: on a system whose C library lacks the C23 functions `tanpi`, `asinpi`, ..., libgfortran computes them itself, and `tanpi(0.25d0)` is 0.99999999999999989 (exactly 1 in mathematics) and `asinpi(0.5d0)` 0.16666666666666669. Constant arguments, which gfortran folds with MPFR, are correctly rounded everywhere. Test: trig_degrees_pi | [gfortran_tanpi_runtime.f90](compiler-bugs/gfortran_tanpi_runtime.f90) | `1.0`, `0.16666666666666666` | Windows (MinGW-w64, gfortran 17): `0.99999999999999989`, `0.16666666666666669` | FreeBSD, whose C library gfortran uses (reported by a gfortran developer); not checked on Linux, where glibc has had these functions since 2.41 | Windows: `1.0`, `0.16666666666666669` | correctly rounded (in extended precision, quadruple near ties; [src/sf_pi_math.F90](../src/sf_pi_math.F90)) |

## Older gfortran versions (fixed in 17)

These tests keep expected outputs from gfortran 17, since earlier versions
get them wrong:

- [final_events.f90](../tests/programs/final_events.f90): gfortran 14 does
  not give an INTENT(OUT) dummy its default initial value.
- [final_recursive.f90](../tests/programs/final_recursive.f90): gfortran 14
  and 15 crash compiling it (internal compiler error).
- [tbp_generic_copies.f90](../tests/programs/tbp_generic_copies.f90):
  gfortran 14 does not copy recursive allocatable components deeply.
- [unlimited_polymorphic.f90](../tests/programs/unlimited_polymorphic.f90):
  the program built by gfortran 14 or 15 crashes.

## ifx 2025

| Bug | Reproducer | Expected | ifx 2025 | gfortran 17 | lfortran 0.71 | sfort |
|---|---|---|---|---|---|---|
| The ASSOCIATE name of a zero-size CHARACTER constructor, `associate (c => [character(len=6) ::])`, has length 0, not its selector's 6. Test: zero_size_char_length | [ifx_associate_zero_size_char.f90](compiler-bugs/ifx_associate_zero_size_char.f90) | `0 6` | `0 0` | `0 6` | as expected | `0 6` |
| A function that is not PURE giving a FORALL limit is refused: "Any function referenced in a forall-body-stmt must have the PURE attribute explicitly declared", pointing at the limit. Only procedures referenced in the mask and the statements must be pure (F2018 C1037, C1038). Test: forall_limits_once | [gfortran_ifx_forall_limit_function.f90](compiler-bugs/gfortran_ifx_forall_limit_function.f90) | `3 4 3 4 1` | a compile error | `3 4 3 4 1` | rejects the FORALL index with a type, `forall (integer :: i = ...)`: "Variable 'i' is not declared" ([#21660](https://github.com/lfortran/lfortran/issues/21660)) | `3 4 3 4 1` |
| FINDLOC of a REAL array for an INTEGER value is refused ("The intrinsic data types of the arguments must be the same"); VALUE need only be in type conformance with ARRAY as for == (F2018 16.9.80) | [gfortran_findloc_constant_mixed.f90](compiler-bugs/gfortran_findloc_constant_mixed.f90) | `2 1` on each line | a compile error | `0 0` on lines 2 and 4 (folded) | as expected | `2 1` on each line |

- The structure constructor bug in the table above: ifx says the component
  is allocated; on the fuller test,
  [alloc_component_from_unallocated.f90](../tests/programs/alloc_component_from_unallocated.f90),
  the program crashes.

## rfortran

| Bug | Reproducer | Expected | rfortran | lfortran 0.71 | sfort |
|---|---|---|---|---|---|
| A BOZ constant assigned to a REAL (F2023) is converted as an integer value, not taken as the bits (`x = z'3F800000'` means `REAL(z'3F800000', KIND(x))`) | [rfortran_boz_real.f90](compiler-bugs/rfortran_boz_real.f90) | `1.00000000` | `1.06535e9` | as expected | `1.00000000` |
| SELECT TYPE on a dummy declared `CLASSOF(x)` (F2023), which is polymorphic, is rejected | [rfortran_classof_select_type.f90](compiler-bugs/rfortran_classof_select_type.f90) | `point 1.00000000` | "SELECT TYPE selector `p` must be polymorphic" | not supported (syntax error at CLASSOF) | `point 1.00000000` |

## Reproducing

    gfortran compiler-bugs/gfortran_out_of_range_real4.f90 -o t && ./t
    sfort compiler-bugs/gfortran_out_of_range_real4.f90
    rfort run compiler-bugs/rfortran_boz_real.f90
    lfortran --realloc-lhs-arrays compiler-bugs/gfortran_out_of_range_real4.f90 -o t && ./t

When a bug is fixed in a newer compiler, move its row to the "fixed"
section with the version that fixed it.
