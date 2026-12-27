# LFortran 0.71.0: twelve bugs found by running sfort's test suite and compiling sfort

Found by running the 751 programs of sfort's test suite
(<https://github.com/Beliavsky/sfort>, `tests/programs`) through LFortran
0.71.0 (conda-forge, Windows 11, linking with MSVC 2022), with
`--realloc-lhs-arrays --implicit-interface --implicit-typing
--legacy-array-sections`, and comparing the output with gfortran's by value.
486 of the 658 programs that gfortran builds and that need no special
options give the right output. Each section below is written as a GitHub
issue, with a program reduced from a failing test. The reproducers need
none of those options. Bugs 11 and 12 were found by compiling sfort itself
(about 92,000 lines) with LFortran: once the missing IEEE procedures and
the GNU `RENAME` extension are worked around, bug 11 is what stops the
build.

I searched the existing issues first. These failures are already reported,
and so are not repeated here:

- FORALL construct executed statement by statement per index (#15143)
- DO CONCURRENT `LOCAL` ignored (#14622, #18396) and `LOCAL_INIT` ignored
  (#14792, #16449)
- parenthesized actual argument `(x)` passed by reference (#15659)
- complex part of a component across an array of structures, `w%z%re`
  (#18410)
- `DELIM=` ignored in list-directed `WRITE` (#18581)

Two more fail in 0.71.0 but were closed after its release on 2026-12-16, so
they are presumably fixed on main: `ASSOCIATED(p, t(2:3))` (#13192) and
three-argument `BESSEL_JN` (#17977).

An earlier report from the same author covers four other bugs
(`lfortran_bugs_20261227.md`).

---

## 1. A FORALL statement changes the value of a host variable with the same name as its index

```fortran
program forall_index
    implicit none
    integer :: i, a(3)
    i = 99
    forall (i = 1:3) a(i) = i
    print *, i
end program forall_index
```

LFortran prints `4`. Expected `99`: an index-name of a FORALL has the scope
of the statement or construct (F2018 19.4), so the variable `i` of the
program is not changed. gfortran prints 99.

---

## 2. EQUIVALENCE of a whole array with a lower bound other than 1 uses the wrong element

```fortran
program equiv
    implicit none
    real :: x(0:3), first, third
    equivalence (x, first), (x(2), third)
    x = [1.0, 2.0, 3.0, 4.0]
    print *, first, third
end program equiv
```

LFortran prints `2.00000000 3.00000000`. Expected `1.00000000 3.00000000`.
An array name in an equivalence set stands for the array's first element
(F2018 8.10.1.1), which is `x(0)`. LFortran uses `x(1)`. The element form,
`x(2)`, is right.

---

## 3. A BOZ constant assigned to a REAL array is converted as an integer

```fortran
program boz_real_array
    implicit none
    real :: r, w(2)
    r = z'40000000'
    w = z'40000000'
    print *, r, w
end program boz_real_array
```

LFortran prints `2.00000000 1.07374182E+09 1.07374182E+09`. Expected
`2.00000000 2.00000000 2.00000000`. F2023 10.2.1.3 allows a BOZ constant
as the expression of an intrinsic assignment to a REAL variable: the value
is `REAL(z'40000000', KIND(w))`, the bit pattern read as a REAL. LFortran
does this for the scalar `r`, but for an array it assigns the integer value
1073741824 converted to REAL. gfortran prints the expected line.

---

## 4. Changing an array dummy with the VALUE attribute changes the actual argument

```fortran
module m
    implicit none
contains
    subroutine s(v)
        integer, value :: v(:)
        v = v + 1
        print *, v
    end subroutine s
end module m
program value_array
    use m
    implicit none
    integer :: a(3) = [1, 2, 3]
    call s(a)
    print *, a
end program value_array
```

LFortran prints `2 3 4` twice. Expected `2 3 4`, then `1 2 3`. Since F2008
a VALUE dummy may be an array. Such a dummy is associated with a definable
anonymous copy of the actual argument (F2018 15.5.2.3), so changes to it
don't reach the caller. LFortran passes the array by reference. gfortran
prints the expected lines.

---

## 5. The VALUE statement is rejected: "Attribute declaration not supported"

```fortran
module m
    implicit none
contains
    subroutine stmt_form(i)
        integer :: i
        value :: i
        i = i * 10
        print *, i
    end subroutine stmt_form
end module m
program value_stmt
    use m
    implicit none
    integer :: k = 2
    call stmt_form(k)
    print *, k
end program value_stmt
```

```console
$ lfortran value_stmt.f90
semantic error: Attribute declaration not supported
 --> value_stmt.f90:6:9
6 |         value :: i
```

The VALUE statement is standard (F2018 8.6.16). Expected output: `20`,
then `2`. The attribute form, `integer, value :: i`, works.

---

## 6. OUT_OF_RANGE of a REAL value with an INTEGER MOLD rounds instead of truncating, and is false for a NaN

```fortran
program oor
    use, intrinsic :: ieee_arithmetic
    implicit none
    double precision :: e = 2147483647.5d0
    real :: nan
    nan = ieee_value(nan, ieee_quiet_nan)
    print *, out_of_range(e, 1), out_of_range(e, 1, .true.), out_of_range(e, 1, .false.)
    print *, out_of_range(nan, 1), out_of_range(nan, 1.0)
end program oor
```

LFortran prints `T T T`, then `F F`. Expected `F T F`, then `T F`
(F2018 16.9.150):

- When MOLD is INTEGER and ROUND is absent or false, the result is true if
  X is an IEEE infinity or NaN, or if X truncated toward zero
  (2147483647) can't be represented in MOLD's kind. It can be, so the
  first and third results are false. Only with `ROUND=.true.`, where X
  rounds to 2147483648, is the result true.
- For the NaN, the result is true with an INTEGER MOLD, and false with a
  REAL MOLD.

gfortran prints the expected lines.

---

## 7. `c_long` is 8 on Windows, where C's `long` has 4 bytes

```fortran
program clong
    use, intrinsic :: iso_c_binding
    implicit none
    print *, c_long, c_sizeof(1_c_long)
end program clong
```

LFortran prints `8 8`. Windows x64 is LLP64: `long` has 32 bits in MSVC
(and in MinGW), so `c_long` must be 4 (F2018 18.3.1: `c_long`
interoperates with `long`). gfortran on Windows prints `4 4`. With
8, a `BIND(C)` interface to a C function that takes or returns `long`
passes the wrong size. #12236 reports the same hard-coded kind for wasm32.

---

## 8. RESHAPE with a SHAPE argument whose lower bound is not 1 fails at run time with an out-of-bounds error

```fortran
program reshape_lb
    implicit none
    integer :: x(6), sh(0:1)
    x = [1, 2, 3, 4, 5, 6]
    sh = [2, 3]
    print *, shape(reshape(x, sh))
end program reshape_lb
```

```console
runtime error: Runtime error: Array 'sh' index out of bounds. Tried to access index 2 of dimension 1, but valid range is 0 to 1.
 --> reshape_lb.f90:6:31
6 |     print *, shape(reshape(x, sh))
```

Expected `2 3`. LFortran indexes the SHAPE argument from 1 rather than from
its lower bound. gfortran prints the expected line. (#16052, now closed,
was about the lower bound of the variable assigned, not of SHAPE.)

---

## 9. EXIT from a named SELECT TYPE construct: "Could not find block or loop named ... to exit from"

```fortran
program exit_select_type
    implicit none
    class(*), allocatable :: t
    t = 1
    which: select type (t)
    type is (integer)
        if (t == 1) exit which
        print *, 'not reached'
    end select which
    print *, 'after'
end program exit_select_type
```

```console
$ lfortran exit_select_type.f90
code generation error: Could not find block or loop named which in parent scope to exit from.
 --> exit_select_type.f90:7:21
7 |         if (t == 1) exit which
```

Expected `after`. Since F2008 an EXIT statement may name any construct
that contains it (F2018 11.1.12), except that it may not leave a DO
CONCURRENT, CHANGE TEAM or CRITICAL construct. gfortran prints the
expected line.

---

## 10. MOVE_ALLOC with STAT= or ERRMSG= is rejected

```fortran
program move_alloc_stat
    implicit none
    integer, allocatable :: a(:), b(:)
    integer :: st
    allocate (a(3))
    call move_alloc(a, b, stat=st)
    print *, st, allocated(a), size(b)
end program move_alloc_stat
```

```console
semantic error: Incorrect number of arguments passed to the 'move_alloc' intrinsic. It accepts exactly 2 arguments.
 --> move_alloc_stat.f90:6:5
```

F2018 16.9.137 adds the optional arguments STAT and ERRMSG to MOVE_ALLOC.
Expected `0 F 3`, as gfortran prints.

---

## 11. TRANSFER of a CHARACTER scalar with a non-constant SIZE fails LLVM verification

```fortran
program v3
    implicit none
    character(len=8) :: b = 'abcdefgh'
    integer(2) :: v(2) = 0
    integer :: n
    n = 2
    v = transfer(b, 0_2, n)
    print *, v
end program v3
```

```console
$ lfortran v3.f90
code generation error: asr_to_llvm: module failed verification. Error:
Intrinsic has incorrect argument type!
ptr @llvm.memcpy.p0.i16.i32
```

Expected `25185 25699` (on a little-endian machine), as gfortran prints. The
generated code passes the source's value, not its address, to
`llvm.memcpy` (in sfort's build: `call void @llvm.memcpy.p0.i16.i32(ptr %26,
i16 %912, ...)`).
With a constant SIZE, `transfer(b, 0_2, 2)`, it compiles and runs. It
fails the same way for every MOLD type: in sfort's VM (`src/sf_vm.f90`,
`unf_read_op`, which reads unformatted records) the INTEGER(2), (4), (8),
REAL(4), (8) and COMPLEX(4), (8) forms all fail. #20602, now closed, was the
same verification error with a derived-type MOLD.

---

## 12. TRANSFER of an array with a non-constant SIZE gives a result of size 0

```fortran
program v4
    implicit none
    integer(1) :: b(8) = 1_1
    integer(8) :: v(4) = 0
    integer :: n
    n = 2
    v(1:n) = transfer(b, 0_2, n)
    print *, v
end program v4
```

```console
runtime error: Array shape mismatch in assignment. Tried to match size 2 of dimension 1 of LHS with size 0 of dimension 1 of RHS.
 --> v4.f90:6:5
```

Expected `257 257 0 0`, as gfortran prints: the result of TRANSFER with
SIZE has SIZE elements (F2018 16.9.193).
