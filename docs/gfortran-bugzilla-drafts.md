# Draft gfortran Bugzilla reports

A working list, not yet filed: drafts for https://gcc.gnu.org/bugzilla/
(product gcc), one per bug in the gfortran 17 table of
[compiler-bugs.md](compiler-bugs.md). Each was rerun with gfortran 17.0.0
20261220 on 2026-12-24 (no. 24 found on 2026-12-28) and still fails. Before filing one, search Bugzilla for duplicates. Once it is filed,
its PR number goes in its row of compiler-bugs.md and its draft is removed
from here.

Version for every report: GNU Fortran (GCC) 17.0.0 20261220 (experimental), x86_64-w64-mingw32 (Windows 11).

## 1. OUT_OF_RANGE of a REAL(4) variable for INTEGER(8) is always .true. at run time

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_out_of_range_real4.f90 && ./a.out
T T T
```

Expected:

```
F F T
```

F2018 16.9.146: OUT_OF_RANGE(X, MOLD) is true only if X cannot be converted to the type and kind of MOLD.

Reproducer ([gfortran_out_of_range_real4.f90](compiler-bugs/gfortran_out_of_range_real4.f90)):

```fortran
! gfortran 17: at run time, OUT_OF_RANGE says every REAL(4) value is out of
! range for INTEGER(8). Expected: F F T. (A constant argument is folded
! correctly.)
program gfortran_out_of_range_real4
implicit none
real :: x(3) = [5.0, -3.0e9, 1.0e19]
print *, out_of_range(x, 1_8)
end program gfortran_out_of_range_real4
```

## 2. OUT_OF_RANGE(2147483647.4d0, 1, .true.) is .true. when the program also has an OUT_OF_RANGE of a REAL(4) variable

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_out_of_range_round_constant.f90 && ./a.out
T F
```

Expected:

```
F F
```

With ROUND=.true., 2147483647.4 rounds to 2147483647 = HUGE(1), which is in range.

Reproducer ([gfortran_out_of_range_round_constant.f90](compiler-bugs/gfortran_out_of_range_round_constant.f90)):

```fortran
! gfortran 17: OUT_OF_RANGE(2147483647.4d0, 1, .true.) gives T when the same
! program also has an OUT_OF_RANGE of a REAL(4) variable (alone it gives F).
! 2147483647.4 rounds to 2147483647, which fits an INTEGER(4). Expected: F F.
! With r DOUBLE PRECISION, gfortran is right. (Perhaps related to the REAL(4)
! bug in gfortran_out_of_range_real4.f90.)
program gfortran_out_of_range_round_constant
implicit none
real :: r
r = 2.0
print *, out_of_range(2147483647.4d0, 1, .true.), out_of_range(r, 1)
end program gfortran_out_of_range_round_constant
```

## 3. Fortran 2023 conditional expression in an output list, print *, (a < 0 ? -a : a), segfaults at run time

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_conditional_print.f90 && ./a.out
Program received signal SIGSEGV
```

Expected:

```
2.00000000
```

Reproducer ([gfortran_conditional_print.f90](compiler-bugs/gfortran_conditional_print.f90)):

```fortran
! gfortran 17: a conditional expression (F2023) whose chosen alternative is an
! expression, written directly by PRINT, crashes the program (SIGSEGV).
! Expected: 2.00000000. Assigning it to a variable first works.
program gfortran_conditional_print
implicit none
real :: a = -2
print *, (a < 0 ? -a : a)
end program gfortran_conditional_print
```

## 4. Structure constructor given an unallocated ALLOCATABLE variable for an ALLOCATABLE component segfaults

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_ifx_constructor_unallocated.f90 && ./a.out
Program received signal SIGSEGV
```

Expected:

```
F
```

F2008 4.5.10 (F2018 7.5.10): if the expression corresponding to an allocatable component is an unallocated allocatable variable, the component is unallocated.

Reproducer ([gfortran_ifx_constructor_unallocated.f90](compiler-bugs/gfortran_ifx_constructor_unallocated.f90)):

```fortran
! gfortran 17 and ifx 2025: a structure constructor given an unallocated
! ALLOCATABLE variable for an ALLOCATABLE component: gfortran crashes
! (SIGSEGV), and ifx says the component is allocated (T). F2008 4.5.10
! makes the component unallocated. Expected: F.
program constructor_unallocated
implicit none
type :: rec
   integer, allocatable :: age
end type
type(rec) :: b
integer, allocatable :: m
b = rec(m)
print *, allocated(b%age)
end program constructor_unallocated
```

## 5. Deferred-length CHARACTER pointer array associated with a section, q => a(2:3): assigning q(1) stores into a(1)

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_deferred_char_pointer_section.f90 && ./a.out
XYcdef
```

Expected:

```
abXYef
```

Also in 16.2.

Reproducer ([gfortran_deferred_char_pointer_section.f90](compiler-bugs/gfortran_deferred_char_pointer_section.f90)):

```fortran
! A deferred-length CHARACTER pointer array associated with a section,
! q => a(2:3), stores q(1) into a(1) instead of a(2). Expected: abXYef.
program gfortran_deferred_char_pointer_section
  implicit none
  character(:), allocatable, target :: a(:)
  character(:), pointer :: q(:)
  a = ['ab', 'cd', 'ef']
  q => a(2:3)
  q(1) = 'XY'
  print *, a
end program gfortran_deferred_char_pointer_section
```

## 6. PDT: KIND parameter in the kind of a component with a default value: Cannot convert INTEGER(4) to INTEGER(0)

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_pdt_kind_default.f90 && ./a.out
Error: Cannot convert INTEGER(4) to INTEGER(0) at (1)
```

Expected:

```
7 2 4 (compiles and runs)
```

Reproducer ([gfortran_pdt_kind_default.f90](compiler-bugs/gfortran_pdt_kind_default.f90)):

```fortran
! gfortran 17: a KIND type parameter used in the kind of a component that has
! a default value is rejected: "Cannot convert INTEGER(4) to INTEGER(0)".
! Expected: 7 2 4.
program gfortran_pdt_kind_default
implicit none
type :: pair(k)
   integer, kind :: k = 4
   integer(k) :: x = 1, y = 2
end type
type(pair) :: p
p = pair(x=7)
print *, p%x, p%y, kind(p%x)
end program gfortran_pdt_kind_default
```

## 7. Namelist output with DELIM='NONE' writes ',,' at each line break and no separator after a CHARACTER value

- Component: libfortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_namelist_delim_none.f90 && ./a.out
&G
 A=1          ,2          ,3          ,4          ,5          ,,
 6          ,7          ,
 S=abc
```

Expected:

```
one separator at each line break (',,' reads back as a null value), and the CHARACTER values separated
```

Read back, the ',,' is a null value, and the strings run together.

Reproducer ([gfortran_namelist_delim_none.f90](compiler-bugs/gfortran_namelist_delim_none.f90)):

```fortran
! gfortran 17: namelist output with DELIM='NONE' writes a second "," at each
! line break (",,", which reads back as a null value) and no separator after
! a CHARACTER value, so the strings of an array run together ("abcde,").
program gfortran_namelist_delim_none
implicit none
integer :: a(7) = [1, 2, 3, 4, 5, 6, 7]
character(len=1) :: s(3) = ['a', 'b', 'c']
namelist /g/ a, s
write (*, nml=g, delim='none')
end program gfortran_namelist_delim_none
```

## 8. -std=f2003 accepts the Fortran 2008 unlimited format item *( )

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran -std=f2003 gfortran_std_unlimited_format.f90 && ./a.out
compiles; prints 1 2 3
```

Expected:

```
an error (or at least a warning) that *( ) is Fortran 2008
```

Reproducer ([gfortran_std_unlimited_format.f90](compiler-bugs/gfortran_std_unlimited_format.f90)):

```fortran
! gfortran 17 with -std=f2003 accepts an unlimited format item, *( ), which
! is Fortran 2008. Expected: an error with -std=f2003 (sfort -std=f2003
! gives one); gfortran compiles it and prints 1 2 3.
program gfortran_std_unlimited_format
implicit none
write (*, '(*(i0, 1x))') 1, 2, 3
end program gfortran_std_unlimited_format
```

## 9. ICE (segfault in the preprocessor) on a character constant in #if: #if 'A' == 65

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_cpp_char_constant.F90 && ./a.out
<built-in>: internal compiler error: Segmentation fault
```

Expected:

```
compiles; prints yes
```

C 6.10.1 allows character constants in #if.

Reproducer ([gfortran_cpp_char_constant.F90](compiler-bugs/gfortran_cpp_char_constant.F90)):

```fortran
! gfortran 17: a character constant in #if crashes the compiler
! ("internal compiler error: Segmentation fault"). In C, 'A' is 65, so this
! prints "yes" (sfort does).
program gfortran_cpp_char_constant
#if 'A' == 65
print *, 'yes'
#else
print *, 'no'
#endif
end program gfortran_cpp_char_constant
```

## 10. Section of a deferred-length CHARACTER array in an output list, s(4:6), writes s(1:3)

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_deferred_char_section_output.f90 && ./a.out
abc
abc
a
```

Expected:

```
abc
def
f
```

Also in 16.2.

Reproducer ([gfortran_deferred_char_section_output.f90](compiler-bugs/gfortran_deferred_char_section_output.f90)):

```fortran
! gfortran 17 and 16.2: a section of a deferred-length CHARACTER array in an
! output list, s(4:6), writes the first elements, s(1:3). Expected (ifx too):
!   abc
!   def
!   f
! M_strings' example/gfortran_bug.f90 shows it.
program gfortran_deferred_char_section_output
  implicit none
  character(len=:), allocatable :: s(:)
  s = [character(len=1) :: 'a', 'b', 'c', 'd', 'e', 'f']
  write (*, '(*(a))') s(1:3)
  write (*, '(*(a))') s(4:6)
  write (*, '(*(a))') s(6:6)
end program
```

## 11. Array POINTER component initialized with an array target, real, pointer :: row(:) => table, segfaults when used

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_pointer_component_init_array.f90 && ./a.out
Program received signal SIGSEGV
```

Expected:

```
4 3.00000000
```

F2008 pointer initialization (4.5.4.6). Also in 16.2.

Reproducer ([gfortran_pointer_component_init_array.f90](compiler-bugs/gfortran_pointer_component_init_array.f90)):

```fortran
! gfortran 17: an object of a type whose array POINTER component is
! initialized with an array target (=> table, F2008) crashes the program.
module m
    implicit none
    real, target :: table(4) = [1.0, 2.0, 3.0, 4.0]
    type t
        real, pointer :: row(:) => table
    end type t
end module m

program p
    use m
    implicit none
    type(t) :: x
    print *, size(x%row), x%row(3)
end program p
```

## 12. -fcoarray=single: EVENT_QUERY gives a garbage count after EVENT POST

- Component: libfortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran -fcoarray=single gfortran_event_count.f90 && ./a.out
32759 (varies)
```

Expected:

```
1
```

Reproducer ([gfortran_event_count.f90](compiler-bugs/gfortran_event_count.f90)):

```fortran
! gfortran 17 (-fcoarray=single): EVENT_QUERY gives a garbage count after
! EVENT POST. Expected: 1 (ifx gives 1).
program gfortran_event_count
use, intrinsic :: iso_fortran_env, only: event_type
implicit none
type(event_type) :: ev[*]
integer :: c
event post (ev)
call event_query(ev, c)
print *, c
end program gfortran_event_count
```

## 13. -fcoarray=single: LOCK of a lock the image already holds does not give STAT_LOCKED

- Component: libfortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran -fcoarray=single gfortran_lock_twice.f90 && ./a.out
F
```

Expected:

```
T
```

F2018 11.6.10: if the lock variable is already locked by the executing image, STAT= is assigned STAT_LOCKED.

Reproducer ([gfortran_lock_twice.f90](compiler-bugs/gfortran_lock_twice.f90)):

```fortran
! gfortran 17 (-fcoarray=single): LOCK of a lock this image already holds
! must be the error condition STAT_LOCKED. Expected: T (ifx gives T).
program gfortran_lock_twice
use, intrinsic :: iso_fortran_env, only: lock_type, stat_locked
implicit none
type(lock_type) :: lk[*]
integer :: st
lock (lk)
lock (lk, stat=st)
print *, st == stat_locked
end program gfortran_lock_twice
```

## 14. -fcoarray=single: CRITICAL (STAT=st) leaves st undefined

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran -fcoarray=single gfortran_critical_stat.f90 && ./a.out
-1 (unchanged)
```

Expected:

```
0
```

F2018 11.1.6: with no error, the STAT= variable is assigned zero.

Reproducer ([gfortran_critical_stat.f90](compiler-bugs/gfortran_critical_stat.f90)):

```fortran
! gfortran 17 (-fcoarray=single): CRITICAL (STAT=st) leaves st undefined;
! with no error, the standard makes it 0. Expected: 0. gfortran prints
! whatever st held (here -1, its initial value).
program gfortran_critical_stat
implicit none
integer :: st = -1, x = 0
critical (stat=st)
   x = x + 1
end critical
print *, st
end program gfortran_critical_stat
```

## 15. Array pointer initialized with an array target, real, pointer :: pt(:) => table, has size zero when used

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_pointer_init_array.f90 && ./a.out
(an empty line)
```

Expected:

```
1.0 2.0 3.0 4.0
```

A scalar pointer so initialized works. The 20261129 build and 16.2 crash (SIGSEGV) instead. Possibly the same bug as #11, a pointer component initialized the same way.

Reproducer ([gfortran_pointer_init_array.f90](compiler-bugs/gfortran_pointer_init_array.f90)):

```fortran
! gfortran 17 and 16.2: an array pointer initialized with an array target
! (F2008 pointer initialization, "real, pointer :: pt(:) => table") is wrong
! when the pointer is used: gfortran 17.0.0 20261220 prints an empty line, as
! if pt had size zero; 20261129 and 16.2 crash (SIGSEGV). A scalar pointer
! initialized with a scalar target works. Expected: 1.0 2.0 3.0 4.0
program gfortran_pointer_init_array
implicit none
real, target :: table(4) = [1., 2., 3., 4.]
real, pointer :: pt(:) => table
print *, pt
end program gfortran_pointer_init_array
```

## 16. Assigning a scalar of another length to an allocated deferred-length CHARACTER array keeps the old length

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_deferred_length_scalar_assign.f90 && ./a.out
10
```

Expected:

```
1
```

F2018 10.2.1.3: the variable is reallocated if its length type parameter differs from the expression's. Also in 16.2.

Reproducer ([gfortran_deferred_length_scalar_assign.f90](compiler-bugs/gfortran_deferred_length_scalar_assign.f90)):

```fortran
! gfortran 17 and 16.2: assigning a scalar of another length to an allocated
! deferred-length CHARACTER array must reallocate it with the length of the
! scalar (F2018 10.2.1.3). gfortran keeps the old length. Expected: 1
! (ifx gives 1).
program gfortran_deferred_length_scalar_assign
  implicit none
  character(len=:), allocatable :: p(:)
  allocate (character(len=10) :: p(2))
  p = ' '
  print *, len(p)
end program
```

## 17. ICE: ASSOCIATE with an array function result of a type with a CLASS(*) component, then SELECT TYPE on items(1)%key

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_associate_class_star_component.f90 && ./a.out
f951.exe: internal compiler error: Segmentation fault
```

Expected:

```
42
```

Also in 16.2.

Reproducer ([gfortran_associate_class_star_component.f90](compiler-bugs/gfortran_associate_class_star_component.f90)):

```fortran
! gfortran 16.2 and 17: an internal compiler error (segmentation fault).
! ifx 2025 and sfort print 42.
module assoc_class_star_m
implicit none
type :: item_t
  class(*), allocatable :: key
end type
contains
function keys() result(r)
  type(item_t), allocatable :: r(:)
  allocate (r(1))
  r(1)%key = 42
end function
end module
program assoc_class_star
use assoc_class_star_m
implicit none
associate (items => keys())
  select type (key => items(1)%key)
  type is (integer); print *, key
  end select
end associate
end program
```

## 18. ALLOCATABLE CLASS function result passed as an actual argument is not finalized

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_final_result_actual.f90 && ./a.out
show 3
end
```

Expected:

```
show 3
final 3
end
```

F2018 7.5.6.3 p5: a nonpointer function result is finalized after execution of the statement that references it. Also in 16.2.

Reproducer ([gfortran_final_result_actual.f90](compiler-bugs/gfortran_final_result_actual.f90)):

```fortran
! The ALLOCATABLE CLASS result of make(), passed to a procedure, must be
! finalized after the statement (F2018 7.5.6.3). gfortran 17 does not
! finalize it; ifx does.
module m
  implicit none
  type :: t
    integer :: n = 0
  contains
    final :: t_final
  end type
contains
  subroutine t_final(x)
    type(t), intent(inout) :: x
    print *, 'final', x%n
  end subroutine
  function make(n) result(s)
    integer, intent(in) :: n
    class(t), allocatable :: s
    allocate (s, source=t(n))
  end function
  subroutine show(s)
    class(t), intent(in) :: s
    print *, 'show', s%n
  end subroutine
end module

program final_result_actual
  use m
  implicit none
  call show(make(3))
  print *, 'end'
end program
```

## 19. Deferred-length CHARACTER array component copied into a deferred-length array: later element assignment makes all elements the first

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_deferred_char_component_copy.f90 && ./a.out
4 3 [longlonglong]
```

Expected:

```
4 3 [longs   abcd]
```

Not with a plain array as the source. Also in 16.2.

Reproducer ([gfortran_deferred_char_component_copy.f90](compiler-bugs/gfortran_deferred_char_component_copy.f90)):

```fortran
! Copying a deferred-length CHARACTER array component into a deferred-length
! array variable, c = b%columns, then assigning an element of the copy.
! Expected: 4 3 [longs   abcd]; gfortran 17 gives [longlonglong].
program deferred_char_component_copy
  implicit none
  type :: table
    character(len=:), allocatable :: columns(:)
  end type
  type(table) :: b
  character(len=:), allocatable :: c(:)
  b%columns = ['long', 's   ', 'ijkl']
  c = b%columns
  c(3) = 'abcdefgh'
  print *, len(c), size(c), '[', c, ']'
end program
```

## 20. Deferred-length array assigned a zero-size typed constructor [character(len=5) ::] gets length 0, not 5

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_zero_size_char_length.f90 && ./a.out
0 0
```

Expected:

```
0 5
```

F2018 10.2.1.3. Also in 16.2.

Reproducer ([gfortran_zero_size_char_length.f90](compiler-bugs/gfortran_zero_size_char_length.f90)):

```fortran
! A deferred-length array assigned a zero-size constructor of length 5 takes
! that length (F2018 10.2.1.3). gfortran 17 gives 0.
program zero_size_char_length
  implicit none
  character(:), allocatable :: s(:)
  s = [character(len=5) ::]
  print *, size(s), len(s)
end program
```

## 21. [17 regression] DTIME segfaults on Windows (MinGW-w64)

- Component: libfortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_dtime_crash.f90 && ./a.out
Program received signal SIGSEGV
```

Expected:

```
T T T
```

16.2 works. Seen only on Windows (MinGW-w64).

Reproducer ([gfortran_dtime_crash.f90](compiler-bugs/gfortran_dtime_crash.f90)):

```fortran
! gfortran's extension DTIME (function or subroutine) gives user and system
! CPU times since its last reference. A program built by gfortran 17
! (20261129, MinGW-w64) stops with SIGSEGV in DTIME; gfortran 16.2 prints
! T T T.
program gfortran_dtime_crash
  implicit none
  real :: ta(2), d
  d = dtime(ta)
  print *, d >= 0, ta(1) >= 0, ta(2) >= 0
end program gfortran_dtime_crash
```

## 22. IMPLICIT NONE (EXTERNAL): reference to a dummy function with an interface or EXTERNAL: 'requires an EXTERNAL attribute'

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_implicit_none_external_dummy.f90 && ./a.out
Error: Dummy procedure 'f' at (1) requires an EXTERNAL attribute
```

Expected:

```
compiles; prints 6.0
```

A CALL of a dummy subroutine is accepted. Also in 16.2.

Reproducer ([gfortran_implicit_none_external_dummy.f90](compiler-bugs/gfortran_implicit_none_external_dummy.f90)):

```fortran
! IMPLICIT NONE (EXTERNAL) (F2018 8.7) requires a procedure referenced
! by its name to have the EXTERNAL attribute. A dummy function that has it
! (or an interface) satisfies that, but gfortran 16.2 and 17 reject the
! reference when the IMPLICIT NONE is in the procedure itself: "Dummy
! procedure 'f' at (1) requires an EXTERNAL attribute". (An internal
! procedure under its host's IMPLICIT NONE, or a CALL of a dummy
! subroutine, is accepted.) ifx 2025 compiles this and prints 6.0.
module gfortran_implicit_none_external_dummy_m
  implicit none (type, external)
contains
  real function half(x)
    real, intent(in) :: x
    half = x/2
  end function half
  real function twice(x, f)
    implicit none (type, external)
    real, intent(in) :: x
    real, external :: f
    twice = 4*f(x)
  end function twice
end module gfortran_implicit_none_external_dummy_m

program gfortran_implicit_none_external_dummy
  use gfortran_implicit_none_external_dummy_m
  implicit none (type, external)
  print *, twice(3.0, half)
end program gfortran_implicit_none_external_dummy
```

## 23. FINDLOC of a named constant REAL array for an INTEGER value, folded at compile time, finds nothing

- Component: fortran
- Version: 17.0 (trunk)

Description:

```
$ gfortran gfortran_findloc_constant_mixed.f90 && ./a.out
2 1
0 0
2 1
0 0
```

Expected:

```
2 1 on each line
```

F2018 16.9.80: VALUE need only be in type conformance with ARRAY, as for ==. With a variable, or with VALUE 7.0, the result is right. Also in 16.2.

Reproducer ([gfortran_findloc_constant_mixed.f90](compiler-bugs/gfortran_findloc_constant_mixed.f90)):

```fortran
! FINDLOC of a named constant REAL array for an INTEGER value, folded at
! compile time, finds nothing; for a variable, or for a REAL value, it finds
! the 7s. VALUE need only be in type conformance with ARRAY as for == (F2018
! 16.9.80), and 7.0 == 7. Expected: "2 1" on each line.
program gfortran_findloc_constant_mixed
implicit none
real, parameter :: rp(2,3) = reshape([1.,7.,7.,2.,0.,7.],[2,3])
real :: rv(2,3) = reshape([1.,7.,7.,2.,0.,7.],[2,3])
print *, findloc(rv, 7, dim=2)
print *, findloc(rp, 7, dim=2)
print *, findloc(rp, 7.0, dim=2)
print *, findloc(rp, 7)
end program gfortran_findloc_constant_mixed
```

## 24. [wrong-code] 2**f(): the function in the exponent of an integer power is called three times

- Component: fortran
- Version: 17.0 (trunk)
- Keywords: wrong-code

Description:

```
$ gfortran gfortran_power_call_repeated.f90 && ./a.out
          16           3
```

Expected:

```
           4           1
```

An integer power whose base is a constant power of two and whose exponent
is a function reference calls the function several times: three times for
`2**f()` and `2_8**f()`, four for `4**f()` and `(-2)**f()`. A function with
a side effect then gives a wrong value: here `f` returns 2 on its first
call, so `2**f()` is 4, but gfortran computes `1 << f()` from the third
call. The same with -O0, -O1 and -O2; also in 16.2.0. ifx 2025 and LFortran
0.71 give `4 1`.

The exponent is not saved before it is used in the expansion into a shift.
`-fdump-tree-original`:

```
k = f () <= 31 ? f () >= 0 ? 1 << f () : 0 : 0;
```

The program is standard-conforming: `f` changes `calls`, which the
statement `k = 2**f()` does not reference. A processor may leave out a
function reference whose value it does not need (F2018 10.1.7), but not
evaluate it more than once. Found in a random test whose
`irad = 2**pick(1, 4)` draws three random numbers instead of one.

Reproducer ([gfortran_power_call_repeated.f90](compiler-bugs/gfortran_power_call_repeated.f90)):

```fortran
! gfortran 17 and 16.2: an integer power 2**f(), with a function reference
! as the exponent, calls f three times (4**f() and (-2)**f(), four
! times), so a function with a side effect gives a wrong value: here f
! returns 2 on its first call, and 2**f() should be 4. A function reference
! is evaluated once (F2018 10.1.7 allows leaving it out where its value is
! not needed, not evaluating it again). Expected: 4 1.
program gfortran_power_call_repeated
implicit none
integer :: calls = 0, k
k = 2**f()
print *, k, calls
contains
integer function f()
calls = calls + 1
f = calls + 1
end function f
end program gfortran_power_call_repeated
```
