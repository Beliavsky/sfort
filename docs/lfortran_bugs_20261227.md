# LFortran 0.71.0: four bugs, and a note on #18262

Found by running reproducers of bugs in other compilers through LFortran
0.71.0 (conda-forge, Windows 11, linking with MSVC 2022). Each section below
is written as a GitHub issue. I searched the existing issues first; already
reported, and so not repeated here: FORALL with a type in its header
(#21660), and CRITICAL (#12396).

---

## 1. Typed array constructor with a non-constant CHARACTER length and two or more elements crashes the compiler: "std::exception: bad array new length"

```fortran
program t
    implicit none
    integer :: n
    n = 3
    print *, [character(len=n) :: 'a', 'bc']
end program t
```

```console
$ lfortran t.f90
std::exception: bad array new length
```

The same happens with `--show-asr`, and in an assignment
(`a = [character(len=n) :: 'a', 'bcdef']` with
`character(:), allocatable :: a(:)`). It does not happen with a constant
length (`character(len=3)`), nor with a single element
(`[character(len=n) :: 'a']`).

Expected (F2018 7.8: the type-spec gives each element the length `n`,
padding or truncating it):

```
 a  bc 
```

gfortran 17 and ifx 2025 print that; gfortran 16 rejects the program
("size of variable 'A.0' is too large").

---

## 2. A function result is finalized before the procedure it is passed to runs

```fortran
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

LFortran 0.71.0:

```
 final 3
 show 3
 end
```

Expected:

```
 show 3
 final 3
 end
```

F2018 7.5.6.3 (when finalization occurs): "If an executable construct
references a nonpointer function, the result is finalized after execution
of the innermost executable construct containing the reference." So the
result must still exist while `show` runs, and its finalization comes after
the CALL statement. ifx 2025 prints the expected output. (gfortran 17 does not
finalize it at all; possibly related here: #14555, an allocatable
finalizable function result passed as an actual argument is never
finalized.)

---

## 3. Assigning a scalar to an allocated deferred-length CHARACTER array keeps the old length, even with `--realloc-lhs-arrays`

```fortran
program deferred_assign
  implicit none
  character(len=:), allocatable :: p(:)
  allocate (character(len=10) :: p(2))
  p = ' '
  print *, len(p)
end program
```

```console
$ lfortran --realloc-lhs-arrays deferred_assign.f90 && ./deferred_assign
          10
```

Expected: `1`. F2018 10.2.1.3 (intrinsic assignment): if the variable is an
allocated allocatable whose deferred length parameter differs from the
expression's, it is deallocated and then allocated with the expression's
length (here 1, the length of `' '`), keeping its bounds since the
expression is scalar. ifx 2025 prints 1.
gfortran 17 and 16.2 have the same bug (they print 10).

---

## 4. The C preprocessor rejects a character constant in `#if`

```fortran
program p
#if 'A' == 65
print *, 'yes'
#else
print *, 'no'
#endif
end program p
```

```console
$ lfortran --cpp p.F90
C preprocessor error: token ''A'' is not valid in preprocessor expressions
 --> p.F90:2:4
```

Expected: `yes`. In a C preprocessor's `#if`, a character constant is an
integer constant (C17 6.10.1, 6.4.4.4), and `'A'` is 65 in ASCII; gcc's
cpp, which gfortran uses, and clang's accept it. Fortran has no standard
preprocessor, so this is a compatibility matter rather than a conformance
one; it matters for code that uses cpp-style conditionals written for
gfortran. (gfortran 17 itself crashes on this program, with an internal
compiler error.)

---

## Note for #18262 (array pointer component with an initial target)

On Windows with 0.71.0, this program compiles but the executable crashes
with an access violation (exit code -1073741819, 0xC0000005), where #18262
reports the compiler aborting on a similar program:

```fortran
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

Expected: `4 3.00000000` (ifx 2025 prints `4 3.000000`). gfortran 17 also
crashes at run time.
