! SFORT-OPTIONS: --named-constants
! --named-constants: the Fortran backend writes as a named constant a local
! variable that gets its value once and that nothing changes (no assignment,
! READ, argument to a procedure whose dummy is not INTENT(IN), DO variable,
! ... in its unit or the unit's internal procedures): one given its value by
! its initializer, or by one of the unlabeled assignments that begin the
! executable part, of a constant expression naming only named constants
! declared before it. Not a variable changed elsewhere, a module variable,
! a dummy or function result, an array whose element is passed to a
! procedure (sequence association needs a variable) or in IS_CONTIGUOUS,
! one whose value references an intrinsic not allowed in a constant
! expression (COMMAND_ARGUMENT_COUNT), one whose value names
! a variable declared with it or after it, nor one assigned after the first
! statement that is not such an assignment.
module named_constants_mod
    implicit none
    integer :: shared = 4
end module named_constants_mod

program backend_named_constants
    use named_constants_mod
    implicit none
    integer, parameter :: dp = kind(1.0d0)
    integer :: limit = 10, counter = 0
    real, save :: weights(3) = [0.5, 0.25, 0.25]
    character(len=5) :: greeting = 'hello'
    integer :: n, m, late, used_first, k, nargs
    real(dp) :: tol, half
    real :: table(4), passed(4)
    character(len=8) :: fmt
    complex :: z
    real, external :: scaled
    used_first = 1
    n = 6
    tol = 1.0e-8_dp
    half = 0.5_dp*n
    table = [1., 2., 3., 4.]
    passed = 0.0
    fmt = '(a,i4)'
    z = (1.0, -2.0)
    nargs = command_argument_count()
    m = n + used_first
    counter = counter + 1
    call show(passed(2), 3)
    late = 3
    call report(limit)
    do k = 1, n
        counter = counter + k
    end do
    write (*, fmt) 'n =', n
    print *, limit, counter, weights, greeting, tol, half, table, z
    print *, m, late, used_first, shared, total(n), scaled(2.0), nargs
contains
    subroutine report(i)
        integer, intent(in) :: i
        print *, 'limit', i, late
    end subroutine report

    integer function total(j)
        integer, intent(in) :: j
        integer :: start
        start = 100
        total = start + j
    end function total
end program backend_named_constants

subroutine show(x, len_x)
    implicit none
    integer, intent(in) :: len_x
    real, intent(in) :: x(len_x)
    print *, x
end subroutine show

real function scaled(x)
    implicit none
    real, intent(in) :: x
    real :: factor
    factor = 2.5
    scaled = factor*x
end function scaled
! EMIT-CONTAINS: integer, parameter :: dp = kind(1.0d0), limit = 10, n = 6, used_first = 1
! EMIT-CONTAINS: integer :: counter = 0, m, late, k, nargs
! EMIT-CONTAINS: nargs = command_argument_count()
! EMIT-CONTAINS: real, parameter :: weights(3) = [0.5, 0.25, 0.25], table(4) = [1., 2., 3., 4.]
! EMIT-CONTAINS: character(len=5), parameter :: greeting = 'hello'
! EMIT-CONTAINS: real(dp), parameter :: tol = 1.0e-8_dp, half = 0.5_dp*n
! EMIT-CONTAINS: character(len=8), parameter :: fmt = '(a,i4)'
! EMIT-CONTAINS: complex, parameter :: z = (1.0, -2.0)
! EMIT-CONTAINS: integer, parameter :: start = 100
! EMIT-CONTAINS: real, parameter :: factor = 2.5
! EMIT-CONTAINS: pure function scaled(x) result(scaled_res)
! EMIT-CONTAINS: integer :: shared = 4
! EMIT-CONTAINS: passed = 0.0
! EMIT-CONTAINS: m = n + used_first
! EMIT-CONTAINS: late = 3
! EMIT-LACKS: table = [1., 2., 3., 4.]
! EMIT-LACKS: real(dp) :: tol
! EMIT-LACKS: character(len=8) :: fmt
! EMIT-LACKS: real :: table
