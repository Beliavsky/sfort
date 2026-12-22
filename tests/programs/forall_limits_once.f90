! A FORALL's limits and strides are evaluated once, before its first
! statement: a function with a side effect called in a limit runs once, and
! a statement changing what a limit uses does not change the limit.
program forall_limits_once
    implicit none
    integer :: k(2), a(2), b(2), m(4), n, i, calls
    calls = 0
    k = 0
    forall (i = 1:count_calls(k))
        a(i) = k(i)
        b(i) = k(i)
    end forall
    print *, a, b, calls
    m = 0
    n = 3
    forall (i = 1:m(1) + n)
        m(i) = 9
        m(i + 1) = i
    end forall
    print *, m
contains
    integer function count_calls(k)
        integer, intent(inout) :: k(2)
        k = k + [3, 4]
        calls = calls + 1
        count_calls = 2
    end function count_calls
end program forall_limits_once
