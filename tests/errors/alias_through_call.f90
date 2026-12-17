! A variable passed twice to a subroutine that changes both dummies through
! calls: an error, as when it assigns them itself.
program alias_through_call_changes
    implicit none
    integer :: k
    k = 1
    call outer(k, k)
    print *, k
end program alias_through_call_changes

subroutine outer(a, b)
    integer :: a, b
    call bump(a)
    call bump(b)
end subroutine outer

subroutine bump(n)
    integer :: n
    n = n + 1
end subroutine bump
! EXPECT-EXIT: 1
! EXPECT-STDERR: alias_through_call.f90:7:16: error: "k" is passed to "outer" twice, and argument "a" can change it
