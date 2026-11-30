module m
    implicit none
contains
    subroutine s(x)
        integer, intent(inout) :: x
        x = x + 1
    end subroutine s
end module m
program p
    use m
    integer :: k
    k = 1
    call s(k + 1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_expression.f90:13:14: error: argument "x" of "s" is INTENT(INOUT), so it must be a variable
