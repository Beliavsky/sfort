module m
    implicit none
contains
    subroutine s(x, y)
        integer, intent(inout) :: x
        integer, intent(in) :: y
        x = y
    end subroutine s
end module m
program p
    use m
    integer :: k
    k = 1
    call s(k, k)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_alias.f90:14:12: error: "k" is passed to "s" twice, and argument "x" can change it
