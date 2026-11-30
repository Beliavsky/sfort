module m
    implicit none
contains
    subroutine s(n)
        integer, intent(in) :: n
        if (n > 0) call s(n - 1)
    end subroutine s
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_recursion.f90:6:20: error: subroutine "s" calls itself; recursive procedures are not supported yet
