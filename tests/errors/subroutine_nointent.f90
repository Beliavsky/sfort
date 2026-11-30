module m
    implicit none
contains
    subroutine s(x)
        integer :: x
        x = 1
    end subroutine s
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_nointent.f90:5:20: error: dummy argument "x" of subroutine "s" needs INTENT(IN), INTENT(OUT) or INTENT(INOUT)
