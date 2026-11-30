module m
    implicit none
contains
    subroutine s(x)
        integer, intent(out) :: x
        x = 1
    end subroutine s
    subroutine t(y)
        integer, intent(in) :: y
        call s(y)
    end subroutine t
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_intentin_onward.f90:10:16: error: cannot pass INTENT(IN) argument "y" to argument "x", which is INTENT(OUT)
