module m
    implicit none
contains
    pure integer function f(x)
        integer, intent(in) :: x
        if (x < 0) stop 1
        f = x
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_stoppure.f90:6:20: error: STOP is not allowed in pure function "f"; ERROR STOP is
