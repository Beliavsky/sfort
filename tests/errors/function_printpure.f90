module m
    implicit none
contains
    pure integer function f(x)
        integer, intent(in) :: x
        print *, x
        f = x
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_printpure.f90:6:9: error: PRINT is not allowed in pure function "f"
