module m
    implicit none
contains
    pure integer function f(x)
        integer, intent(out) :: x
        f = 1
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_intentout.f90:5:33: error: dummy argument "x" of function "f" must be INTENT(IN), since a function may not change its arguments
