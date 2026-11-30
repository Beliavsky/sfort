module m
    implicit none
contains
    function f(x)
        integer, intent(inout) :: x
        integer :: f
        x = x + 1
        f = x
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: impure_function_inout.f90:5:35: error: dummy argument "x" of function "f" must be INTENT(IN), since a function may not change its arguments
