module m
    implicit none
contains
    pure integer function f(x)
        integer :: x
        f = x
    end function f
end module m
program p
    use m
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_nointent.f90:5:20: error: dummy argument "x" of function "f" must be INTENT(IN), since a function may not change its arguments
