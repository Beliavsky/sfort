module m
    implicit none
contains
    pure real function f(x, y)
        real, intent(in) :: x, y
        f = x + y
    end function f
end module m
program p
    use m
    print *, f(1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_argmissing.f90:11:14: error: function "f" requires the argument "y"
