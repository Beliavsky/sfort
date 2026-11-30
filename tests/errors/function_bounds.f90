module m
    implicit none
contains
    pure real function f(x)
        real, intent(in) :: x(:)
        f = x(size(x) + 1)
    end function f
end module m
program p
    use m
    print *, f([1.0, 2.0])
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: function_bounds.f90:6:13: error: index 3 is outside the bounds 1:2 of array "x"
