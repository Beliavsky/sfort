module m
    implicit none
contains
    pure real function f(n, x)
        integer, intent(in) :: n
        real, intent(in) :: x(n)
        f = x(1)
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_explicitdummy.f90:6:29: error: dummy array "x" must have assumed shape, such as x(:)
