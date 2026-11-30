module m
    implicit none
contains
    pure real function f(x)
        real, intent(in) :: x(:)
        f = sum(x)
    end function f
end module m
program p
    use m
    print *, f(1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_argrank.f90:11:16: error: argument "x" of "f" must be an array of rank 1
