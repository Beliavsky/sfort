module m
    implicit none
contains
    pure real(8) function f(x)
        real(8), intent(in) :: x
        f = 2*x
    end function f
end module m
program p
    use m
    print *, f(1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_argtype.f90:11:16: error: argument "x" of "f" must be REAL(8), not REAL(4)
