module m
contains
    integer function f(x)
        integer, intent(out) :: x
        x = 1
        f = 2
    end function f
end module m
program p
    use m
    implicit none
    print *, f(3)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_out_constant.f90:12:16: error: argument "x" of "f" is INTENT(OUT), so it must be a variable
