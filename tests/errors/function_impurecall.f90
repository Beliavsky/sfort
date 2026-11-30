module m
    implicit none
contains
    pure real function f(x)
        real, intent(in) :: x
        real :: r
        call random_number(r)
        f = x + r
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_impurecall.f90:7:9: error: "random_number" is not pure, so pure function "f" cannot call it
