module m
    implicit none
contains
    function r() result(y)
        real :: y
        call random_number(y)
    end function r
    pure real function f(x)
        real, intent(in) :: x
        f = x + r()
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: impure_pure_calls_impure_fn.f90:10:17: error: "r" is not pure, so pure function "f" cannot call it
