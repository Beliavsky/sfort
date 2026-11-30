module m
    implicit none
contains
    pure integer function f(x)
        integer, intent(in) :: x
        f = 0
        if (present(x)) f = x
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: impure_present_not_optional.f90:7:21: error: "x" is not an OPTIONAL dummy argument
