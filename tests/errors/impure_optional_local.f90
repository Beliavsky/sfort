module m
    implicit none
contains
    pure integer function f(x)
        integer, intent(in) :: x
        integer, optional :: k
        f = x
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: impure_optional_local.f90:6:30: error: "k" is not a dummy argument, so it cannot be OPTIONAL
