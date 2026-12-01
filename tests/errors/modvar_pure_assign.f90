module m
    implicit none
    integer :: n = 0
contains
    pure integer function f(x)
        integer, intent(in) :: x
        n = x
        f = x
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: modvar_pure_assign.f90:7:9: error: pure function "f" cannot change the module variable "n"
