module m
    implicit none
contains
    integer function f(x)
        integer, intent(in) :: x
        f = x
    end function f
end module m
program p
    use m
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_notpure.f90:4:5: error: only PURE and ELEMENTAL functions are supported; declare this function PURE
