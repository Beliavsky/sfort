module m
    implicit none
contains
    pure integer function f(x)
        integer, intent(out) :: x
        f = 1
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_intentout.f90:5:25: error: only INTENT(IN) is supported, since functions must be pure
