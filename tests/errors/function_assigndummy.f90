module m
    implicit none
contains
    pure integer function f(x)
        integer, intent(in) :: x
        x = 2
        f = x
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_assigndummy.f90:6:9: error: cannot assign to INTENT(IN) argument "x"
