module m
    implicit none
contains
    pure integer function f(n)
        integer, intent(in) :: n
        f = g(n)
    end function f
    pure integer function g(n)
        integer, intent(in) :: n
        g = n
        if (n > 0) g = f(n - 1)
    end function g
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_recurse2.f90:6:13: error: function "f" calls itself through "g"; recursive procedures are not supported yet
