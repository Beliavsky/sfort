module m
    implicit none
contains
    pure integer function f(x)
        integer, intent(in) :: x
        f = x
    end function f
end module m
program p
    implicit none
    print *, f(1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_notused.f90:11:14: error: unknown function "f"; a function from a module needs a USE statement
