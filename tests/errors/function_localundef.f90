module m
    implicit none
contains
    pure integer function f(x)
        integer, intent(in) :: x
        integer :: k
        if (x > 0) k = x
        f = k
    end function f
end module m
program p
    use m
    print *, f(3)
    print *, f(0)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: function_localundef.f90:8:9: error: variable "k" is used before it is defined
