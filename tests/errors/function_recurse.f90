module m
    implicit none
contains
    pure integer function f(n) result(r)
        integer, intent(in) :: n
        r = 1
        if (n > 1) r = n * f(n - 1)
    end function f
end module m
program p
    use m
    print *, f(5)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_recurse.f90:7:28: error: function "f" calls itself; recursive procedures are not supported yet
