module m
    implicit none
contains
    pure real function f(x)
        real, intent(in) :: x
        f = x
    end function f
end module m
program p
    use m
    print *, f(z=1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_argkeyword.f90:11:16: error: function "f" has no argument named "z"
