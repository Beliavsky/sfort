module m
    implicit none
contains
    pure integer function f(x)
        integer, intent(in) :: x
        if (x > 0) f = x
    end function f
end module m
program p
    use m
    print *, f(1)
    print *, f(-1)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: function_noresult.f90:4:5: error: function "f" returns without setting its result "f"
