module m
contains
    pure integer function f(x)
        integer, intent(inout) :: x
        x = x + 1
        f = x
    end function f
end module m
program p
    use m
    print *, 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_inout_pure.f90:4:35: error: dummy argument "x" of function "f" must be INTENT(IN), since it is PURE or ELEMENTAL
