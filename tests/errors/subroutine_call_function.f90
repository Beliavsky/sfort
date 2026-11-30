module m
    implicit none
contains
    pure integer function f(x)
        integer, intent(in) :: x
        f = x
    end function f
end module m
program p
    use m
    call f(1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_call_function.f90:11:5: error: "f" is a function; use it in an expression, not with CALL
