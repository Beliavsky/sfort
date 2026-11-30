module m
    implicit none
contains
    subroutine s()
        print *, 1
    end subroutine s
    pure integer function f(x)
        integer, intent(in) :: x
        call s()
        f = x
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_function_calls_impure.f90:9:9: error: "s" is not pure, so pure function "f" cannot call it
