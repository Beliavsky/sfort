module m
    implicit none
contains
    subroutine s(f)
        real, external :: f
        call f(1.0)
    end subroutine s
end module m
program p
    use m
    implicit none
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: implicit_dummy_call_function.f90:6:9: error: "f" is declared as a function; use it in an expression, not with CALL
