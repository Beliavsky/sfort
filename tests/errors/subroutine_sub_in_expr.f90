module m
    implicit none
contains
    subroutine s(x)
        integer, intent(in) :: x
    end subroutine s
end module m
program p
    use m
    print *, s(1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_sub_in_expr.f90:10:14: error: "s" is a subroutine; call it with CALL
