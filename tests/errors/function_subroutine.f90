module m
    implicit none
contains
    pure subroutine s(x)
        integer, intent(in) :: x
    end subroutine s
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: function_subroutine.f90:4:10: error: subroutines are not supported yet; only pure functions are
