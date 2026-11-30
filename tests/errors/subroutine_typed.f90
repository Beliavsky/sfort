module m
    implicit none
contains
    integer subroutine s()
    end subroutine s
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_typed.f90:4:5: error: a subroutine has no type
