program p
    implicit none
    call solve(1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: call_unknown.f90:3:5: error: unknown subroutine "solve" (user-defined subroutines are not supported yet)
