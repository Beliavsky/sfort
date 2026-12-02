program p
    implicit none
    call solve(1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: call_unknown.f90:3:5: error: unknown subroutine "solve"; a subroutine from a module needs a USE statement
