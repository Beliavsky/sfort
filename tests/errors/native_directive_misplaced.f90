! EXPECT-EXIT: 1
! EXPECT-STDERR: native_directive_misplaced.f90:4:1: error: !$sfort native must come right before a MODULE statement
! The directive marks the module that follows it.
!$sfort native
program main
    print *, 1
end program main
