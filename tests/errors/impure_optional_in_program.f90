program p
    implicit none
    integer, optional :: k
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: impure_optional_in_program.f90:3:26: error: "k" is not a dummy argument, so it cannot be OPTIONAL
