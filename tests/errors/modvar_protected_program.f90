program p
    implicit none
    integer, protected :: n
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: modvar_protected_program.f90:3:27: error: the PROTECTED attribute is only allowed in a module
