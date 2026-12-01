program p
    implicit none
    x = 1.5
end program p
! SFORT-OPTIONS: --implicit-typing
! EXPECT-EXIT: 1
! EXPECT-STDERR: implicit_none_stated.f90:3:5: error: undeclared variable "x"
