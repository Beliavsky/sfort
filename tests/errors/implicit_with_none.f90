program p
implicit none
implicit real (a)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: implicit_with_none.f90:3:1: error: IMPLICIT NONE and another IMPLICIT statement cannot both be given
