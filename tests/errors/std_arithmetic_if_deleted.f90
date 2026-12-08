program p
integer :: i = 1
if (i) 10, 20, 30
10 continue
20 continue
30 continue
end program p
! SFORT-OPTIONS: -std=f2018
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_arithmetic_if_deleted.f90:3:1: error: the arithmetic IF was deleted in Fortran 2018, not allowed with -std=f2018
