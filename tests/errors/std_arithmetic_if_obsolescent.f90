program p
integer :: i = 1
if (i) 10, 20, 30
10 print *, 1
20 print *, 2
30 print *, 3
end program p
! SFORT-OPTIONS: -std=f2008
! EXPECT-EXIT: 0
! EXPECT-STDERR: std_arithmetic_if_obsolescent.f90:3:1: warning: the arithmetic IF is obsolescent in Fortran 90
