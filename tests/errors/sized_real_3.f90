program p
real*3 :: x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: sized_real_3.f90:2:1: error: REAL kind 3 is not supported; sfort has REAL kinds 4, 8 and 16
