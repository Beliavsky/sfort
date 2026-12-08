program p
#if 1 / (2 - 2)
#endif
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_division_by_zero.f90:2:2: error: division by zero in #if
