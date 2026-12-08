program p
#if 09
#endif
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_bad_number.f90:2:2: error: invalid number "09" in #if
