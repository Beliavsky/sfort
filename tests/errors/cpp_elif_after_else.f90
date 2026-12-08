program p
#if 0
#else
#elif 1
#endif
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_elif_after_else.f90:4:2: error: #elif after #else
