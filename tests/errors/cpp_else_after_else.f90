program p
#if 1
#else
#else
#endif
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_else_after_else.f90:4:2: error: #else after #else
