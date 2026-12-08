program p
#endif
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_endif_without_if.f90:2:2: error: #endif without #if
