program p
#else
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_else_without_if.f90:2:2: error: #else without #if
