program p
#if
#endif
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_if_no_expression.f90:2:2: error: #if with no expression
