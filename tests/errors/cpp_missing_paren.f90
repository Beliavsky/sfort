program p
#if (1 + 2
#endif
end program p
! SFORT-OPTIONS: -cpp
! EXPECT-EXIT: 1
! EXPECT-STDERR: cpp_missing_paren.f90:2:2: error: missing ")" in #if expression
