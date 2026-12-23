program p
#line 0
end program p
! SFORT-OPTIONS: -std=f2028
! EXPECT-EXIT: 1
! EXPECT-STDERR: fpp_line_zero.f90:2:2: error: #line requires a positive line number
