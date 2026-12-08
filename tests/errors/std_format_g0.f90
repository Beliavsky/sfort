program p
print '(g0)', 1.5
end program p
! SFORT-OPTIONS: -std=f2003
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_format_g0.f90:2:7: error: the G0 edit descriptor is Fortran 2008, not allowed with -std=f2003
