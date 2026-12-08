program p
print *, [1, 2]
end program p
! SFORT-OPTIONS: -std=f95
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_bracket_constructor.f90:2:10: error: an array constructor in [ ] is Fortran 2003, not allowed with -std=f95
