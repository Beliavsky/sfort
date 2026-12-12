program p
implicit none
complex :: z
z = (1.0, 2.0)
print *, z%re
end program p
! SFORT-OPTIONS: -std=f2003
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_complex_part.f90:5:12: error: the complex part designator %re is Fortran 2008, not allowed with -std=f2003
