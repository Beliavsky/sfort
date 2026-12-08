program p
real*8 :: x = 1
print *, x
end program p
! SFORT-OPTIONS: -std=f2008
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_sized_type.f90:2:5: error: the "*n" form of a type, as in REAL*8, is not standard Fortran, not allowed with -std=f2008
