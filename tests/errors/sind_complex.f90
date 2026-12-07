program p
implicit none
complex :: z = (1.0, 0.0)
print *, sind(z)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: sind_complex.f90:4:10: error: the argument of SIND must be REAL
