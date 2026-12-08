program p
double complex :: z
z = 1
end program p
! SFORT-OPTIONS: -std=f2018
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_double_complex.f90:2:1: error: DOUBLE COMPLEX is not standard Fortran, not allowed with -std=f2018
