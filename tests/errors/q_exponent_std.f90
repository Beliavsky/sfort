! SFORT-OPTIONS: -std=f2018
! The exponent letter Q of a REAL(16) literal is a GNU extension.
program q_exponent_std
    implicit none
    print *, 1.5q0
end program q_exponent_std
! EXPECT-EXIT: 1
! EXPECT-STDERR: q_exponent_std.f90:5:14: error: the exponent letter Q, as in 1.0Q0, is not standard Fortran, not allowed with -std=f2018
