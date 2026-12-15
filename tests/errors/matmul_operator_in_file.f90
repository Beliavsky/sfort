! The matrix product operator @ is the REPL's shorthand, stored as
! matmul or dot_product; in a source file it is not Fortran.
program matmul_operator_in_file
  real :: x(2) = 1
  print *, x @ x
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: matmul_operator_in_file.f90:5:14: error: unexpected text at end of statement, found "@"
