program p
real :: x
f(x) = x + 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: stmt_function_no_type.f90:3:1: error: statement function "f" has no type; declare it (sfort assumes IMPLICIT NONE; run with --implicit-typing to allow implicit typing)
