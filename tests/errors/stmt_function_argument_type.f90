program p
real :: area, r
area(r) = 3.14 * r * r
print *, area(2)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: stmt_function_argument_type.f90:4:15: error: argument 1 of statement function "area" must be REAL(4), not INTEGER(4)
