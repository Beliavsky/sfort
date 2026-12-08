program p
integer :: i = 1
print *, (i > 0 ? 1 : 2)
end program p
! SFORT-OPTIONS: -std=f2018
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_conditional_expression.f90:3:10: error: a conditional expression is Fortran 2023, not allowed with -std=f2018
