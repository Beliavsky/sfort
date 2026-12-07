program p
implicit none
print *, (1 ? 1 : 2)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: cond_expr_condition.f90:3:11: error: the condition of a conditional expression must be a scalar LOGICAL
