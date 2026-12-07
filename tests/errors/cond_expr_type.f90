program p
implicit none
print *, (1 > 0 ? 1 : 2.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: cond_expr_type.f90:3:23: error: the alternatives of a conditional expression must have the same type and kind, not INTEGER(4) and REAL(4)
