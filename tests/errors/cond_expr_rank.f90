program p
implicit none
print *, (.true. ? [1, 2] : 3)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: cond_expr_rank.f90:3:29: error: the alternatives of a conditional expression must have the same rank
