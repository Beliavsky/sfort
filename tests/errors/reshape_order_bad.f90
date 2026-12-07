program p
print *, reshape([1, 2, 3, 4], [2, 2], order=[1, 1])
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: reshape_order_bad.f90:2:10: error: the ORDER argument of RESHAPE is not a permutation of 1 to 2
