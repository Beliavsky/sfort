program p
real :: x
x = 1
print *, is_contiguous(x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: is_contiguous_scalar.f90:4:24: error: the argument of IS_CONTIGUOUS must be an array
