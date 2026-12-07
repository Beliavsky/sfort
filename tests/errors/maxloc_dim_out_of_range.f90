program p
integer :: m(2, 2) = 1, k = 3
print *, maxloc(m, dim=k)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: maxloc_dim_out_of_range.f90:3:17: error: DIM=3 is out of range for an array of rank 2
