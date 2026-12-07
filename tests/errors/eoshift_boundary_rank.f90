program p
integer :: m(2, 2) = 1
print *, eoshift(m, 1, boundary=m)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: eoshift_boundary_rank.f90:3:33: error: the BOUNDARY argument of EOSHIFT must be a scalar or have rank 1
