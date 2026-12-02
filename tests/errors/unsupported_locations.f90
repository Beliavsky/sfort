program p
integer :: m(2, 2) = reshape([1, 4, 3, 2], [2, 2])
print *, maxloc(m), minloc(m), maxloc(m, dim=1), findloc([1, 2, 3], 2), findloc(m, 3, dim=1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_locations.f90:3:32: error: DIM= for MAXLOC is only supported for rank-1 arrays
