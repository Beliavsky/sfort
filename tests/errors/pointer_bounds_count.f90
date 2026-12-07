program p
real, target :: a(4) = 1
real, pointer :: q(:, :)
q(1:4) => a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pointer_bounds_count.f90:4:1: error: pointer "q" has rank 2, but 1 bounds are given
