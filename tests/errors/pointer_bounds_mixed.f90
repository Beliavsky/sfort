program p
real, target :: a(4) = 1
real, pointer :: q(:, :)
q(1:2, 0:) => a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pointer_bounds_mixed.f90:4:1: error: the bounds of a pointer are all lo: or all lo:hi
