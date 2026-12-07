program p
real, target :: a(4) = 1
real, pointer :: q(:, :)
q(1:2, 1:3) => a
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: pointer_bounds_too_many.f90:4:1: error: the bounds of pointer "q" give 6 elements, more than the 4 of its target
