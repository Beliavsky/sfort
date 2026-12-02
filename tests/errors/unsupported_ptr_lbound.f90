program p
real, target :: t(6) = [1, 2, 3, 4, 5, 6]
real, pointer :: q(:)
q(0:) => t
print *, lbound(q), q(0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_ptr_lbound.f90:4:10: error: pointer assignment with bounds, as in p(1:n) => t, is not supported yet
