program p
real, target :: t(6) = [1, 2, 3, 4, 5, 6]
real, pointer :: q(:,:)
q(1:2, 1:3) => t
print *, q(2, 3)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_ptr_remap.f90:4:16: error: pointer assignment with bounds, as in p(1:n) => t, is not supported yet
