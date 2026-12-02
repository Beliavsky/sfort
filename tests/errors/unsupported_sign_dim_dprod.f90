program p
print *, sign(3, -1), dim(5, 2), dim(2.0, 5.0), dprod(2.0, 3.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_sign_dim_dprod.f90:2:23: error: DIM is not supported yet
