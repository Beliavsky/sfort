program p
print *, erfc_scaled(1.0d0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_erfc_scaled.f90:2:10: error: the intrinsic function "erfc_scaled" is not supported yet
