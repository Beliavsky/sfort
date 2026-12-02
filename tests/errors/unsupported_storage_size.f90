program p
print *, storage_size(1), storage_size(1d0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_storage_size.f90:2:10: error: the intrinsic function "storage_size" is not supported yet
