program p
print *, norm2([3.0d0, 4.0d0])
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_norm2.f90:2:10: error: the intrinsic function "norm2" is not supported yet
