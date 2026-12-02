program p
real, target :: a(4)
print *, is_contiguous(a), is_contiguous(a(::2))
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_is_contiguous.f90:3:10: error: the intrinsic function "is_contiguous" is not supported yet
