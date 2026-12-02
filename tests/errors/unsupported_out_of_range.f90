program p
integer :: i
print *, out_of_range(1.0e20, i)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_out_of_range.f90:3:10: error: the intrinsic function "out_of_range" is not supported yet
