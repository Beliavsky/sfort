program p
integer :: i
i = transfer(1.0, i)
print *, i
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_transfer.f90:3:5: error: the intrinsic function "transfer" is not supported yet
