program p
integer, volatile :: i
i = 1
print *, i
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_volatile.f90:2:19: error: the VOLATILE attribute is not supported yet
