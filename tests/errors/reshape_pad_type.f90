program p
print *, reshape([1, 2], [2, 2], pad=[1.0])
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: reshape_pad_type.f90:2:38: error: the PAD argument of RESHAPE must have the type and kind of SOURCE
