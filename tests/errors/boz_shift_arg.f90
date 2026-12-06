program p
print *, dshiftl(1, 2, z'1')
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: boz_shift_arg.f90:2:24: error: the SHIFT argument of DSHIFTL cannot be a BOZ literal constant
