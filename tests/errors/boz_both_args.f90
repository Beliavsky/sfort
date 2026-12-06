program p
print *, iand(z'ff', z'f')
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: boz_both_args.f90:2:22: error: the I and J arguments of IAND cannot both be BOZ literal constants
