program p
print *, ishftc(1, -1, 4)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_ishftc.f90:2:10: error: the intrinsic function "ishftc" is not supported yet
