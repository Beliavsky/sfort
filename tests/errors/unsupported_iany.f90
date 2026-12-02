program p
print *, iany([1, 2, 4]), iall([7, 3]), iparity([1, 3]), parity([.true., .false.])
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_iany.f90:2:10: error: the intrinsic function "iany" is not supported yet
