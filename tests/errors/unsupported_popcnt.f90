program p
print *, popcnt(7), poppar(7), leadz(1), trailz(8), bit_size(1), dshiftl(1, 2, 3)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_popcnt.f90:2:10: error: the intrinsic function "popcnt" is not supported yet
