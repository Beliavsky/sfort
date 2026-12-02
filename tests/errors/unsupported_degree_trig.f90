program p
print *, sind(30.0d0), acosd(0.5d0), atan2d(1.0d0, 1.0d0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_degree_trig.f90:2:10: error: the intrinsic function "sind" is not supported yet
