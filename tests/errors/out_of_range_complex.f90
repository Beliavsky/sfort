program p
print *, out_of_range((1.0, 2.0), 1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: out_of_range_complex.f90:2:10: error: the X argument of OUT_OF_RANGE must be INTEGER or REAL
