program p
    print *, norm2([3, 4])
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: norm2_integer.f90:2:14: error: the argument of NORM2 must be REAL, not INTEGER(4)
