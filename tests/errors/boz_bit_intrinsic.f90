program p
print *, iand(z'ff', 15)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: boz_bit_intrinsic.f90:2:15: error: a BOZ literal constant can only be a DATA value or an argument of INT, REAL, DBLE or CMPLX
