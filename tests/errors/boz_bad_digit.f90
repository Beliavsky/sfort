program p
print *, int(b'102')
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: boz_bad_digit.f90:2:14: error: "2" is not a valid digit in a BOZ literal constant
