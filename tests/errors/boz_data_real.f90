program p
real :: r
data r /z'3f800000'/
print *, r
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: boz_data_real.f90:3:9: error: a BOZ literal constant in DATA can only give a value to an INTEGER variable, not the REAL(4) "r"
