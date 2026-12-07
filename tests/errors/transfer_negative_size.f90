program p
implicit none
integer :: n
n = -1
print *, transfer(1.0, [0], n)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: transfer_negative_size.f90:5:10: error: the SIZE argument of TRANSFER is negative
