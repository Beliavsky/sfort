program p
    implicit none
    integer :: i = 255, pos = 30, len = 4
    print *, ibits(i, pos, len)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: bits_ibits_range.f90:4:14: error: the POS and LEN arguments of IBITS are 30 and 4; they must be at least 0, with their sum at most 32
