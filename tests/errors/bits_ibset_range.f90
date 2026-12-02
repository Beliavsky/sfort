program p
    implicit none
    integer(8) :: i = 1
    integer :: pos = 64
    print *, ibset(i, pos)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: bits_ibset_range.f90:5:14: error: the POS argument of IBSET is 64, outside 0 to 63
