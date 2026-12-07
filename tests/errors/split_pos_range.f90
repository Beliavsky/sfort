program p
implicit none
integer :: pos
pos = 9
call split('abc', ',', pos)
print *, pos
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: split_pos_range.f90:5:24: error: the POS argument of SPLIT, 9, is not from 0 to 3
