program p
implicit none
real :: pos
pos = 0
call split('abc', ',', pos)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: split_pos_not_integer.f90:5:24: error: the POS argument of SPLIT must be an INTEGER scalar
