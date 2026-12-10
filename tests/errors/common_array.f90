program p
integer :: a, b(3)
common a, b
a = 1; b = 2
call s
end program p
subroutine s
integer :: a, b(3)
common a, b
print *, a + sum(b)
end subroutine s
! EXPECT-EXIT: 1
! EXPECT-STDERR: common_array.f90:9:11: error: arrays in COMMON blocks are not supported yet
