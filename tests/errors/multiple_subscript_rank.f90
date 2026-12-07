program p
implicit none
integer :: a(2,2), m(2,2)
a = 1
m = 1
print *, a(@m)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: multiple_subscript_rank.f90:6:13: error: a multiple subscript must be an INTEGER array of rank 1
