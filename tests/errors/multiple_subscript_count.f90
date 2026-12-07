program p
implicit none
integer :: a(2,3)
a = 1
print *, a(@[1, 2, 3])
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: multiple_subscript_count.f90:5:12: error: the multiple subscript gives 3 subscripts where "a" needs 2
