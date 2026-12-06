program p
integer :: i, a(3)
do concurrent (i = 1:3)
  i = 2
end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_index_assigned.f90:4:3: error: cannot assign to DO variable "i" inside its loop
