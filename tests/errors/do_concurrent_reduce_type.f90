program p
integer :: i
logical :: l
do concurrent (i = 1:3) reduce(+: l)
end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_reduce_type.f90:4:35: error: the REDUCE variable "l" must be numeric for its operation, not LOGICAL(4)
