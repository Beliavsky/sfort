program p
implicit real (h-a)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: implicit_range_order.f90:2:19: error: the letters of a range must be in order, as in (A-H)
