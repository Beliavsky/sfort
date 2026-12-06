program p
integer :: i
do concurrent (i = 1:3)
  if (i == 2) stop 3
end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_stop.f90:4:15: error: STOP is not allowed in a DO CONCURRENT construct; ERROR STOP is
