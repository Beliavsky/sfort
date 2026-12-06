program p
integer :: i, a(3)
do concurrent (i = 1:3)
  if (i == 2) exit
  a(i) = i
end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_exit.f90:4:15: error: EXIT cannot leave a DO CONCURRENT construct
