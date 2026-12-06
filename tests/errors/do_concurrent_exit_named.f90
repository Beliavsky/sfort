program p
integer :: i, a(3)
outer: do concurrent (i = 1:3)
  if (i == 2) exit outer
end do outer
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_exit_named.f90:4:15: error: EXIT cannot leave a DO CONCURRENT construct
