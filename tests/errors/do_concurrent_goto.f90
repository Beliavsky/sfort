program p
integer :: i, a(3)
do concurrent (i = 1:3)
  if (i == 2) goto 10
  a(i) = i
end do
10 continue
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_goto.f90:4:15: error: GO TO cannot branch out of a DO CONCURRENT construct (to label 10)
