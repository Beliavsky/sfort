program do_step_zero
  implicit none
  integer :: i, s
  s = 0
  do i = 1, 3, s
  end do
end program do_step_zero
! EXPECT-EXIT: 2
! EXPECT-STDERR: do_step_zero.f90:5:3: error: DO loop step is zero
