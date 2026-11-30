program do_variable_assigned
  implicit none
  integer :: i
  do i = 1, 3
     i = 5
  end do
end program do_variable_assigned
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_variable_assigned.f90:5:6: error: cannot assign to DO variable "i" inside its loop
