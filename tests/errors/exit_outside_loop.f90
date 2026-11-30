program exit_outside_loop
  implicit none
  exit
end program exit_outside_loop
! EXPECT-EXIT: 1
! EXPECT-STDERR: exit_outside_loop.f90:3:3: error: EXIT outside a DO loop
