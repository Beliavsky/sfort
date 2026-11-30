program overflow4
  implicit none
  integer :: i, x
  x = 1
  do i = 1, 40
     x = x * 2
  end do
  print *, x
end program overflow4
! EXPECT-EXIT: 2
! EXPECT-STDERR: overflow4.f90:6:12: error: INTEGER overflow
