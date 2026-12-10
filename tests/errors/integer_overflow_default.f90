program p
  implicit none
  integer :: h, i
  h = 1
  do i = 1, 10
    h = 1664525*h + 1013904223
  end do
  print *, h
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: integer_overflow_default.f90:6:16: error: INTEGER overflow
