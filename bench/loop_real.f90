! 10,000,000 iterations of a REAL(8) recurrence.
program loop_real
  implicit none
  integer :: i
  double precision :: x, s
  x = 0.5d0
  s = 0
  do i = 1, 10000000
     x = 3.9d0 * x * (1.0d0 - x)
     s = s + x
  end do
  print *, s
end program loop_real
