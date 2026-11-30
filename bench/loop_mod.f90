! 2,000,000 iterations of an integer loop body (the ffort evaluation benchmark).
program loop_mod
  implicit none
  integer :: i, j
  integer(8) :: s
  s = 0
  do i = 1, 2000
     do j = 1, 1000
        s = s + mod(i*j, 7)
     end do
  end do
  print *, s
end program loop_mod
