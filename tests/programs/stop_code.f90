program stop_code
  implicit none
  integer :: i
  i = 3
  print *, 'stopping'
  if (i > 2) stop 3
  print *, 'not reached'
end program stop_code
