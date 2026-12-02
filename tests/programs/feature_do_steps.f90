program p
integer :: i
do i = 10, 1, -3
  print *, i
end do
do i = 1, 0
  print *, 'never'
end do
end program p
