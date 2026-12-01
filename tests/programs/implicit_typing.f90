program implicit_typing
  n = 5
  x = 2.5
  do i = 1, n
     x = x * 2
  end do
  print *, n, x, kind(n), kind(x)
end program implicit_typing
! SFORT-OPTIONS: --implicit-typing
