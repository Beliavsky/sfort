program fibonacci
  implicit none
  integer(8) :: a, b, t
  integer :: i
  a = 0
  b = 1
  do i = 1, 91
     t = a + b
     a = b
     b = t
     if (i <= 5 .or. mod(i, 10) == 0 .or. i > 88) print *, i, a
  end do
end program fibonacci
