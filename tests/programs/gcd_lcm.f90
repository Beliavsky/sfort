program gcd_lcm
  implicit none
  integer(8) :: a, b, x, y, r
  integer :: i
  do i = 1, 5
     a = 12_8 * i * i + 18
     b = 30_8 * i + 6
     x = a
     y = b
     do while (y /= 0)
        r = mod(x, y)
        x = y
        y = r
     end do
     print *, a, b, 'gcd', x, 'lcm', a / x * b
  end do
end program gcd_lcm
