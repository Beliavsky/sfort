program integer_ops
  implicit none
  integer :: a, b
  integer(8) :: c, d
  a = 17
  b = -5
  print *, a + b, a - b, a * b, a / b, -a / b
  print *, mod(a, b), mod(-a, b), modulo(a, b), modulo(-a, b)
  print *, 2**0, 2**1, 2**30, (-2)**3, (-1)**7, 1**(-3), (-1)**(-3), 2**(-1), 0**0
  print *, abs(b), sign(a, b), sign(b, a), min(a, b, 3), max(a, b, 3)
  c = 3000000000_8
  d = c * 3_8
  print *, c, d, d / 7_8, mod(d, 7_8), -huge(c), huge(c)
  print *, a + c, kind(a + c), b * c
  print *, 10 / 3 * 3, 10 * 3 / 3, 2 ** 3 ** 2, -2 ** 2
end program integer_ops
