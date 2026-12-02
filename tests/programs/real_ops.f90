program real_ops
  implicit none
  real :: x, y, w
  double precision :: u, v
  integer :: n
  x = 2.5
  y = -1.25
  u = 2.5d0
  v = 1.0d0 / 7.0d0
  n = 3
  ! A variable, not 1.0: gfortran evaluates cosh(1.0) at compile time,
  ! correctly rounded, and glibc's coshf differs from that in the last place.
  w = 1.0
  print *, x + y, x - y, x * y, x / y, x ** 2, x ** n, x ** 0.5
  print *, u + v, u * v, u / v, u ** n, u ** (-2), 2.0d0 ** 0.5d0
  print *, x + u, n + x, n * u, n / 2, n / 2.0, n / 2.0d0
  print *, int(x), int(y), nint(x), nint(y), nint(-2.5), floor(y), ceiling(y)
  print *, aint(2.7), anint(2.5), aint(-2.7d0), anint(-2.5d0)
  print *, real(n), dble(n), real(v), real(u, kind=8), int(1.0d10, kind=8)
  print *, sqrt(2.0), sqrt(2.0d0), exp(1.0), exp(1.0d0), log(10.0), log(10.0d0)
  print *, log10(2.0d0), sin(1.0d0), cos(1.0d0), tan(1.0d0)
  print *, asin(0.5d0), acos(0.5d0), atan(1.0d0), atan2(1.0d0, -1.0d0), atan(1.0d0, 2.0d0)
  print *, sinh(w), cosh(w), tanh(w), abs(-3.5d0), sign(2.0, -0.0)
  print *, mod(7.5, 2.0), modulo(-7.5, 2.0), mod(-7.5d0, 2.0d0), modulo(7.5d0, -2.0d0)
  print *, min(1.5, -2.5, 0.5), max(1.5d0, -2.5d0, 0.5d0)
end program real_ops
