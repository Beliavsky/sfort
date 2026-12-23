! Keyword arguments N= and X= of BESSEL_JN and BESSEL_YN, in either order,
! with scalar and array arguments (Fujitsu 0047).
program bessel_keywords
  implicit none
  integer, parameter :: n(2) = [1, 2]
  real(8), parameter :: x(2) = [1.5d0, 2.5d0]
  real(8) :: r(2), s(2)
  real :: y
  y = bessel_jn(x=2.0, n=1)
  print '(f10.6)', y
  print '(f10.6)', bessel_yn(n=2, x=1.0)
  r = bessel_jn(n=n, x=x)
  s = bessel_yn(x=x, n=2)
  print '(2f10.6)', r, s
  print '(3f10.6)', bessel_jn(0, 2, 1.5)
end program bessel_keywords
