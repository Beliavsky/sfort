program series
  implicit none
  integer :: k
  double precision :: s, term, h, x, integral
  real :: s4
  s = 0
  s4 = 0
  do k = 0, 100000
     term = (-1.0d0)**k / (2*k + 1)
     s = s + term
     s4 = s4 + real(term)
  end do
  print *, 'Leibniz pi', 4*s, 4*s4
  h = 1.0d0 / 1000
  integral = 0
  do k = 0, 1000
     x = k * h
     if (k == 0 .or. k == 1000) then
        integral = integral + 0.5d0 * exp(-x*x)
     else
        integral = integral + exp(-x*x)
     end if
  end do
  print *, 'trapezoid', integral * h
end program series
