! A REAL power with an INTEGER exponent of constants is folded as gfortran
! folds it, correctly rounded (10.0**37 is 9.99999993E+36, where multiplying
! in REAL(4) gives 1.00000006E+37, as gfortran does at run time).
program real_power_fold
  implicit none
  integer :: n = 37
  real :: x = 10.0
  real(8) :: y = 10.0d0
  print *, 10.0**37, 10.0**range(1.0), 10.0d0**307, 10.0d0**range(1d0), 1.1**10, 3.0d0**(-5)
  print *, 0.1**3, 0.1d0**5, 2.0**(-149), 2.0**(-160), 0.5d0**1080, 2.0d0**1023, 10.0**38, 7.0d0**20
  print *, x**n, y**307, x**(-n)
end program
