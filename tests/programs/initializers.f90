program initializers
  implicit none
  integer :: n = 5, m
  real :: x = 2.5, y
  double precision :: z = 1.0d0 / 3
  logical :: done = .false.
  integer(8) :: big = 2_8 ** 40
  m = n * 2
  y = x * 2
  print *, n, m, x, y, z, done, big
end program initializers
