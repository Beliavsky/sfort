program hello_arith
  implicit none
  integer :: i, total
  integer(8) :: big
  double precision :: x
  real :: r
  logical :: flag
  total = 0
  do i = 1, 10
     total = total + i*i
  end do
  print *, "sum of squares =", total
  big = huge(1)
  big = big * 4
  print *, big, -7/2, mod(-7, 2), modulo(-7, 2), 2**10
  x = 1.0d0 / 3.0d0
  r = 1.0 / 3.0
  print *, x, r, sqrt(2.0d0), exp(1.0)
  flag = x > 0.3d0 .and. r < 0.4
  print *, flag, .not. flag, 'a', 'b', 1
  print *
  print *, 0.0, -0.0, 0.1, 1.0e9, 1.0d-5, 1.0d16, 1.0d17, 123456.789
end program hello_arith
