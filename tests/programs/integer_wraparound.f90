! With -fwrapv, INTEGER overflow wraps around (two's complement), as in
! gfortran -fwrapv, which hashing and random number generators such as
! Numerical Recipes' psdes and ran rely on.
program integer_wraparound
  implicit none
  integer :: i, h, k
  integer(8) :: b, c
  h = 0
  do i = 1, 10
    h = 1664525*h + 1013904223
  end do
  print *, h
  k = huge(k)
  k = k + 1
  print *, k, -k, k - 1
  k = ishft(1, 30)
  i = 31
  print *, k*4, k*3, 2**i, 3**(i - 10)
  b = huge(b)
  c = b + 2
  print *, c, b*3, sum([b, b])
end program
! SFORT-OPTIONS: -fwrapv
