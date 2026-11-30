program inquiry
  implicit none
  integer :: i
  integer(8) :: j
  real :: x
  double precision :: y
  print *, huge(i), huge(j), huge(x), huge(y)
  print *, tiny(x), tiny(y), epsilon(x), epsilon(y)
  print *, digits(i), digits(j), digits(x), digits(y)
  print *, precision(x), precision(y), range(i), range(j), range(x), range(y)
  print *, kind(i), kind(j), kind(x), kind(y), kind(.true.), bit_size(i), bit_size(j), radix(x)
end program inquiry
