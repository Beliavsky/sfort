program kind_mixing
  implicit none
  integer :: i4
  integer(8) :: i8
  real :: r4
  double precision :: r8
  i4 = 7
  i8 = 9000000000_8
  r4 = 1.5
  r8 = 2.25d0
  print *, i4 + i8, kind(i4 + i8)
  print *, i8 + r4, kind(i8 + r4)
  print *, r4 + r8, kind(r4 + r8)
  print *, i4 * r8, i4 / 2 * r4, r4 ** i8
  i4 = r8 * 3
  r4 = r8 / 7
  i8 = i4 * 1000000000_8
  print *, i4, r4, i8
end program kind_mixing
