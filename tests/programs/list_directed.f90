program list_directed
  implicit none
  real :: z4, a
  double precision :: z8
  integer :: i
  z4 = 0.0
  z8 = 0.0d0
  print *, 1, -2, huge(1), -huge(1) - 1
  print *, 1_8, -huge(1_8) - 1_8
  print *, 'a', 'b', 1, 'c', 2.5, 'd', .true., 'e'
  print *, .true., .false., 3
  print *
  print *, 0.0, -0.0, 1.0, 0.1, 0.099999999, 9.99999999, 99999999.0, 999999999.0, 1.0e9, 1.0e-5
  print *, 0d0, 1d0, 0.1d0, 1d-5, 1d-100, 1d100, 123456789012345678d0, 1d16, 1d17, 0.09999999999999999d0
  print *, 1.0 / z4, -1.0 / z4, z4 / z4
  print *, 1.0d0 / z8, -1.0d0 / z8, sqrt(-1.0d0 + z8)
  print *, huge(1.0), tiny(1.0), huge(1d0), tiny(1d0), epsilon(1.0), epsilon(1d0)
  a = 1.0
  do i = 1, 12
     print *, i, a, -a
     a = a * 10.0
  end do
  print *, 'it''s', "say ""hi""", 'x'
  print *, 'end'
end program list_directed
