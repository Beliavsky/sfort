! Degree trigonometric functions of REAL(16) values at run time: gfortran's
! library values (exact at multiples of 30 degrees).
program real_kind16_degrees
  implicit none
  real(16) :: x(6) = [30.0_16, 45.0_16, 60.0_16, 150.0_16, 1.0_16, 0.25_16]
  real(16) :: y
  integer :: i
  do i = 1, 6
    y = x(i)
    print *, sind(y), cosd(y), tand(y), asind(sind(y)), atan2d(y, 1.0_16)
  end do
end program
