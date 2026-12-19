! Specific names of intrinsics (obsolescent) written as their generics:
! FLOAT(i) as REAL(i), DSQRT as SQRT, AMAX0(i, j) as REAL(MAX(i, j)),
! MAX1(x, y) as INT(MAX(x, y)). Not in a unit with an entity of the
! generic's name (CLASH has a variable MAX).
program backend_generic_names
  implicit none
  integer :: i = 3
  integer(8) :: i8 = 4
  real :: x
  double precision :: d
  x = float(i) + sngl(1d0) + amax1(1.0, 2.0) + real(ifix(2.5)) + amax0(i, 7) + max1(2.5, 1.5)
  d = dsqrt(2d0) + dabs(-1d0) + dble(float(i)) + dmax1(1d0, 2d0) + dint(2.7d0) + idnint(2.5d0)
  print *, x, d, alog(2.0), iabs(-i), min0(i, 2), cabs((3.0, 4.0)), dsign(2d0, -1d0), idint(-2.7d0)
  print *, iabs(int(i8))
contains
  real function clash(a)
    real, intent(in) :: a
    integer :: max
    max = 3
    clash = amax1(a, 1.0) + max
  end function clash
end program backend_generic_names
! EMIT-CONTAINS: x = real(i) + real(1.0_dp) + max(1.0, 2.0) + real(int(2.5)) + real(max(i, 7)) + int(max(2.5, 1.5))
! EMIT-CONTAINS: d = sqrt(2.0_dp) + abs(-1.0_dp)
! EMIT-CONTAINS: aint(2.7_dp) + nint(2.5_dp)
! EMIT-CONTAINS: abs((3.0, 4.0)), sign(2.0_dp, -1.0_dp), int(-2.7_dp)
! EMIT-LACKS: float(
! EMIT-CONTAINS: clash_res = amax1(a, 1.0) + max
! EMIT-LACKS: dsqrt(
