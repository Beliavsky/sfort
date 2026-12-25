! Uses geometry_lib through its gfortran module file (-I . and the object
! file geometry_lib.o): named constants, a derived type, generics, an
! explicit-shape result, an elemental function, OPTIONAL and INTENT(INOUT)
! arguments.
program main
use geometry_lib, only: dp, pi, pt, norm, scaled, area, axpy, count_positive
implicit none
real(dp) :: v(3) = [1.0_dp, 2.0_dp, 2.0_dp], y(3) = 1
real(dp) :: m(2, 2) = reshape([1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp], [2, 2])
type(pt) :: p
print *, dp, pi
print *, norm(v), norm(m)
print *, scaled(v), scaled(v, 2.0_dp)
print *, area([1.0_dp, 2.0_dp])
call axpy(3.0_dp, v, y)
print *, y
print *, count_positive(4, [1, -2, 3, 0])
p%y = 2
print *, p%x, p%y
end program main
