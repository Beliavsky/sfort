! The backend writes the kind of DOUBLE PRECISION as dp, a named constant
! KIND(1.0D0) of the module sfort_kinds it adds: DOUBLE PRECISION, REAL*8 and
! REAL(8) as REAL(KIND=dp), DOUBLE COMPLEX and COMPLEX*16 as COMPLEX(KIND=dp),
! DBLE(x) as REAL(x, KIND=dp), DCMPLX(x, y) as CMPLX(x, y, KIND=dp). A module
! is PRIVATE by default, so the dp it uses is not passed on; a unit with an entity dp of its own gets it
! as sfort_dp.
module backend_double_kinds_m
  implicit none
  real*8, parameter :: pi = 3.141592653589793d0
  real(8) :: table(3) = [1d0, 2d0, 3d0]
  complex*16 :: z0 = (1d0, 2d0)
end module backend_double_kinds_m

program backend_double_kinds
  use backend_double_kinds_m
  implicit none
  double precision :: x, y
  double complex :: z
  real(kind=8) :: w
  integer :: n
  integer :: dp
  dp = 7
  n = 3
  x = dble(n)/2
  y = sqrt(x) + dble(z0)
  z = dcmplx(x, y)
  w = area(x)
  print *, x, y, z, w, pi, sum(table), dp
  call more(x)
contains
  real*8 function area(r)
    double precision, intent(in) :: r
    area = pi*r*r
  end function area
end program backend_double_kinds

subroutine more(x)
  implicit none
  double precision, intent(in) :: x
  double precision :: y
  y = dble(2)*x
  print *, y
end subroutine more
! EMIT-CONTAINS: integer, parameter, public :: dp = kind(1.0d0)
! EMIT-CONTAINS: real(kind=dp), parameter :: pi = 3.141592653589793_dp
! EMIT-CONTAINS: complex(kind=dp) :: z0 = (1.0_dp, 2.0_dp)
! EMIT-CONTAINS: public :: pi, table, z0
! EMIT-CONTAINS: use sfort_kinds, only: sfort_dp => dp
! EMIT-CONTAINS: real(kind=sfort_dp) :: x, y
! EMIT-CONTAINS: x = real(n, kind=sfort_dp) / 2
! EMIT-CONTAINS: z = cmplx(x, y, kind=sfort_dp)
! EMIT-CONTAINS: real(kind=sfort_dp) :: area_res
! EMIT-CONTAINS: y = real(2, kind=dp) * x
! EMIT-LACKS: double precision
! EMIT-LACKS: real*8
! EMIT-LACKS: real(8)
