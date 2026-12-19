! Modules are written PRIVATE by default with PUBLIC for what other units
! need: a translated module, everything it declares or imports by USE ONLY
! (WP, which the procedures get from it); a COMMON module and the module
! of procedures, the names other units' USE ONLY statements take.
module backend_private_shapes
  use iso_fortran_env, only: wp => real64
  implicit none
  real(wp), parameter :: pi = 3.14159265358979_wp
  integer :: ncalls = 0
  type circle
    real(wp) :: r
  end type circle
  interface area
    module procedure area_c
  end interface area
contains
  real(wp) function area_c(c)
    type(circle), intent(in) :: c
    ncalls = ncalls + 1
    area_c = pi*c%r**2
  end function area_c
end module backend_private_shapes
program main
  use backend_private_shapes
  implicit none
  type(circle) :: c
  real(wp) :: x
  c%r = 2
  x = area(c)
  print *, x, ncalls
  call helper(x)
end program main
subroutine helper(x)
  use backend_private_shapes, only: wp
  implicit none
  real(wp) :: x
  common /blk/ a, b
  real(wp) :: a, b
  a = x
  b = 2*x
  call show()
end subroutine helper
subroutine show()
  use backend_private_shapes, only: wp
  implicit none
  real(wp) :: a, b
  common /blk/ a, b
  print *, a + b
end subroutine show
! EMIT-CONTAINS: public :: wp, pi, ncalls, circle, area, area_c
! EMIT-CONTAINS: public :: a, b
! EMIT-CONTAINS: public :: helper
