! SFORT-OPTIONS: --share-constants
! --share-constants: named constants that several procedures and programs
! define alike (name, type, attributes and value) are defined once, in a
! module sfort_constants, which those units USE. Where a name has several
! definitions, the one most units have (PI here); the others stay. Not a
! constant whose value names something but intrinsics and dp (TWOPI). One
! that only procedures define (K) goes in the module made of them instead.
subroutine sc_one(x)
  implicit none
  real, intent(in) :: x
  real, parameter :: pi = 3.14159265, e = 2.7182818
  integer, parameter :: k(4) = [1, 4, 13, 40]
  print *, x*pi, e, k
end subroutine sc_one

subroutine sc_two(x)
  implicit none
  real, intent(in) :: x
  real, parameter :: pi = 3.14159265
  integer, parameter :: k(4) = [1, 4, 13, 40]
  real, parameter :: twopi = 2*pi
  print *, x*pi, k(2), twopi
end subroutine sc_two

subroutine sc_three(x)
  implicit none
  real, intent(in) :: x
  real, parameter :: pi = 3.1416
  print *, x*pi
end subroutine sc_three

program backend_share_constants
  implicit none
  real, parameter :: e = 2.7182818
  call sc_one(1.0)
  call sc_two(2.0)
  call sc_three(3.0)
  print *, e
end program backend_share_constants
! EMIT-CONTAINS: module sfort_constants
! EMIT-CONTAINS: public :: pi, e
! EMIT-CONTAINS: real, parameter :: pi = 3.14159265
! EMIT-CONTAINS: integer, parameter, private :: k(4) = [1, 4, 13, 40]
! EMIT-CONTAINS: use sfort_constants, only: pi, e
! EMIT-CONTAINS: real, parameter :: pi = 3.1416
! EMIT-CONTAINS: real, parameter :: twopi = 2*pi
