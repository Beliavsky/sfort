! The F2008 arrays of kinds of ISO_FORTRAN_ENV (gfortran values; M_overload
! imports INTEGER_KINDS).
program iso_fortran_env_kinds
  use, intrinsic :: iso_fortran_env, only: integer_kinds, real_kinds, logical_kinds, character_kinds, int8
  implicit none
  integer, parameter :: k2 = integer_kinds(2)
  integer(k2) :: i
  print *, integer_kinds
  print *, real_kinds
  print *, logical_kinds
  print *, character_kinds
  print *, size(integer_kinds), any(integer_kinds == int8)
  i = 7
  print *, kind(i), i
end program
