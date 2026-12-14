! The F2008 arrays of kinds of ISO_FORTRAN_ENV (M_overload imports
! INTEGER_KINDS): sfort's kinds, not gfortran's, which has REAL kinds 10 and
! 16 and INTEGER and LOGICAL 16, so the output is in iso_fortran_env_kinds.out.
! BACKEND-SKIP: the compiled program has gfortran's kinds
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
