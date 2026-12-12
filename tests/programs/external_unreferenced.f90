! An EXTERNAL declaration of a function the unit never refers to (and the
! program does not define) is harmless, as M_calculator's "real, external
! :: c"; a reference to it is an error (ext_external_missing).
program external_unreferenced
  implicit none
  real, external :: c
  integer :: n
  n = 3
  print *, 'n =', n
end program
