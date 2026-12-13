! A module that names intrinsic procedures in INTRINSIC and PUBLIC statements
! (as M_overload does): a program can USE them, ONLY: as well.
module mo
  implicit none
  intrinsic :: abs, achar
  public :: abs, achar
end module
program module_public_intrinsic
  use mo, only: abs
  implicit none
  print *, abs(-3), achar(65)
end program
