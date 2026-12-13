module mo
  implicit none
  intrinsic :: abs
  public :: abs
end module
program module_intrinsic_not_public
  use mo, only: achar
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: module_intrinsic_not_public.f90:7:17: error: module "mo" has no entity named "achar"
