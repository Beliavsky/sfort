! A module that declares an external function no unit calls (Fujitsu 0064):
! the declaration is harmless, as in a procedure that never refers to it.
module module_external_unused_m
  implicit none
  integer, external :: v
  integer :: x = 4
end module module_external_unused_m

program module_external_unused
  use module_external_unused_m, only: x
  implicit none
  print *, x
end program module_external_unused
