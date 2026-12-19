! Without --rename-intrinsic-names, a variable with the name of an
! intrinsic function keeps it (--verbose lists it).
program backend_intrinsic_names_kept
  implicit none
  real :: sum
  sum = 1.5
  print *, sum
end program backend_intrinsic_names_kept
! EMIT-CONTAINS: real :: sum
! EMIT-LACKS: sum_
