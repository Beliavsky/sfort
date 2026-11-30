program unsupported_contains
  implicit none
  print *, 1
contains
end program unsupported_contains
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_contains.f90:4:1: error: internal procedures (CONTAINS in a program) are not supported yet; put functions in a module
