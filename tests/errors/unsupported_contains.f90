program unsupported_contains
  implicit none
  print *, 1
contains
end program unsupported_contains
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_contains.f90:4:1: error: CONTAINS statements are not supported yet
