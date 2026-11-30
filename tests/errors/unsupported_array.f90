program unsupported_array
  implicit none
  integer :: a(10)
end program unsupported_array
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_array.f90:3:15: error: arrays are not supported yet
