program unsupported_kind
  implicit none
  integer(2) :: small
end program unsupported_kind
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_kind.f90:3:3: error: INTEGER kind 2 is not supported; sfort has INTEGER kinds 4 and 8
