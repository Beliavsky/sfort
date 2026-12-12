program p
integer(16) :: a = 2
print *, a**100
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_int_kind16.f90:2:1: error: INTEGER kind 16 is not supported; sfort has INTEGER kinds 1, 2, 4 and 8
