program p
integer(1) :: a = 5
integer(2) :: b = 300
print *, a, b, huge(a), huge(b)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_int_kinds12.f90:2:1: error: INTEGER kind 1 is not supported; sfort has INTEGER kinds 4 and 8
