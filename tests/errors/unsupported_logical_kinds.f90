program p
logical(1) :: a = .true.
logical(8) :: b = .false.
print *, a, b
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_logical_kinds.f90:2:1: error: LOGICAL kind 1 is not supported (use 4)
