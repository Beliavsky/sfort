program p
logical(1) :: b
b = 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: logical_kind_assign_integer.f90:3:1: error: cannot assign a INTEGER(4) value to LOGICAL(1) "b"
