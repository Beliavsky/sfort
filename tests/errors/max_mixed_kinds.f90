program max_mixed_kinds
  implicit none
  print *, max(1.5, 2)
end program max_mixed_kinds
! EXPECT-EXIT: 1
! EXPECT-STDERR: max_mixed_kinds.f90:3:12: error: the arguments of MAX must have the same type and kind
