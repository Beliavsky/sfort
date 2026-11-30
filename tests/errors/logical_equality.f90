program logical_equality
  implicit none
  logical :: p, q
  p = .true.
  q = p == .false.
end program logical_equality
! EXPECT-EXIT: 1
! EXPECT-STDERR: logical_equality.f90:5:9: error: LOGICAL values are compared with .EQV. or .NEQV., not ==
