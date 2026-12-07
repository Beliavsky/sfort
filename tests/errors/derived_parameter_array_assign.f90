program p
type :: kv
  integer :: val
end type
type(kv), parameter :: d(2) = [kv(1), kv(2)]
d(1)%val = 5
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: derived_parameter_array_assign.f90:6:6: error: cannot assign to PARAMETER "d"
