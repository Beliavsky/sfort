program p
  integer, target :: i = 3
  class(*), pointer :: q
  q => i
end program
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_star_ptr_to_intrinsic.f90:4:8: error: pointers of CLASS(*) to targets of intrinsic type are not supported yet
