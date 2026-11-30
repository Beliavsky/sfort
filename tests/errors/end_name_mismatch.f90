program end_name_mismatch
  implicit none
end program other_name
! EXPECT-EXIT: 1
! EXPECT-STDERR: end_name_mismatch.f90:3:13: error: END PROGRAM name "other_name" does not match "end_name_mismatch"
