program p
    implicit none
    real, target :: a(3, 3)
    real, pointer :: q(:)
    q => a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ptr_rank_mismatch.f90:5:10: error: pointer "q" and its target differ in rank
