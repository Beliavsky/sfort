program p
    implicit none
    integer, target :: k(3)
    real, pointer :: q(:)
    q => k
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ptr_type_mismatch.f90:5:10: error: pointer "q" is REAL(4), but its target is INTEGER(4)
