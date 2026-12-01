program p
    implicit none
    real, pointer :: s => null()
    s = 1.0
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: ptr_null_scalar.f90:4:5: error: pointer "s" is not associated
