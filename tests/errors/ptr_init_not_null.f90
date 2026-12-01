program p
    implicit none
    real, target :: x
    real, pointer :: s => x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ptr_init_not_null.f90:4:28: error: initializing a pointer with a target is not supported yet; use => null()
