program p
    implicit none
    real, pointer :: q(:) => null()
    deallocate (q)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: ptr_dealloc_null.f90:4:17: error: pointer "q" is not associated
