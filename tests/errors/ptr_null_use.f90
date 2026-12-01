program p
    implicit none
    real, pointer :: q(:) => null()
    print *, q(1)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: ptr_null_use.f90:4:14: error: pointer "q" is not associated
