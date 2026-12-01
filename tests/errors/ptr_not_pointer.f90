program p
    implicit none
    real, target :: a(3)
    real :: b(3)
    b => a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ptr_not_pointer.f90:5:5: error: the left side of => must be a pointer
