program p
    implicit none
    real, target :: a(10) = 0
    real, pointer :: q(:)
    q => a(1:10:2)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: ptr_strided.f90:5:10: error: a pointer to a section that is not contiguous (with strides) is not supported yet
