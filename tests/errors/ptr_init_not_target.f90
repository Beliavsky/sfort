program p
    implicit none
    real :: x = 1
    real, pointer :: s => x
    print *, s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ptr_init_not_target.f90:4:27: error: "x" needs the TARGET attribute to be the target of a pointer
