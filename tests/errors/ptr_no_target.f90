program p
    implicit none
    real :: x = 1
    real, pointer :: s
    s => x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ptr_no_target.f90:5:10: error: "x" needs the TARGET attribute to be the target of a pointer
