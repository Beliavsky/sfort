program p
implicit none
real :: x
classof(x), allocatable :: y
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: classof_intrinsic.f90:4:1: error: CLASSOF needs an object of derived type, and "x" is not
