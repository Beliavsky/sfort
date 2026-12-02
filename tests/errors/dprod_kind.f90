program p
    implicit none
    real(8) :: x = 2.0d0
    print *, dprod(x, x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: dprod_kind.f90:4:14: error: the arguments of DPROD must be default REAL
