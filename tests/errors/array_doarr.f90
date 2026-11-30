program p
    implicit none
    integer :: v(3)
    do v = 1, 3
    end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: array_doarr.f90:4:8: error: the DO variable must be a scalar, not the array "v"
