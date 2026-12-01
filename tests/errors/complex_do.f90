program p
    implicit none
    complex :: z
    do z = 1, 2
    end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: complex_do.f90:4:8: error: the DO variable must be INTEGER, not COMPLEX(4)
