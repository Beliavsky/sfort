program p
    implicit none
    complex(kind=10) :: z
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: complex_kind_bad.f90:3:5: error: COMPLEX kind 10 (extended precision) is not supported; sfort has COMPLEX kinds 4, 8 and 16
