program p
    implicit none
    complex(kind=16) :: z
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: complex_kind_bad.f90:3:5: error: COMPLEX kind 16 (quadruple precision) is not supported; sfort has COMPLEX kinds 4 and 8
