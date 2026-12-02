program p
    implicit none
    real :: x = -2.0
    print *, iabs(x)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: specific_name_type.f90:4:19: error: the arguments of IABS must be INTEGER(4), not REAL(4)
