program p
    implicit none
    integer :: v(3)
    v = 1
    print *, cshift(v, [1, 2, 3])
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: arrayf_cshift_array_shift.f90:5:14: error: an array SHIFT for CSHIFT is not supported yet
