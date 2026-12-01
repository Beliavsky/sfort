program p
    implicit none
    integer :: v(3)
    v = 1
    print *, findloc(v, 'a')
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: arrayf_findloc_type.f90:5:22: error: the VALUE argument of FINDLOC must have the type of its ARRAY argument
