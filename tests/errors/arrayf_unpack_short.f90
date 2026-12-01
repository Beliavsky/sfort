program p
    implicit none
    logical :: m(3)
    m = .true.
    print *, unpack([1, 2], m, 0)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: arrayf_unpack_short.f90:5:14: error: index 3 is outside the bounds 1:2 of array "(temporary)"
