program p
    implicit none
    print *, merge(1, 2.0, .true.)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: arrayf_merge_types.f90:3:14: error: the TSOURCE and FSOURCE arguments of MERGE must have the same type and kind, not INTEGER(4) and REAL(4)
