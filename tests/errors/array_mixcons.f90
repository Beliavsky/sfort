program p
    implicit none
    print *, [1, 2.0]
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: array_mixcons.f90:3:18: error: the items of an array constructor must have the same type and kind, not INTEGER(4) and REAL(4); give a type, as in [real(8) :: ...]
