! EQUIVALENCE of objects of different types (reading the storage of one as
! the other) is not supported: sfort keeps values typed.
! EXPECT-EXIT: 1
! EXPECT-STDERR: equivalence_types.f90:9:14: error: EQUIVALENCE of "big" (REAL(8)) with "bigi" (INTEGER(4)), objects of different types, is not supported: sfort keeps values typed
program equivalence_types
implicit none
real(kind=8) :: big
integer :: bigi(4)
equivalence (big, bigi(1))
big = 1
print *, bigi
end program equivalence_types
