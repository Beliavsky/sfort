program p
real, allocatable :: a(:), b(:)
allocate (b(3))
allocate (a, mold=b)
end program p
! SFORT-OPTIONS: -std=f2003
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_mold.f90:4:1: error: MOLD= in ALLOCATE is Fortran 2008, not allowed with -std=f2003
