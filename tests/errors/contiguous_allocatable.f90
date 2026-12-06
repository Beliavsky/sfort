program p
real, contiguous, allocatable :: a(:)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: contiguous_allocatable.f90:2:34: error: "a" has the CONTIGUOUS attribute but is not an array pointer or an assumed-shape array
