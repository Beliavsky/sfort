program p
real, contiguous, pointer :: a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: contiguous_scalar_pointer.f90:2:30: error: "a" has the CONTIGUOUS attribute but is not an array pointer or an assumed-shape array
