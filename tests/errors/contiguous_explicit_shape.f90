program p
real, contiguous :: a(10)
a = 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: contiguous_explicit_shape.f90:2:21: error: "a" has the CONTIGUOUS attribute but is not an array pointer or an assumed-shape array
