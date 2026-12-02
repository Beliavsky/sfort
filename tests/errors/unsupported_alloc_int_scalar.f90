program p
integer, allocatable :: k
allocate (k)
k = 3
print *, k, allocated(k)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_alloc_int_scalar.f90:2:25: error: ALLOCATABLE scalars are not supported yet; "k" needs a shape such as (:)
