program p
character(len=:), allocatable :: s
allocate (s)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_deferred_no_length.f90:3:11: error: ALLOCATE of the deferred-length "s" needs its length, as in allocate (character(len=n) :: s)
