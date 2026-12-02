program p
character(:), allocatable :: s(:)
allocate (character(4) :: s(2))
s(1) = 'ab'; s(2) = 'cdef'
print *, s, len(s)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_deferred_char_array.f90:3:11: error: ALLOCATE with an intrinsic type-spec is not supported yet
