program p
character(:), allocatable :: s
allocate (character(len=5) :: s)
s = 'hello'
print *, len(s), s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_typed_alloc_char.f90:3:11: error: ALLOCATE with an intrinsic type-spec is not supported yet
