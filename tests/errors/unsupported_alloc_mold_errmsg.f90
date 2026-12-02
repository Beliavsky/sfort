program p
real, allocatable :: a(:), b(:)
character(80) :: msg
integer :: st
allocate (a(3), source=1.0)
allocate (b, mold=a, stat=st, errmsg=msg)
print *, size(b), st
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_alloc_mold_errmsg.f90:6:14: error: MOLD= is not supported yet
