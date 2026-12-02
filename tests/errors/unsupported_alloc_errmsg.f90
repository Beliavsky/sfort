program p
real, allocatable :: a(:)
character(80) :: msg
integer :: st
allocate (a(3), stat=st, errmsg=msg)
print *, size(a), st
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_alloc_errmsg.f90:5:26: error: ERRMSG= is not supported yet
