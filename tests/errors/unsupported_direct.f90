program p
integer :: u, k
open (newunit=u, file='d.bin', access='direct', recl=4, form='unformatted', status='replace')
write (u, rec=2) 42
read (u, rec=2) k
close (u, status='delete')
print *, k
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_direct.f90:4:11: error: REC= is not supported yet in WRITE
