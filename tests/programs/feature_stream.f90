program p
integer :: u, k
open (newunit=u, file='s.bin', access='stream', form='unformatted', status='replace')
write (u) 42
rewind (u)
read (u) k
close (u, status='delete')
print *, k
end program p
