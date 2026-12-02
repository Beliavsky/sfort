program p
integer :: u, k
open (newunit=u, file='x.bin', form='unformatted', status='replace')
write (u) 42
rewind (u)
read (u) k
close (u, status='delete')
print *, k
end program p
