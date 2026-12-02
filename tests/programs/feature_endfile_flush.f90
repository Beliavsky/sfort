program p
integer :: u
open (newunit=u, file='ef.txt', status='replace')
write (u, *) 1
flush (u)
endfile (u)
close (u, status='delete')
print *, 'ok'
end program p
