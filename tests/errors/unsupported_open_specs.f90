program p
integer :: u
open (newunit=u, file='o.txt', status='replace', delim='quote', pad='yes', blank='null', recl=100)
write (u, *) 'a'
close (u, status='delete')
print *, 'ok'
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_open_specs.f90:3:56: error: DELIM= is not supported in OPEN yet
