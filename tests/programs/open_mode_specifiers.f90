! OPEN with DELIM=, PAD= and BLANK= (connection modes) besides RECL=.
program open_mode_specifiers
integer :: u
open (newunit=u, file='open_mode_specifiers.tmp', status='replace', delim='quote', pad='yes', blank='null', recl=100)
write (u, *) 'a'
close (u, status='delete')
print *, 'ok'
end program open_mode_specifiers
