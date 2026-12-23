! COMPLEX(16): unformatted WRITE and READ, namelist output, TRANSFER both
! ways, pointers to elements and sections, formatted output.
program complex16_io
implicit none
complex(16) :: z = (1.25_16, -2.5_16), y(2), w, r(2)
complex(16), target :: t(3) = (7, 8)
complex(16), pointer :: pz, pa(:)
integer :: u
namelist /nl/ z, y
y = [z, conjg(z)]
open (newunit=u, file='complex16_io.bin', form='unformatted', status='replace')
write (u) z, y
rewind (u)
read (u) w, r
close (u, status='delete')
print *, w == z, all(r == y)
write (*, nl)
print *, transfer(z, [0.0_16]), transfer([1.0_16, 2.0_16], z)
pz => t(2)
pa => t(2:3)
pz = (1, 1)
print *, t, size(pa), pa
print '(a, 2es12.4)', 'z=', z
end program complex16_io
