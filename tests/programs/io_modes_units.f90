! Connection modes: arrays in list-directed output, INQUIRE of preconnected,
! unconnected and unformatted units, mode values in variables, internal
! files, ROUND= with ES, statement modes and edit descriptors together, and
! a unit whose OPEN gives DELIM=, DECIMAL= and PAD=.
program io_modes_units
implicit none
character(len=20) :: dec, sgn, dlm, pd, rnd
character(len=30) :: buf, mode
character(len=4) :: words(3) = ['ab  ', 'c"d ', 'e   ']
real :: r(3) = [1.5, -0.25, 1.0e10]
integer :: iv(2) = [3, -4], i, u
double precision :: d(2) = [1d0/3, 2d0/3]
write (*, *, sign='plus', decimal='comma') r, iv, d
write (*, *, delim='quote') words
inquire (6, decimal=dec, sign=sgn, delim=dlm, pad=pd, round=rnd)
print '(5(a,"|"))', trim(dec), trim(sgn), trim(dlm), trim(pd), trim(rnd)
inquire (77, decimal=dec, sign=sgn)
print '(2(a,"|"))', trim(dec), trim(sgn)
open (newunit=u, file='io_modes_units.bin', form='unformatted', status='replace')
inquire (u, decimal=dec, pad=pd)
print '(2(a,"|"))', trim(dec), trim(pd)
close (u, status='delete')
mode = 'comma'
write (buf, '(f8.3)', decimal=mode) 2.5
print '(a)', trim(buf)
mode = 'Up'
write (*, '(2es12.4)', round=mode) 1.23456789, -1.23456789
write (*, '(2es12.4)', round='zero') 1.23456789, -1.23456789
write (*, '(f8.3,sp,f8.3,s,f8.3)', sign='plus') 1.0, 2.0, 3.0
open (newunit=u, file='io_modes_units.tmp', status='replace', delim='apostrophe', decimal='comma', pad='no')
write (u, *) words, 2.5
write (u, '(a)') '12'
rewind (u)
read (u, '(a)') buf
print '(a)', trim(buf)
read (u, '(i5)', iostat=i) iv(1)
print *, i
rewind (u)
read (u, '(a)') buf
read (u, '(i5)', pad='yes') iv(1)
print *, iv(1)
close (u, status='delete')
write (*, '(f6.2,1x,i4)', decimal='comma', sign='plus') 0.5, 12
write (*, *, delim='apostrophe') 'x', 1, 'y''z'
end program io_modes_units
