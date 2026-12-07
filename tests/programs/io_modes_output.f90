! The DECIMAL=, SIGN=, ROUND= and DELIM= specifiers of WRITE (F2003), for
! formatted and list-directed output, and the modes OPEN gives a unit, as
! INQUIRE reports them.
program io_modes_output
implicit none
character(len=20) :: dec, sgn, rnd, dlm, pd, blk
character(len=40) :: line
real :: x, y
integer :: i, j, ios
complex :: z = (1.5, -2.25)
write (*, *, decimal='comma') 1.5, 2, z, 'a b', .true.
write (*, '(f6.2,1x,f6.2)', decimal='comma') 1.5, -0.25
write (*, *, delim='quote') 'abc', "it's"
write (*, *, delim='apostrophe') 'abc', "it's"
write (*, *, delim='none') 'abc'
write (*, '(f8.3,i4)', sign='plus') 1.5, 7
write (*, *, sign='plus') 1.5, 7
write (*, '(3f7.2)', round='down') 1.239, -1.231, 2.345
write (*, '(3f7.2)', round='up') 1.231, -1.239, 2.345
write (*, '(3f7.2)', round='nearest') 1.235, 2.345, 0.125
write (*, '(3f7.2)', round='zero') 1.239, -1.239, 2.345
write (*, '(3f7.2)', round='compatible') 0.125, 0.135, 2.345
open (10, file='io_modes_output.tmp', decimal='comma', delim='quote', sign='plus', round='down', status='replace')
write (10, *) 1.25, 'q'
write (10, '(f6.2)') 3.789
write (10, '(f6.2)', decimal='point', sign='suppress') 3.789
inquire (10, decimal=dec, sign=sgn, round=rnd, delim=dlm, pad=pd, blank=blk)
print '(6(a,"|"))', trim(dec), trim(sgn), trim(rnd), trim(dlm), trim(pd), trim(blk)
close (10)
inquire (file='io_modes_output.tmp', decimal=dec, sign=sgn)
print '(2(a,"|"))', trim(dec), trim(sgn)
open (10, file='io_modes_output.tmp', status='old')
inquire (10, decimal=dec, sign=sgn, round=rnd, delim=dlm, pad=pd, blank=blk)
print '(6(a,"|"))', trim(dec), trim(sgn), trim(rnd), trim(dlm), trim(pd), trim(blk)
do
   read (10, '(a)', iostat=ios) line
   if (ios /= 0) exit
   print '(a)', trim(line)
end do
close (10, status='delete')
line = '1,5;2,25'
read (line, *, decimal='comma') x, y
print *, x, y
line = ' 1 2 '
read (line, '(i5)', blank='zero') i
read (line, '(i5)', blank='null') j
print *, i, j
line = 'ab'
read (line, '(a5)', pad='no', iostat=ios) dec
print *, ios
read (line, '(a5)', pad='yes', iostat=ios) dec
print *, ios, '[', dec(1:5), ']'
line = '1.239'
read (line, '(f5.2)', round='down') x
print *, x
end program io_modes_output
