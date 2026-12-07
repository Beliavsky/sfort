! List-directed output modes (SIGN=, DECIMAL=, DELIM=, ROUND=) and input
! modes: PAD="NO" (the end-of-record condition), DECIMAL="COMMA" in
! list-directed input, BLANK="ZERO".
program io_modes_input
implicit none
character(len=10) :: s
character(len=3) :: names(2) = ['ab ', 'c''d']
real :: x, y, v(3)
complex :: z
integer :: ios, k(2)
double precision :: d
write (*, *, sign='plus') 0.0, -0.0, 0, (1.5, -2.0), [1, -2]
write (*, *, sign='plus', decimal='comma') (1.5, 2.0), 0.001, 1.0e20
write (*, *, delim='quote') names, 'x', 1
write (*, *, delim='apostrophe') names
write (*, *) names, 'x', 'y'
write (*, *, round='down') 1.0/3.0, 2.0/3.0, 1d0/3, 2d0/3
write (*, *, round='up') 1.0/3.0, 2.0/3.0, 1.0e-20/3
write (*, '(dc,f6.2,dp,f6.2)') 1.5, 1.5
open (11, file='io_modes_input.tmp', status='replace')
write (11, '(a)') 'ab'
close (11)
open (11, file='io_modes_input.tmp', pad='no')
read (11, '(a5)', iostat=ios) s
print *, 'pad no', ios
rewind (11)
read (11, '(a5)', iostat=ios, pad='yes') s
print *, 'pad yes stmt', ios
close (11, status='delete')
open (11, file='io_modes_input.tmp', status='replace')
write (11, '(a)') '1,5; 2,25 ; (3,5;4,0)'
write (11, '(a)') '7;8'
close (11)
open (11, file='io_modes_input.tmp', decimal='comma')
read (11, *) x, y, z
read (11, *) k
print *, x, y, z, k
close (11, status='delete')
s = '  12'
read (s, '(bz,i4)') k(1)
s = '1 2 '
read (s, '(i4)', blank='zero') k(2)
print *, k
end program io_modes_input
