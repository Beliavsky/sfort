! NAMELIST input (F90): objects in any order, elements and sections, repeat
! counts and null values, comments, values over several records, another
! group skipped, components, CHARACTER, LOGICAL and COMPLEX values, a second
! READ of the same group, the end of the file, and DECIMAL="COMMA".
program namelist_input
implicit none
type :: pt
   integer :: i = 0
   real :: r(2)
end type pt
integer :: n = 0, v(5) = 0, m(2,3) = 0, u, ios
real :: x = 0
double precision :: d = 0
character(len=8) :: s = 'none', names(3) = 'zz'
character(len=:), allocatable :: dl
logical :: flag = .false., lg(3) = .false.
complex :: z = (0, 0)
type(pt) :: p
namelist /cfg/ n, x, s, flag, v, m, d, names, lg, z, p
namelist /other/ n
p%r = 0
open (newunit=u, file='namelist_input.tmp', status='replace')
write (u, '(a)') '&other n=99 /'
write (u, '(a)') 'junk before the group'
write (u, '(a)') '&CFG   ! a comment'
write (u, '(a)') ' x = 2.5, N=7'
write (u, '(a)') ' s = "hello", flag = .true.'
write (u, '(a)') ' v = 1, 2*5 ,, 9   v(1) = -1'
write (u, '(a)') ' m(2,:) = 3*4, m(1,2:3) = 8 9'
write (u, '(a)') ' d = 1.25d0  names(2) = ''bb'', lg = T F t'
write (u, '(a)') ' z = (1.5, -2.0)'
write (u, '(a)') ' p%i = 3, p%r(2) = 4.5'
write (u, '(a)') ' /'
write (u, '(a)') '&cfg x=3.5 /'
close (u)
open (newunit=u, file='namelist_input.tmp', status='old')
read (u, nml=cfg)
print *, n, x, trim(s), flag
print *, v
print *, m
print *, d, names, lg
print *, z, p%i, p%r
read (u, nml=cfg)
print *, x, n
read (u, nml=cfg, iostat=ios)
print *, 'eof', ios
close (u, status='delete')
open (newunit=u, file='namelist_input.tmp', status='replace', decimal='comma')
write (u, nml=cfg)
rewind (u)
x = 0; v = 0; s = ''
read (u, nml=cfg)
print *, x, v, trim(s)
close (u, status='delete')
end program namelist_input
