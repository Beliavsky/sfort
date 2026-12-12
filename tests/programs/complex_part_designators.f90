! Complex part designators (F2008): z%re and z%im as values and as
! assignment targets, of scalars, arrays, sections and components.
module cp_mod
implicit none
type :: pair
   real :: re = 1.0, im = 2.0   ! components that happen to be named re and im
end type pair
type :: holder
   complex :: z = (1.0, 2.0)
   complex(kind(1.0d0)) :: w(3) = (0.0d0, 0.0d0)
end type holder
end module cp_mod

program complex_part_designators
use cp_mod
implicit none
complex :: z, v(4)
complex(kind(1.0d0)) :: d
complex, allocatable :: a(:)
type(pair) :: p
type(holder) :: h, hs(2)
integer :: i
z = (3.0, 4.0)
print *, z%re, z%im
print *, kind(z%re), kind(d%im)
z%re = 5.0
print *, z
z%im = -z%re
print *, z
z%re = 2             ! an INTEGER value, converted
print *, z
d = (1.5d0, 2.5d0)
d%im = d%im*2
print *, d, d%re + d%im
v = [(cmplx(i, 10*i), i = 1, 4)]
print *, v%re
print *, v(2:3)%im
v%im = 0.0
print *, v
v(1:4:2)%re = [100.0, 300.0]
print *, v
v%re = v%re + 1
print *, v
print *, sum(v%re), maxval(v%im), size(v%re)
a = [(1.0, -1.0), (2.0, -2.0)]
a%im = -a%im
print *, a
print *, p%re, p%im
p%re = 7.0
print *, p%re
print *, h%z%re, h%z%im
h%z%im = 9.0
print *, h%z
h%w%re = [1d0, 2d0, 3d0]
h%w(2)%im = 5d0
print *, h%w
hs(2)%z%re = 8.0
print *, hs%z%re, hs(2)%z
if (z%re > 1.0 .and. abs(z%im) < 10) print *, 'ok'
end program complex_part_designators
