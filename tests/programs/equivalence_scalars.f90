! EQUIVALENCE of scalars with elements of an array of the same type (as in
! M_time's ordinal_seconds) and with each other: one storage, changed
! through either name.
module eq_mod
implicit none
contains
integer function ordinal_seconds(vtime)
integer, intent(in) :: vtime(8)
integer :: v(8)
integer :: year, month, day, hour, minutes, seconds, timezone, milliseconds
equivalence(v(1),year)
equivalence(v(2),month)
equivalence(v(3),day)
equivalence(v(4),timezone)
equivalence(v(5),hour)
equivalence(v(6),minutes)
equivalence(v(7),seconds)
equivalence(v(8),milliseconds)
v = vtime
ordinal_seconds = day*24*60*60 + hour*60*60 + minutes*60 + seconds
print *, year, month, timezone, milliseconds
end function ordinal_seconds
end module eq_mod

program equivalence_scalars
use eq_mod
implicit none
real :: x(0:3), first, third, a, b
integer :: k
equivalence (x, first), (x(2), third)
equivalence (a, b)
x = [1.0, 2.0, 3.0, 4.0]
k = ordinal_seconds([2026, 12, 9, -300, 20, 15, 30, 250])
print *, k
k = ordinal_seconds([2025, 1, 2, 60, 3, 4, 5, 6])
print *, k
print *, first, third
third = -3
first = first + 10
print *, x
a = 5
print *, b
b = b * 2
print *, a
end program equivalence_scalars
