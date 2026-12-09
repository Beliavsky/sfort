! RECURSIVE ELEMENTAL procedures (Fortran 2018): called with scalars and
! with arrays, each element's call recursing on its own.
module m
implicit none
contains
recursive elemental subroutine reduce(i, j, iout, jout)
integer, intent(in) :: i, j
integer, intent(out) :: iout, jout
integer :: g
if (i < 0 .and. j < 0) then
   call reduce(-i, -j, iout, jout)
   return
end if
g = gcd(abs(i), abs(j))
iout = i / g
jout = j / g
end subroutine reduce
recursive elemental integer function gcd(a, b) result(g)
integer, intent(in) :: a, b
if (b == 0) then
   g = a
else
   g = gcd(b, mod(a, b))
end if
end function gcd
end module m
program recursive_elemental
use m
implicit none
integer :: io(3), jo(3), k1, k2
call reduce(-6, -8, k1, k2)
print *, k1, k2
call reduce([4, 9, -10], [6, 12, -15], io, jo)
print *, io, jo
print *, gcd([12, 18, 7], [8, 24, 5])
end program recursive_elemental
