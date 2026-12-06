! BOZ literal constants in a module, PARAMETER arrays, DATA with an implied DO, array expressions
module m
implicit none
integer, parameter :: mask = int(z'0f0f')
integer :: tbl(4)
data tbl /z'1', z'2', 2*o'7'/
contains
function f(x) result(y)
integer, intent(in) :: x
integer :: y
y = iand(x, mask)
end function
end module
program t
use m
implicit none
integer, parameter :: v(3) = [int(z'f'), int(b'1'), int(o'10')]
real, parameter :: rv(2) = [real(z'40000000'), real(z'40400000')]
integer :: a(3), i, sq(5)
real(8) :: x(2)
data (sq(i), i = 1, 5) / b'1', b'100', o'11', z'10', z'19' /
a = [1, 2, 3] + int(z'10')
x = [1d0, 2d0]*dble(z'4000000000000000')
print *, mask, tbl, f(int(z'ffff')), v, rv, a, x, sq
end program
