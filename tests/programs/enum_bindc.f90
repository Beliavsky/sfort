! ENUM, BIND(C) (F2003): enumerators as INTEGER(C_INT) named constants, in a module and a program
module colors
implicit none
private
enum, bind(c)
  enumerator :: red, green = 5, blue
  enumerator yellow, cyan
  enumerator :: magenta = green*2, black
end enum
enum, bind(c)
  enumerator :: north, east = -3, south
  enumerator :: west
endenum
public :: red, green, blue, yellow, cyan, magenta, black, north, east, south, west, color_name
contains
function color_name(c) result(s)
  integer, intent(in) :: c
  character(:), allocatable :: s
  select case (c)
  case (red); s = 'red'
  case (green); s = 'green'
  case (blue); s = 'blue'
  case default; s = 'other'
  end select
end function color_name
end module colors

program t
use colors
implicit none
integer, parameter :: k = 7
enum, bind(c)
  enumerator :: first = k, second = k + first
  enumerator :: big = 2147483646, last
end enum
integer :: x(blue + 1), i
x = [(i, i = 1, size(x))]
print *, red, green, blue, yellow, cyan, magenta, black
print *, north, east, south, west
print *, first, second, big, last, kind(red), kind(big)
print *, size(x), sum(x)
do i = red, blue, 3
  print '(i0,1x,a)', i, color_name(i)
end do
end program t
