! A structure in parentheses, (x), is the value of x: assigned whole, as an
! array (also a section) and as an element, and as a component of a
! constructor (an ALLOCATABLE array of a derived type).
program struct_parenthesized
implicit none
type :: date
   integer :: year = 0, month = 0, day = 0
end type date
type :: frame
   type(date), allocatable :: index(:)
   real, allocatable :: values(:)
end type frame
type(frame) :: a, b
type(date) :: dd(3), c(3), e
integer :: i
dd = [(date(2000, 1, i), i = 1, 3)]
a%index = dd
a%values = [1.0, 2.0]
b = (a)
print *, size(b%index), b%index%day, b%values
c = (dd(3:1:-1))
print *, c%day
e = ((dd(2)))
print *, e
b = frame(index=(a%index(1:3:2)), values=[5.0])
print *, size(b%index), b%index%day, b%values
end program struct_parenthesized
