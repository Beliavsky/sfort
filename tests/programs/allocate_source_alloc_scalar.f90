program t
type item
   real, allocatable :: d
end type
type(item) :: a(2), b(2), c
real, allocatable :: x, y
y = 3
allocate (x, source=y*2)
print *, x
c%d = 4
allocate (a(2)%d, source=c%d*2)
print *, a(2)%d
b(1)%d = 5
allocate (a(1)%d, source=b(1)%d)
print *, a(1)%d
end program t
