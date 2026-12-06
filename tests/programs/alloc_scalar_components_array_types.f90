program t
implicit none
type item
   character(len=5), allocatable :: s
   logical, allocatable :: f
   complex, allocatable :: z
   real(8), allocatable :: d
end type
type(item), allocatable :: a(:), b(:)
integer :: i, ist
allocate (a(2))
a(1)%s = 'hi'
a(2)%f = .true.
a(2)%z = (1.0, 2.0)
allocate (a(1)%d, stat=ist)
a(1)%d = 2.5d0
print *, ist, '[', a(1)%s, ']', a(2)%f, a(2)%z, a(1)%d
b = a
print *, size(b), allocated(b(1)%s), allocated(b(2)%s), b(1)%d
a(1)%d = -1
print *, b(1)%d
deallocate (a)
allocate (a(3))
do i = 1, 3
   print *, allocated(a(i)%d)
end do
allocate (a(1)%d, source=b(1)%d * 2)
print *, a(1)%d
allocate (a(1)%d, stat=ist)
print *, ist
do i = 1, 3
   a(i)%d = real(i, 8)
end do
print *, a(1)%d + a(2)%d + a(3)%d
end program t
