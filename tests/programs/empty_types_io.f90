! Derived types without components as I/O items (they give no values) and as components
program t
implicit none
type :: nothing
end type
type :: holder
  type(nothing) :: n
  integer :: k = 7
end type
type(nothing) :: a, b(2)
type(holder) :: h
type(nothing), allocatable :: c(:)
allocate (c(4))
print *, a
print *, b
print *, h
print *, size(c), storage_size(h)
write (*, '(a)') 'done'
print *, nothing()
h = holder(nothing(), 3)
print *, h%k
end program
