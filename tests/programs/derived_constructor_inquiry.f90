! SIZE, SHAPE, LBOUND and UBOUND of array constructors of structures (with
! implied DOs and a type-spec), and the implied-DO variable of a structure
! constructor, which is a variable of its own (the program's n is unchanged).
program derived_constructor_inquiry
implicit none
type :: t
   integer :: i = 0
end type
integer :: k, n
type(t) :: a(3)
n = 0
do k = 1, 3
   n = n + size([t(k), (t(k), n = 1, k)])
end do
print *, n, size([t(1), t(2), t(3)]), shape([t :: t(1), t(2)]), lbound([a, a]), ubound([a(2:3), t(9)])
print *, size([t ::])
end program derived_constructor_inquiry
