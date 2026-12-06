program t
implicit none
type rec
   integer, allocatable :: age(:)
end type
type(rec) :: v(3)
v = [rec([1]), rec([2]), rec([3])]
print *, v(1)%age, v(2)%age, v(3)%age
end program t
