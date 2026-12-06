program t
implicit none
type rec
   character(len=4) :: name = 'none'
   integer, allocatable :: age
   real, allocatable :: w
end type
type(rec) :: list(3), other(3)
type(rec), allocatable :: dyn(:)
integer :: i
print *, allocated(list(1)%age), allocated(list(2)%w)
list(1)%age = 10
allocate (list(2)%age, source=20)
list(3) = rec('cy', 30, 1.5)
do i = 1, 3
   print *, i, list(i)%name, allocated(list(i)%age), allocated(list(i)%w)
   if (allocated(list(i)%age)) print *, list(i)%age
end do
list(1)%age = list(1)%age + list(2)%age
print *, list(1)%age
other = list
list(1)%age = -1
print *, other(1)%age, list(1)%age, allocated(other(3)%w), other(3)%w
deallocate (list(2)%age)
print *, allocated(list(2)%age), allocated(other(2)%age)
allocate (dyn(2))
dyn(2)%age = 7
print *, allocated(dyn(1)%age), dyn(2)%age
list(2) = list(3)
print *, list(2)%name, list(2)%age, list(2)%w
end program t
