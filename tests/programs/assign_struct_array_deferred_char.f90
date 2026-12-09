! Assignment of whole arrays of structures with a deferred-length CHARACTER
! component (each element keeps its own length).
program assign_struct_array_deferred_char
implicit none
type :: rec
   integer :: ierr
   character(len=:), allocatable :: name
end type rec
type(rec), allocatable :: r(:), s(:)
type(rec) :: u(3), w(3)
integer :: i
allocate (r(3))
do i = 1, 3
   r(i)%ierr = i
   r(i)%name = repeat('x', i)
   u(i)%ierr = i
   u(i)%name = repeat('y', 4-i)
end do
s = r
print *, size(s), (len(s(i)%name), s(i)%name, ' ', i = 1, 3)
w = u
print *, (len(w(i)%name), w(i)%name, ' ', i = 1, 3)
s(2)%name = 'changed'
print *, r(2)%name, ' ', s(2)%name
end program assign_struct_array_deferred_char
