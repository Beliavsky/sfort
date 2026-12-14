! Assignment of arrays of structures with a CLASS(*) component: to a
! section, to and from an ALLOCATABLE array component.
program class_star_array_component_assign
implicit none
type :: item_t
  class(*), allocatable :: value
end type
type :: list_t
  type(item_t), allocatable :: items(:)
end type
type(item_t), allocatable :: a(:), tmp(:)
type(list_t) :: l
allocate (a(2), tmp(4))
a(1)%value = 1
a(2)%value = 'x'
tmp(1:2) = a
print *, allocated(tmp(1)%value), allocated(tmp(3)%value)
l%items = a
print *, allocated(l%items(2)%value)
tmp = l%items
print *, size(tmp)
end program class_star_array_component_assign
