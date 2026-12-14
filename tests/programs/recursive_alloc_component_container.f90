! Trees (an ALLOCATABLE array component of the type's own type) inside
! another type, scalar and in an ALLOCATABLE array component, and in arrays:
! deep copies by assignment of the container, of arrays and of elements.
module recursive_alloc_component_container_m
implicit none
type :: node_t
  integer :: v = 0
  type(node_t), allocatable :: kids(:)
end type
type :: forest_t
  character(len=8) :: name = ''
  type(node_t) :: root
  type(node_t), allocatable :: trees(:)
end type
end module
program recursive_alloc_component_container
use recursive_alloc_component_container_m
implicit none
type(forest_t) :: f, g
type(node_t) :: arr(2)
f%name = 'f'
allocate (f%root%kids(1))
f%root%kids(1)%v = 7
allocate (f%trees(2))
f%trees(2)%v = 20
allocate (f%trees(2)%kids(3))
f%trees(2)%kids(3)%v = 23
g = f
f%trees(2)%kids(3)%v = 0
print *, g%name, g%root%kids(1)%v, size(g%trees), g%trees(2)%kids(3)%v, f%trees(2)%kids(3)%v
arr(1)%v = 1
allocate (arr(2)%kids(1))
arr(2)%kids(1)%v = 21
print *, arr(1)%v, allocated(arr(1)%kids), arr(2)%kids(1)%v
end program recursive_alloc_component_container
