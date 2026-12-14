! A tree (an ALLOCATABLE array component of the type's own type) referenced
! four levels down, as in a%kids(1)%kids(1)%kids(1)%kids(1), and copied.
program recursive_alloc_component_deep
implicit none
type :: node_t
  integer :: v = 0
  type(node_t), allocatable :: kids(:)
end type
type(node_t) :: a, b
allocate (a%kids(1))
allocate (a%kids(1)%kids(1))
allocate (a%kids(1)%kids(1)%kids(1))
allocate (a%kids(1)%kids(1)%kids(1)%kids(1))
a%kids(1)%kids(1)%kids(1)%v = 3
a%kids(1)%kids(1)%kids(1)%kids(1)%v = 4
b = a
print *, b%kids(1)%kids(1)%kids(1)%v
print *, b%kids(1)%kids(1)%kids(1)%kids(1)%v
a%kids(1) = b%kids(1)
print *, a%kids(1)%kids(1)%kids(1)%kids(1)%v
end program recursive_alloc_component_deep
