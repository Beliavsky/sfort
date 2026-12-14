! A recursive function whose result is a tree (an ALLOCATABLE array
! component of the type's own type), assigned into elements of the tree it
! builds; the tree is three levels deep below its root.
module recursive_alloc_component_function_m
implicit none
type :: node_t
  integer :: v = 0
  type(node_t), allocatable :: kids(:)
end type
contains
recursive function build(d, v) result(n)
  integer, intent(in) :: d, v
  type(node_t) :: n
  n%v = v
  if (d == 0) return
  allocate (n%kids(2))
  n%kids(1) = build(d - 1, 10*v + 1)
  if (d == 3) print *, 'k1 after', n%kids(1)%v, allocated(n%kids(1)%kids)
  n%kids(2) = build(d - 1, 10*v + 2)
  print *, 'd', d, allocated(n%kids(1)%kids), n%kids(1)%v, n%kids(2)%v, allocated(n%kids(1)%kids), allocated(n%kids(2)%kids)
end function
end module
program recursive_alloc_component_function
use recursive_alloc_component_function_m
implicit none
type(node_t) :: t
t = build(3, 1)
print *, t%v, allocated(t%kids)
print *, t%kids(1)%v, allocated(t%kids(1)%kids)
print *, t%kids(1)%kids(1)%v, t%kids(2)%kids(2)%v
print *, t%kids(1)%kids(1)%kids(1)%v, t%kids(2)%kids(2)%kids(2)%v
end program recursive_alloc_component_function
