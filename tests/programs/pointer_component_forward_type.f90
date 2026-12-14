! POINTER components (TYPE and CLASS) of a type defined later in the
! scoping unit, a forward reference (as flinkedlist's iterator has, a
! pointer to its list), also in an extension of the type.
module tlm
implicit none
type :: node
  integer :: v = 0
  type(node), pointer :: next => null()
end type
type :: iter
  type(node), pointer :: pos => null()
  class(list_type), pointer :: parent => null()
  type(list_type), pointer :: other
end type
type, extends(iter) :: iter2
  integer :: k = 2
end type
type :: list_type
  type(node), pointer :: head => null()
  integer :: n = 0
  type(iter), pointer :: cur => null()
end type
end module
program pointer_component_forward_type
use tlm
type(iter2) :: it
allocate (it%parent)
it%parent%n = 5
allocate (it%parent%cur)
it%other => it%parent
allocate (it%parent%cur%pos)
it%parent%cur%pos%v = 8
print *, it%parent%n, associated(it%pos), it%other%n, it%parent%cur%pos%v, it%k
end program pointer_component_forward_type
