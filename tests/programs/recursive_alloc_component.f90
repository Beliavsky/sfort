! An ALLOCATABLE array component of the type's own type (a tree): ALLOCATE,
! ALLOCATED, bounds, DEALLOCATE, deep copy by assignment (the copy is
! independent of the original), and a local tree.
module recursive_alloc_component_m
implicit none
type :: node_t
  integer :: val = 0
  type(node_t), allocatable :: kids(:)
end type
contains
recursive integer function total(n) result(t)
  type(node_t), intent(in) :: n
  integer :: i
  t = n%val
  if (allocated(n%kids)) then
    do i = lbound(n%kids, 1), ubound(n%kids, 1)
      t = t + total(n%kids(i))
    end do
  end if
end function
subroutine local_tree()
  type(node_t) :: t
  allocate (t%kids(0:2))
  t%kids(0)%val = 1
  t%kids(2)%val = 5
  print *, 'local', total(t), lbound(t%kids), size(t%kids)
end subroutine
end module
program recursive_alloc_component
use recursive_alloc_component_m
implicit none
type(node_t) :: a, b
allocate (a%kids(3))
a%val = 1
a%kids(2)%val = 20
allocate (a%kids(2)%kids(2))
a%kids(2)%kids(1)%val = 300
print *, total(a), allocated(a%kids(1)%kids), allocated(a%kids(2)%kids)
b = a
b%kids(2)%kids(1)%val = 7
print *, total(a), total(b)
deallocate (a%kids)
print *, allocated(a%kids), total(a), total(b)
call local_tree()
end program recursive_alloc_component
