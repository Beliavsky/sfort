! Trees (an ALLOCATABLE array component of the type's own type) with other
! ALLOCATABLE components: assignment between elements of the tree, from an
! element to a variable and back (deep copies), and an INTENT(OUT) dummy.
module recursive_alloc_component_elements_m
implicit none
type :: node_t
  character(len=4) :: tag = '----'
  real, allocatable :: w(:)
  type(node_t), allocatable :: kids(:)
end type
contains
recursive subroutine show(n, ind)
  type(node_t), intent(in) :: n
  integer, intent(in) :: ind
  integer :: i
  if (allocated(n%w)) then
    print '(2a, *(f5.1))', repeat(' ', ind), n%tag, n%w
  else
    print '(2a)', repeat(' ', ind), n%tag
  end if
  if (allocated(n%kids)) then
    do i = 1, size(n%kids)
      call show(n%kids(i), ind + 2)
    end do
  end if
end subroutine
subroutine reset(n)
  type(node_t), intent(out) :: n
  n%tag = 'new'
end subroutine
end module
program recursive_alloc_component_elements
use recursive_alloc_component_elements_m
implicit none
type(node_t) :: a, c
a%tag = 'root'
allocate (a%kids(2))
a%kids(1)%tag = 'k1'
a%kids(1)%w = [1.0, 2.0]
allocate (a%kids(1)%kids(1))
a%kids(1)%kids(1)%tag = 'g1'
a%kids(2) = a%kids(1)
a%kids(2)%tag = 'k2'
a%kids(2)%kids(1)%tag = 'g2'
a%kids(2)%w(1) = 9.0
call show(a, 0)
c = a%kids(2)
c%kids(1)%tag = 'cg'
call show(c, 0)
call show(a%kids(2), 0)
a%kids(1) = c
call show(a, 0)
call reset(c)
call show(c, 0)
print *, allocated(c%kids)
end program recursive_alloc_component_elements
