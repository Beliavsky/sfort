! A tree's array component (of its type's own type) passed as a whole array.
module m
implicit none
type :: node_t
  integer :: v = 0
  type(node_t), allocatable :: kids(:)
end type
contains
integer function tot(ns) result(t)
  type(node_t), intent(in) :: ns(:)
  t = sum(ns%v)
end function
end module
program p
use m
implicit none
type(node_t) :: a
allocate (a%kids(2))
a%kids(2)%v = 5
print *, tot(a%kids)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: recursive_alloc_component_whole.f90:20:16: error: an array component of type(node_t) inside type(node_t), as a whole array, is not supported yet; use its elements one by one
