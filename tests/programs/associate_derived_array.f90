! ASSOCIATE names for arrays of derived type (as yaftree's traverse has):
! a function's result (a type-bound one too), a section of rank 2.
module associate_derived_array_m
implicit none
type :: item_t
  integer :: k = 0
  real :: v = 0
end type
type :: bag_t
  type(item_t), allocatable :: items(:)
contains
  procedure :: all_items
end type
contains
function all_items(self) result(r)
  class(bag_t), intent(in) :: self
  type(item_t), allocatable :: r(:)
  r = self%items
end function
function evens(n) result(r)
  integer, intent(in) :: n
  type(item_t) :: r(n)
  integer :: i
  do i = 1, n
    r(i) = item_t(2*i, 0.5*i)
  end do
end function
end module
program associate_derived_array
use associate_derived_array_m
implicit none
type(bag_t) :: b
type(item_t) :: arr(2, 3)
integer :: i
b%items = [item_t(1, 1.5), item_t(2, 2.5), item_t(3, 3.5)]
associate (items => b%all_items())
  print *, size(items), lbound(items), ubound(items)
  do i = 1, size(items)
    print *, items(i)%k, items(i)%v
  end do
  print *, sum(items%k), items(2:3)%v
end associate
associate (e => evens(4), n => 4)
  print *, e(n)%k, e%v
end associate
arr%k = reshape([1, 2, 3, 4, 5, 6], [2, 3])
associate (t => arr(:, 2:3))
  print *, shape(t), t%k
end associate
end program associate_derived_array
