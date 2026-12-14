! MOVE_ALLOC of a local array of derived type into an array component of a
! CLASS dummy (it crashed sfort).
module move_alloc_derived_array_class_dummy_m
implicit none
type :: item_t
  integer, allocatable :: value
end type
type :: list_t
  type(item_t), allocatable :: items(:)
contains
  procedure :: grow
end type
contains
subroutine grow(self)
  class(list_t), intent(inout) :: self
  type(item_t), allocatable :: tmp(:)
  allocate (tmp(4))
  call move_alloc(tmp, self%items)
end subroutine
end module
program move_alloc_derived_array_class_dummy
use move_alloc_derived_array_class_dummy_m
type(list_t) :: l
call l%grow()
print *, size(l%items)
end program move_alloc_derived_array_class_dummy
