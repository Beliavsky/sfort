! A CLASS(a) POINTER component pointing to a TARGET variable of an
! extension of a, then SELECT TYPE on it.
module m
type :: a
  integer :: v = 1
end type a
type, extends(a) :: b
  integer :: w = 2
end type b
type :: holder
  class(a), pointer :: p => null()
end type holder
end module m
program class_ptr_component_to_target
use m
type(holder) :: h
type(b), target :: x
h%p => x
select type (q => h%p)
type is (b)
  print *, q%w
end select
end program class_ptr_component_to_target
