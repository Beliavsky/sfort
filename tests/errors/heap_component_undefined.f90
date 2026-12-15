! A run-time error in a component of an object in a heap (reached through a
! pointer or a CLASS dummy) names the object's type, not a hidden name.
module m
  implicit none
  type :: holder
    integer, allocatable :: v(:)
  end type
contains
  integer function first(h)
    class(holder), intent(in) :: h
    first = h%v(1)
  end function
end module
program heap_component_undefined
  use m
  implicit none
  type(holder), pointer :: p
  allocate(p)
  allocate(p%v(2))
  print *, first(p)
end program
! EXPECT-EXIT: 2
! EXPECT-STDERR: heap_component_undefined.f90:11:15: error: array element "(type(holder) object)%v(1)" is used before it is defined
