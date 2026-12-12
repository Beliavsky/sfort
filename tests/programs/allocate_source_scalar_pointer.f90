! ALLOCATE with SOURCE= of a scalar pointer, a scalar pointer component and
! a pointer component of a function result (as in smart-pointers): the new
! target gets the source's value.
module allocate_source_scalar_pointer_m
  implicit none
  type t
    integer, pointer :: c => null()
  end type
contains
  function construct(v) result(x)
    integer, intent(in) :: v
    type(t) :: x
    allocate (x%c, source=v)
  end function
  function get(s) result(r)
    type(t), intent(in) :: s
    integer :: r
    r = s%c
  end function
end module

program allocate_source_scalar_pointer
  use allocate_source_scalar_pointer_m
  implicit none
  type(t) :: x, y
  integer, pointer :: p
  real, pointer :: q
  integer :: v
  v = 7
  allocate (p, source=v)
  print *, p
  allocate (q, source=2.5*v)
  print *, q
  allocate (x%c, source=v + 1)
  print *, x%c
  print *, get(construct(3))
  y = construct(4)
  print *, y%c, get(y)
end program
