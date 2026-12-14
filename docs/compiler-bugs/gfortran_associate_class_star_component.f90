! gfortran 16.2 and 17: an internal compiler error (segmentation fault).
! ifx 2025 and sfort print 42.
module assoc_class_star_m
implicit none
type :: item_t
  class(*), allocatable :: key
end type
contains
function keys() result(r)
  type(item_t), allocatable :: r(:)
  allocate (r(1))
  r(1)%key = 42
end function
end module
program assoc_class_star
use assoc_class_star_m
implicit none
associate (items => keys())
  select type (key => items(1)%key)
  type is (integer); print *, key
  end select
end associate
end program
