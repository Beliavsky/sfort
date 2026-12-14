! A function reference as the selector of SELECT TYPE whose argument is a
! CLASS dummy given to a TYPE dummy (as yaftree's get(map, key) in its
! benchmark): the argument is the object, as in any other reference.
module select_type_function_class_actual_m
implicit none
type :: node_t
  integer :: k = 0
  type(node_t), allocatable :: lo
end type
type :: base_t
  type(node_t), allocatable, private :: root
  integer :: n = 0
end type
type, extends(base_t) :: dict_t
end type
contains
function get(tab, key) result(v)
  type(dict_t), intent(in) :: tab
  integer, intent(in) :: key
  class(*), allocatable :: v
  v = tab%n + key
end function
subroutine use_class(map)
  class(dict_t) :: map
  select type (val => get(map, 3))
  type is (integer); print *, 'int', val
  end select
end subroutine
subroutine use_type(map)
  type(dict_t) :: map
  select type (val => get(map, 4))
  type is (integer); print *, 'int', val
  end select
end subroutine
end module
program select_type_function_class_actual
use select_type_function_class_actual_m
type(dict_t) :: d
d%n = 10
call use_type(d)
call use_class(d)
end program select_type_function_class_actual
