! An initial value that is a component of a named constant, such as
! default = list%keep (as enumul has): of an extended type, a plain type,
! for a PARAMETER and a variable.
module derived_param_from_component_m
implicit none
type :: base_t
  integer :: id = 0
end type
type, extends(base_t) :: st_t
  character(len=6) :: expr
end type
type :: plain_t
  integer :: a, b
end type
type :: list_t
  type(st_t) :: keep, delete
  type(plain_t) :: p
end type
type(list_t), parameter :: lst = list_t(keep=st_t(1, 'KEEP'), delete=st_t(2, 'DELETE'), p=plain_t(3, 4))
type(st_t), parameter :: dflt = lst%keep
type(plain_t), parameter :: pp = lst%p
type(st_t) :: var = lst%delete
end module
program derived_param_from_component
use derived_param_from_component_m
implicit none
print *, dflt%id, dflt%expr, pp, var%id, var%expr
end program derived_param_from_component
