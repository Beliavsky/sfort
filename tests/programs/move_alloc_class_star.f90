! MOVE_ALLOC to a CLASS(*) scalar (as yaftree's node_ref): from ALLOCATABLE
! scalars of intrinsic type (INTEGER, REAL, deferred-length CHARACTER; an
! unallocated one leaves TO unallocated) and from CLASS(*), into a
! component through a pointer, of a local, and a variable.
module move_alloc_class_star_m
implicit none
type :: node_t
  class(*), allocatable :: value
end type
contains
subroutine show(x)
  class(*), intent(in) :: x
  select type (x)
  type is (integer); print *, 'int', x
  type is (real); print *, 'real', x
  type is (character(*)); print *, 'char ', x
  class default; print *, 'other'
  end select
end subroutine
end module
program move_alloc_class_star
use move_alloc_class_star_m
implicit none
integer, allocatable :: b
real, allocatable :: r
character(:), allocatable :: s
class(*), allocatable :: u, w
type(node_t), target :: n1
type(node_t), pointer :: p
type(node_t) :: loc
p => n1
b = 10
call move_alloc(b, p%value)
print *, allocated(b), allocated(n1%value)
call show(n1%value)
r = 2.5
call move_alloc(r, n1%value)
call show(p%value)
print *, allocated(r)
call move_alloc(r, loc%value)
print *, allocated(loc%value)
s = 'hello'
call move_alloc(s, loc%value)
call show(loc%value)
u = 7
call move_alloc(u, w)
print *, allocated(u), allocated(w)
call show(w)
call move_alloc(w, loc%value)
call show(loc%value)
print *, allocated(w)
end program move_alloc_class_star
