! CLASS(*) and TYPE pointers pointing to TARGET variables of derived type
! of a module and of the main program (as yaftree's ptr => not_found):
! pointer initialization (=> origin), changes seen both ways, intrinsic
! assignment to the variable, the variable as an actual argument.
module cp2m
implicit none
type :: none_t
end type
type :: pt
  integer :: x = 1, y = 2
end type
type(none_t), target :: not_found
type(pt), target, public :: origin
type(pt), pointer :: po => origin
contains
subroutine find(k, p)
  integer, intent(in) :: k
  class(*), pointer, intent(inout) :: p
  if (k < 0) then
    p => not_found
  else
    p => origin
  end if
end subroutine
subroutine show(u)
  class(*), intent(in) :: u
  select type (u)
  type is (none_t); print *, 'not found'
  type is (pt); print *, 'pt', u%x, u%y
  class default; print *, 'other'
  end select
end subroutine
end module
program class_star_ptr_to_target_variable
use cp2m
implicit none
class(*), pointer :: p
type(pt), target :: here
type(pt), pointer :: q
call find(-1, p); call show(p)
call find(1, p); call show(p)
origin%x = 40
call show(p)
print *, po%x, po%y
po%y = 50
print *, origin
here%x = 3
q => here
q%y = 9
print *, here, associated(q, here)
p => here
call show(p)
select type (p)
type is (pt); p%x = 77
end select
print *, here%x
here = pt(5, 6)
call show(p)
call show(here)
call bump(here)
print *, here
contains
subroutine bump(z)
  type(pt), intent(inout) :: z
  z%x = z%x + 100
end subroutine
end program class_star_ptr_to_target_variable
