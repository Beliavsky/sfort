! Scalar POINTER function results of derived type, TYPE and CLASS (as
! yaftree's dict_get_node and fortran-elements' insert_item have): p => f(),
! ASSOCIATED(f()), f() as a POINTER actual and as a TYPE actual, a result
! that points to another call's, dispatch through a CLASS result.
module tpm
implicit none
type :: node
  integer :: v = 0
  type(node), pointer :: next => null()
end type
type :: list
  type(node), pointer :: head => null()
end type
type :: shape
  real :: s = 1
contains
  procedure :: area => shape_area
end type
type, extends(shape) :: sq
contains
  procedure :: area => sq_area
end type
contains
function nth(l, k) result(p)
  type(list), intent(in) :: l
  integer, intent(in) :: k
  type(node), pointer :: p
  integer :: i
  p => l%head
  do i = 2, k
    if (.not. associated(p)) return
    p => p%next
  end do
end function
function last(l) result(p)
  type(list), intent(in) :: l
  type(node), pointer :: p
  p => nth(l, 3)
end function
subroutine bump(p)
  type(node), pointer, intent(in) :: p
  p%v = p%v + 100
end subroutine
subroutine show(n)
  type(node), intent(in) :: n
  print *, 'show', n%v
end subroutine
real function shape_area(x)
  class(shape), intent(in) :: x
  shape_area = x%s
end function
real function sq_area(x)
  class(sq), intent(in) :: x
  sq_area = x%s**2
end function
function make_shape(k) result(p)
  integer, intent(in) :: k
  class(shape), pointer :: p
  if (k == 1) then
    allocate (shape :: p)
  else
    allocate (sq :: p)
  end if
  p%s = 3
end function
end module
program pointer_result_derived
use tpm
implicit none
type(list) :: l
type(node), pointer :: p
class(shape), pointer :: sp
integer :: i
do i = 3, 1, -1
  allocate (p)
  p%v = i*10
  p%next => l%head
  l%head => p
end do
p => nth(l, 2)
p => nth(l, 3)
print *, p%v, associated(nth(l, 5)), associated(last(l))
p => nth(l, 2)
call bump(nth(l, 1))
call show(nth(l, 1))
p%v = 7
p => last(l)
print *, l%head%next%v, p%v
sp => make_shape(1)
print *, sp%area()
sp => make_shape(2)
print *, sp%area()
select type (sp)
type is (sq); print *, 'sq'
end select
end program pointer_result_derived
