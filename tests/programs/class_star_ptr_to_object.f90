! CLASS(*) pointers pointing to objects of derived type, not copies of them
! (as yaftree's get_ptr does): a TYPE pointer's object, a CLASS pointer's
! (its dynamic type), an ALLOCATABLE TARGET's; a change through either
! is seen through the other; a null pointer gives a null CLASS(*) pointer.
module cpm
implicit none
type :: pt
  integer :: x = 0, y = 0
end type
type, extends(pt) :: pt3
  integer :: z = 0
end type
contains
subroutine show(u)
  class(*), intent(in) :: u
  select type (u)
  type is (pt); print *, 'pt', u%x, u%y
  type is (pt3); print *, 'pt3', u%x, u%y, u%z
  class default; print *, 'other'
  end select
end subroutine
end module
program class_star_ptr_to_object
use cpm
implicit none
type(pt), pointer :: p
class(pt), pointer :: c
type(pt), allocatable, target :: a
class(*), pointer :: u
allocate (p); p%x = 1; p%y = 2
u => p
call show(u)
p%x = 10
call show(u)
select type (u)
type is (pt); u%y = 20
end select
print *, p%x, p%y
allocate (pt3 :: c); c%x = 7
u => c
call show(u)
print *, associated(u)
nullify (p)
u => p
print *, associated(u)
allocate (a); a%x = 5
u => a
a%y = 6
call show(u)
end program class_star_ptr_to_object
