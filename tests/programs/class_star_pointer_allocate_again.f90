! ALLOCATE of a CLASS(*) POINTER that is associated gives it a new object
! and leaves the old one to the pointers that point to it (as flist adds
! values to its list).
module class_star_pointer_allocate_again_m
implicit none
type :: node
  class(*), allocatable :: key
  class(*), pointer :: value => null()
  type(node), pointer :: next => null()
end type
type(node), pointer :: head => null()
contains
subroutine add(key, value)
  class(*), intent(in) :: key
  class(*), intent(in), pointer :: value
  type(node), pointer :: p
  allocate (p)
  allocate (p%key, source=key)
  p%value => value
  p%next => head
  head => p
end subroutine
subroutine show(x)
  class(*), intent(in) :: x
  select type (x)
  type is (integer); print *, 'int', x
  type is (character(*)); print *, 'char ', x
  class default; print *, 'other'
  end select
end subroutine
end module
program class_star_pointer_allocate_again
use class_star_pointer_allocate_again_m
implicit none
class(*), pointer :: p
type(node), pointer :: n
allocate (p, source='Horatio'); call add('name', p)
allocate (p, source=21); call add('age', p)
allocate (p, source=7); call add(5, p)
n => head
do while (associated(n))
  call show(n%key); call show(n%value)
  n => n%next
end do
end program class_star_pointer_allocate_again
