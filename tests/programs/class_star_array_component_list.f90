! A list of CLASS(*) values in an ALLOCATABLE array component of a CLASS
! dummy, self%items(i)%value (as fortran-elements' list): ALLOCATE with
! SOURCE=, SELECT TYPE on an element's value, growth by copying a section
! and MOVE_ALLOC.
module class_star_array_component_list_m
implicit none
type :: item_t
  character(len=:), allocatable :: key
  class(*), allocatable :: value
end type
type :: list_t
  type(item_t), allocatable :: items(:)
  integer :: n = 0
contains
  procedure :: add
  procedure :: show
end type
contains
subroutine add(self, key, value)
  class(list_t), intent(inout) :: self
  character(*), intent(in) :: key
  class(*), intent(in) :: value
  type(item_t), allocatable :: tmp(:)
  if (.not. allocated(self%items)) allocate (self%items(2))
  if (self%n == size(self%items)) then
    allocate (tmp(2*self%n))
    tmp(1:self%n) = self%items
    call move_alloc(tmp, self%items)
  end if
  self%n = self%n + 1
  self%items(self%n)%key = key
  allocate (self%items(self%n)%value, source=value)
end subroutine
subroutine show(self)
  class(list_t), intent(in) :: self
  integer :: i
  do i = 1, self%n
    select type (v => self%items(i)%value)
    type is (integer); print *, self%items(i)%key, ' int', v
    type is (real); print *, self%items(i)%key, ' real', v
    type is (character(*)); print *, self%items(i)%key, ' char ', v
    class default; print *, 'other'
    end select
  end do
end subroutine
end module
program class_star_array_component_list
use class_star_array_component_list_m
implicit none
type(list_t) :: l
call l%add('a', 1)
call l%add('b', 2.5)
call l%add('c', 'xyz')
call l%add('d', 4)
call l%show()
print *, allocated(l%items(2)%value), size(l%items)
end program class_star_array_component_list
