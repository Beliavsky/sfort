! Pointers into an ALLOCATABLE array component of a CLASS dummy whose actual
! is a TARGET variable of the main program (as farena's arena hands out
! pointers into its storage): changes through them reach the component
! after the call. The actual is passed itself, not a copy.
module pointer_into_class_component_m
implicit none
type :: arena_t
  integer, allocatable :: d(:)
  integer :: head = 0
contains
  procedure :: get
end type
contains
subroutine get(self, n, ptr)
  class(arena_t), intent(inout), target :: self
  integer, intent(in) :: n
  integer, pointer, intent(out) :: ptr(:)
  if (.not. allocated(self%d)) allocate (self%d(10), source=0)
  ptr(1:n) => self%d(self%head + 1:self%head + n)
  self%head = self%head + n
end subroutine
end module
program pointer_into_class_component
use pointer_into_class_component_m
implicit none
type(arena_t), target :: a
integer, pointer :: p(:), q(:)
call a%get(3, p)
call a%get(4, q)
p = 1
q = [5, 6, 7, 8]
p(2) = 9
print *, a%d
print *, p, q, a%head
end program pointer_into_class_component
