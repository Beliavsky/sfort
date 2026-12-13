! ALLOCATABLE scalar dummies of a type with ALLOCATABLE array and
! deferred-length CHARACTER components: INTENT(OUT) frees the object,
! ALLOCATE and assignment in the callee, MOVE_ALLOC.
module m
  type t
    real, allocatable :: v(:)
    character(:), allocatable :: name
  end type
contains
  subroutine make(a, n)
    type(t), allocatable, intent(out) :: a
    integer, intent(in) :: n
    integer :: i
    allocate(a)
    a%v = [(real(i), i = 1, n)]
    a%name = repeat('x', n)
  end subroutine
end module
program p
  use m
  type(t), allocatable :: x, y
  call make(x, 3)
  print *, x%v, x%name
  call make(x, 2)
  print *, x%v, x%name
  call move_alloc(x, y)
  print *, allocated(x), y%v
end program
